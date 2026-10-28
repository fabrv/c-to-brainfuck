// C compiler driver.
//   my_compiler [--lex|--parse|--validate|--tacky|--codegen|-S] [optimization flags] file.c
// Without a stage flag it produces an executable `file` next to `file.c`
// that runs the compiled program on the reference assembly interpreter.
open Bindings

let spawnSync: array<string> => (int, string, string) = %raw(`args => {
  const r = Bun.spawnSync(args, {stdout: "pipe", stderr: "pipe"});
  return [r.exitCode, r.stdout.toString(), r.stderr.toString()];
}`)
let writeStderr: string => unit = %raw(`s => process.stderr.write(s + "\n")`)
let exit: int => unit = %raw(`code => process.exit(code)`)
let dirname: string => string = %raw(`p => require("path").dirname(p)`)
let resolvePath: string => string = %raw(`p => require("path").resolve(p)`)
let selfDir: unit => string = %raw(`() => require("path").resolve(import.meta.dir, "../..")`)

let preprocess = path => {
  let includeDir = selfDir() ++ "/runtime/include"
  switch spawnSync(["gcc", "-E", "-P", "-nostdinc", "-isystem", includeDir, path]) {
  | (0, out, _) => out
  | (_, _, err) =>
    writeStderr(err)
    exit(1)
    ""
  }
}

let readFile: string => string = %raw(`p => require("fs").readFileSync(p, "utf8")`)
let writeFile: (string, string) => unit = %raw(`(p, s) => require("fs").writeFileSync(p, s)`)
let makeExecutable: string => unit = %raw(`p => require("fs").chmodSync(p, 0o755)`)

// Parses and checks the C runtime, skipping functions the program defines itself.
let runtimeUnit = () => {
  let source = preprocess(selfDir() ++ "/runtime/libc.c")
  let ast = Parser.parse(Lexer.tokenize(source))->Resolve.resolve
  let ast = ast->Array.filter(d =>
    switch d {
    | Ast.FunDecl({fname, body: Some(_)}) =>
      switch TypeCheck.symbols->Dict.get(fname) {
      | Some({attrs: FunAttr(true, _)}) => false
      | _ => true
      }
    | _ => true
    }
  )
  TypeCheck.typecheck(ast)
}

let compile = (source, stage) => {
  let tokens = Lexer.tokenize(source)
  if stage == "lex" {
    None
  } else {
    let ast = Parser.parse(tokens)
    if stage == "parse" {
      None
    } else {
      let ast = Resolve.resolve(ast)
      let ast = TypeCheck.typecheck(ast)
      if stage == "validate" {
        None
      } else {
        let ast = ast->Array.concat(runtimeUnit())
        let tacky = Tacky.generate(ast)
        if stage == "tacky" {
          None
        } else {
          Some(Emit.emitProgram(tacky))
        }
      }
    }
  }
}

let main = () => {
  let args = argv->Array.sliceToEnd(~start=2)
  // Optimization flags from the book are accepted; they don't change the
  // observable behavior of a program, and linker flags don't apply here.
  let ignored = [
    "-lm",
    "--fold-constants",
    "--propagate-copies",
    "--eliminate-unreachable-code",
    "--eliminate-dead-stores",
    "--optimize",
  ]
  let flag = args->Array.find(a => a->String.startsWith("-") && !(ignored->Array.includes(a)))
  let input = args->Array.find(a => !(a->String.startsWith("-")))
  switch input {
  | None =>
    writeStderr("usage: my_compiler [--lex|--parse|--validate|--tacky|--codegen|-S] file.c")
    exit(2)
  | Some(path) =>
    let stage = switch flag {
    | Some("--lex") => "lex"
    | Some("--parse") => "parse"
    | Some("--validate") => "validate"
    | Some("--tacky") => "tacky"
    | Some("--codegen") => "codegen"
    | Some("-S") => "asm"
    | Some("-c") =>
      writeStderr("separate compilation (-c) is not supported by this target")
      exit(1)
      ""
    | Some(f) =>
      writeStderr(`unknown option ${f}`)
      exit(2)
      ""
    | None => "exe"
    }
    let source = preprocess(path)
    try {
      switch compile(source, stage) {
      | Some(asm) =>
        let base = path->String.endsWith(".c")
          ? path->String.slice(~start=0, ~end=path->String.length - 2)
          : path ++ ".out"
        switch stage {
        | "asm" => writeFile(base ++ ".s", asm)
        | "exe" =>
          let runner = selfDir() ++ "/src/AsmRun.js"
          writeFile(base, `#!/bin/sh\nexec bun "${runner}" "$0" "$@"\n__ASM__\n${asm}`)
          makeExecutable(base)
        | _ => ()
        }
      | None => ()
      }
    } catch {
    | Lexer.LexError(msg, index) =>
      let (line, col) = Lexer.indexToPosition(source, index)
      writeStderr(`lex error: ${msg} at ${(line + 1)->Int.toString}:${(col + 1)->Int.toString}`)
      exit(1)
    | Ast.CompileError(msg) =>
      writeStderr(`error: ${msg}`)
      exit(1)
    }
  }
}

main()
