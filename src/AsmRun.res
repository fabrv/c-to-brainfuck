// Runs an assembly program on the reference interpreter.
//   bun src/AsmRun.js program.asm [--dump] [--interp] [--profile]
// Runs on the JIT (AsmJit) by default; --interp uses the reference interpreter.
// stdout receives the program's OUT bytes; the exit code is the low byte of A.
// --dump prints the final registers and memory to stderr (same format as
// `BFRUN_DUMP=1 runtime/bfrun`).
open Bindings

let readStdin: unit => array<int> = %raw(`() => Array.from(require("fs").readFileSync(0))`)
let writeBytes: array<int> => unit = %raw(`bytes => { if (bytes.length) process.stdout.write(Buffer.from(bytes)) }`)
let writeStderr: string => unit = %raw(`s => process.stderr.write(s + "\n")`)
let exit: int => unit = %raw(`code => process.exit(code)`)

// Executed-instruction counts per source line, hottest first.
let profileReport = (source, counts: array<int>) => {
  let lines = source->String.split("\n")->Array.filter(l => {
    let t = l->Assembler.stripComment
    t != ""
  })
  let total = counts->Array.reduce(0, (a, b) => a + b)
  let rows = counts->Array.mapWithIndex((c, i) => (c, i))
  rows->Array.sort(((a, _), (b, _)) => Int.toFloat(b - a))
  let top = rows->Array.slice(~start=0, ~end=40)->Array.map(((c, i)) =>
    `${c->Int.toString}\t${i->Int.toString}\t${lines->Array.get(i)->Option.getOr("")}`
  )
  // per function: attribute each instruction to the closest preceding
  // label that is not a local (".L") label
  let perFn = Dict.make()
  let current = ref("?")
  lines->Array.forEachWithIndex((l, i) => {
    let t = l->Assembler.stripComment
    if t->String.endsWith(":") && !(t->String.startsWith(".")) && !(t->String.includes(".")) {
      current := t
    }
    let c = counts->Array.get(i)->Option.getOr(0)
    perFn->Dict.set(current.contents, perFn->Dict.get(current.contents)->Option.getOr(0) + c)
  })
  let fns = perFn->Dict.toArray
  fns->Array.sort(((_, a), (_, b)) => Int.toFloat(b - a))
  let fnRows = fns->Array.slice(~start=0, ~end=25)->Array.map(((name, c)) => `${c->Int.toString}\t${name}`)
  `total executed: ${total->Int.toString}\n--- by function\n${fnRows->Array.join("\n")}\n--- by line\n` ++
  top->Array.join("\n")
}

let main = async () => {
  switch argv->Array.get(2) {
  | None =>
    writeStderr("usage: bun src/AsmRun.js program.asm [--dump]")
    exit(255)
  | Some(path) =>
    let source = await file(path)->File.text
    // compiled executables embed their assembly after a marker line
    let source = switch source->String.indexOf("\n__ASM__\n") {
    | -1 => source
    | i => source->String.sliceToEnd(~start=i + 9)
    }
    switch AsmInterpreter.decode(source) {
    | Error(msg) =>
      writeStderr(msg)
      exit(255)
    | Ok(prog) =>
      let input = prog.ops->Array.includes(AsmInterpreter.opInp) ? readStdin() : []
      let profile = argv->Array.includes("--profile")
        ? Some(Array.make(~length=prog.ops->Array.length, 0))
        : None
      let useInterpreter = profile->Option.isSome || argv->Array.includes("--interp")
      let execute = () =>
        useInterpreter ? AsmInterpreter.run(prog, ~input, ~profile?) : AsmJit.run(prog, ~input)
      switch execute() {
      | m =>
        switch profile {
        | Some(counts) => writeStderr(profileReport(source, counts))
        | None => ()
        }
        writeBytes(m.output)
        if argv->Array.includes("--dump") {
          writeStderr(AsmInterpreter.dump(m))
        }
        exit(m.r->Array.getUnsafe(0)->land(0xFF))
      | exception AsmInterpreter.RuntimeError(msg) =>
        writeStderr(`runtime error: ${msg}`)
        exit(255)
      }
    }
  }
}

await main()
