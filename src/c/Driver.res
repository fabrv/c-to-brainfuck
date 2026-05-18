open Bindings

let main = async () => {
  switch (argv->Array.get(2), argv->Array.get(3)) {
  | (Some("--lex"), Some(inputPath)) =>
    let source = await file(inputPath)->File.text
    switch Lexer.tokenize(source) {
    | Error(error, index) =>
      let (line, col) = source->Lexer.indexToPosition(index)
      Console.log2(error, `at (${(line+1)->Int.toString}:${(col+1)->Int.toString})`)
      Process.process->Process.exitWithCode(1)
    | Ok(tokens) =>
      Console.log(tokens->List.toArray)
    }
  | (Some("--parse"), Some(inputPath)) =>
    let source = await file(inputPath)->File.text
    switch Lexer.tokenize(source) {
    | Error(error, index) =>
      let (line, col) = source->Lexer.indexToPosition(index)
      Console.log2(error, `at (${(line+1)->Int.toString}:${(col+1)->Int.toString})`)
      Process.process->Process.exitWithCode(1)
    | Ok(tokens) =>
      let tree = Parser.parse(tokens)->Result.map(tree => {
        tree->Parser.prettyPrint(2)
      })

      switch tree {
      | Ok(res) => Console.log(res)
      | Error(e) =>
        Console.log2("ParseError", e)
        Process.process->Process.exitWithCode(1)
      }
    }
  | (Some("--codegen"), Some(inputPath)) =>
    let source = await file(inputPath)->File.text
    switch Lexer.tokenize(source) {
    | Error(error, index) =>
      let (line, col) = source->Lexer.indexToPosition(index)
      Console.log2(error, `at (${(line+1)->Int.toString}:${(col+1)->Int.toString})`)
      Process.process->Process.exitWithCode(1)
    | Ok(tokens) =>
      switch Parser.parse(tokens) {
      | Ok(tree) => Console.log(CodeGenerator.generate(tree)) // Console.log(CodeGenerator.generate(tree, 0))
      | Error(e) =>
        Console.log2("ParseError", e)
        Process.process->Process.exitWithCode(1)
      }
    }
  | _ =>
    Console.log("Unknown flag or command")
    Process.process->Process.exitWithCode(1)
  }
}

await main()
