open Bindings

let main = async () => {
  switch (argv->Array.get(2), argv->Array.get(3)) {
  | (Some("--lex"), Some(inputPath)) =>
    let source = await file(inputPath)->File.text
    switch Lexer.tokenize(source) {
    | Error(error, index) =>
      let (line, col) = source->Lexer.indexToPosition(index)
      Console.log2(error, `at (${line->Int.toString}:${col->Int.toString})`)
      Process.process->Process.exitWithCode(1)
    | Ok(tokens) =>
      Console.log(tokens->List.toArray)
    }
  | _ => Process.process->Process.exitWithCode(1)
  }
}

await main()
