open Bindings

let main = async () => {
  switch (argv->Array.get(2), argv->Array.get(3)) {
  | (Some("run"), Some(inputPath)) =>
    let source = await file(inputPath)->File.text
    switch Assembler.assemble(source) {
    | Error(msg) => Console.error(msg)
    | Ok(bf) =>
      switch MicroInterpreter.run(bf) {
      | Error(_) => Console.error("Runtime error")
      | Ok(mem) => MicroInterpreter.memdump(mem, 0)
      }
    }
  | (Some(inputPath), Some(outputPath)) =>
    let source = await file(inputPath)->File.text
    switch Assembler.assemble(source) {
    | Error(msg) => Console.error(msg)
    | Ok(bf) =>
      await write(outputPath, bf)
      Console.log(`Written to ${outputPath}`)
    }
  | _ =>
    Console.error("Usage:")
    Console.error("  bun run src/Main.js <input.asm> <output.bf>")
    Console.error("  bun run src/Main.js run <input.asm>")
  }
}

main()->ignore
