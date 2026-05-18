open VM2

let rec prettyPrint = (tree: list<Compiler.tree>, level) => {
  let operationToString = (op: Compiler.operation) => {
    switch op {
      | Output => "Output"
      | Input => "Input"
      | Debug => "Debug"
    }
  }

  let offset = "  "->String.repeat(level)
  let str = switch tree {
    | list{} => ""
    | list{ModifyNode(q), ...tail} =>
      `ModifyNode(${q->Int.toString}),\n${prettyPrint(tail, level)}`
    | list{MoveNode(q), ...tail} =>
      `MoveNode(${q->Int.toString}),\n${prettyPrint(tail, level)}`
    | list{OpNode(op), ...tail} =>
      `${op->operationToString},\n${prettyPrint(tail, level)}`
    | list{LoopNode(body), ...tail} =>
      `LoopNode(list{\n${prettyPrint(body, level+1)}\n${offset}}),\n${prettyPrint(tail, level)}`
  }

  offset+str
}

let main = () => {
  let code = [
    ldi(1234),
    sto(B),
    boolean(A),
    complement,
    // Patterns.wordDec(2),
    "#",
  ]->Array.join("")

  Console.log(code)

  // code
  // ->Compiler.tokenize
  // ->Compiler.parse
  // ->Result.map(t => {
  //   t->prettyPrint(0)->Console.log
  // })->ignore

  MicroInterpreter.run(code)
}

main()->ignore
