open Prelude
open Bindings
let ops = [">", "<", "+", "-", "[", "]", ".", ","]

type operation =
| Output
| Input
| Debug

type token =
| ...operation
| Left
| Right
| Inc
| Dec
| LBracket(int)
| RBracket(int)
| NoOp

external tokenToOperation: token => operation = "%identity"

let charToToken = (char, index) => {
  switch char {
  | ">" => Right
  | "<" => Left
  | "+" => Inc
  | "-" => Dec
  | "[" => LBracket(index)
  | "]" => RBracket(index)
  | "." => Output
  | "," => Input
  | "#" => Debug
  | _ => NoOp
  }
}

let tokenize = string =>
  string
  ->String.split("")
  ->Array.mapWithIndex(charToToken)
  ->List.fromArray

type rec tree =
| OpNode(operation)
| MoveNode(int)
| ModifyNode(int)
| LoopNode(list<tree>)

type syntaxError =
| MissingClosingBracket(int)
| MissingOpeningBracket(int)

let errorMessage = error => switch error {
| MissingClosingBracket(_) => "Missing closing bracket"
| MissingOpeningBracket(_) => "Missing opening bracket"
}

let rec analyze = (tokens: list<token>, opened: int) => switch tokens {
| list{} => opened > 0 ? Error(MissingClosingBracket(tokens->List.size - 1)) : Ok(true) 
| list{LBracket(index)} => Error(MissingClosingBracket(index))
| list{RBracket(index)} => opened == 0 ? Error(MissingOpeningBracket(index)) : analyze(list{}, opened - 1)
| list{LBracket(_), ...tail} => analyze(tail, opened + 1)
| list{RBracket(index), ...tail} => opened > 0 ? analyze(tail, opened - 1) : Error(MissingOpeningBracket(index))
| list{_, ...tail} => analyze(tail, opened)
}

let isMove = token => token == Left || token == Right 
let isModify = token => token == Inc || token == Dec

let countChar = (value, toFind) =>
  value
  ->List.filter(token => token == toFind)
  ->List.length

let calcMoves = value => {
  let left = value->countChar(Left)
  let right = value->countChar(Right)

  right - left
}

let calcModifies = value => {
  let inc = value->countChar(Inc)
  let dec = value->countChar(Dec)

  inc - dec
}

let rec buildTree = (tokens: list<token>) => switch tokens {
| list{} => (list{}, list{})
| list{RBracket(_), ...tail} => (list{}, tail)
| list{LBracket(_), ...tail} =>
  let (children, remaining) = buildTree(tail)
  let (siblings, final) = buildTree(remaining)
  (list{LoopNode(children), ...siblings}, final)
| list{NoOp, ...tail} => buildTree(tail)
| list{head, ...tail} if (head == Left || head == Right) =>
  let (moves, remaining) = tail->ListExt.span(isMove)
  let (siblings, final) = buildTree(remaining)
  let token = MoveNode(list{head, ...moves}->calcMoves)
  (list{token, ...siblings}, final)
| list{head, ...tail} if (head == Inc || head == Dec) =>
  let (moves, remaining) = tail->ListExt.span(isModify)
  let (siblings, final) = buildTree(remaining)
  let token = ModifyNode(list{head, ...moves}->calcModifies)
  (list{token, ...siblings}, final)
| list{operation, ...tail} =>
  let (siblings, remaining) = buildTree(tail)
  (list{OpNode(operation->tokenToOperation), ...siblings}, remaining)
}

let parse = (tokens: list<token>) => {
  let analysis = analyze(tokens, 0)
  analysis->Result.map(_ => buildTree(tokens)->Tuple.fst)
}

let bootstrap = (code: string, input: string) => `import * as l from './lib.js'
const mem = [];
let mp = 0;
function mod(n, m) {
  return ((n % m) + m) % m;
}
let input = \`${input}\`

function read() {
  let res = input[0] ?? String.fromCharCode(0)
  input = input.substring(1)
  return res.charCodeAt(0)
}

let start = performance.now()

${code}

let end = performance.now()

console.log("Ran in ", end - start, "ms")

l.memdump(mem, mp)`

type position = (int, int)

let indexToPosition = (source, index) => {
  let rec calc = (source, index, currLine, currCol) =>
    switch (source, index, currLine, currCol) {
    | ("", _, line, col) => (line, col)
    | (_, 0, line, col) => (line, col)
    | (source, index, line, col) =>
      let newStr = source->String.substring(~start=1)
      switch source->String.charAt(0) {
      | "\n" => calc(newStr, index - 1, line + 1, 1)
      | _ => calc(newStr, index - 1, line, col + 1)
      }
    }

  switch (index) {
  | i if (i < 0 || i > source->String.length) => None
  | _ => Some(calc(source, index, 1, 1))
  }  
}


let rec generateCode = (tree: list<tree>) => {
  let generateLoop = (tree: list<tree>) => {
    switch tree {
    | list{ModifyNode(-1)} => "mem[mp] = 0;\n"
    | list{
      MoveNode(directionA),
      ModifyNode(amount),
      MoveNode(directionB),
      ModifyNode(-1),
      } if (Math.abs(directionA->Int.toFloat) == Math.abs(directionB->Int.toFloat)) =>
      `mem[mp + ${directionA->Int.toString}] = mod((mem[mp + ${directionA->Int.toString}] ?? 0) + ((mem[mp] ?? 0) * ${amount->Int.toString}), 256);
mem[mp]=0;\n`
    | list{
      MoveNode(directionA),
      ModifyNode(1),
      MoveNode(directionB),
      ModifyNode(1),
      MoveNode(directionC),
      ModifyNode(-1)
    } if ((directionA + directionB) == (-directionC)) =>
      `mem[mp + ${directionA->Int.toString}] = mem[mp] ?? 0;
mem[mp + ${(directionA + directionB)->Int.toString}] = mem[mp] ?? 0;
mem[mp] = 0;\n`
    | children => `while (mem[mp] > 0) {\n${generateCode(children)}}\n`
    }
  }

  switch tree {
  | list{} => ""
  | list{
    LoopNode(list{
      MoveNode(3),
      ModifyNode(1),
      MoveNode(-3),
      ModifyNode(-1),
    }),
    MoveNode(3),
    LoopNode(list{
      MoveNode(3),
      LoopNode(_),
      MoveNode(-3),
      LoopNode(list{
        MoveNode(3),
        ModifyNode(1),
        MoveNode(-3),
        ModifyNode(-1)
      }),
      ModifyNode(1),
      MoveNode(3),
      ModifyNode(-1),
    }),
    ModifyNode(1),
    MoveNode(n),
    ...tail
  } =>
    `//8bit crawler\nmp += ((mem[mp] * 3) + 3) + ${n->Int.toString};\n` + generateCode(tail)
  | list{
    MoveNode(-2),
    LoopNode(list{
      MoveNode(-3)
    }),
    MoveNode(n),
    ...tail
  } =>
    `//8bit crawler return\nmp = ${(23 + n)->Int.toString};\n` + generateCode(tail)
  | list{MoveNode(val), ...tail} if (val > 0) =>
    `mp = mp + ${val->Int.toString};\n` + generateCode(tail)
  | list{MoveNode(val), ...tail} if (val < 0) =>
    `mp = Math.max(0, mp + ${val->Int.toString});\n` + generateCode(tail)
  | list{MoveNode(_), ...tail} => generateCode(tail)
  | list{ModifyNode(val), ...tail} if (val == 0) => generateCode(tail)
  | list{ModifyNode(val), ...tail} =>
    `mem[mp] = mod((mem[mp] ?? 0) + ${val->Int.toString}, 256);\n` + generateCode(tail)
  | list{OpNode(Output), ...tail} => "process.stdout.write(String.fromCharCode(mem[mp] ?? 0));\n" + generateCode(tail)
  | list{OpNode(Input), ...tail} => "mem[mp] = read();\n" + generateCode(tail)
  | list{OpNode(Debug), ...tail} => "l.debug(mem, mp);\n" + generateCode(tail)
  | list{LoopNode(children), ...tail} => generateLoop(children) + generateCode(tail)
  }
}

let handleError = (error, sourceCode) => {
  let errorString = switch error {
  | MissingClosingBracket(index) | MissingOpeningBracket(index) =>
    let left = sourceCode->String.substring(~start=index - 20, ~end=index)
    let right = sourceCode->String.substring(~start=index + 1, ~end=index + 20)
    let char = sourceCode->String.charAt(index)

    let (line, col) = indexToPosition(sourceCode, index)->Option.getOr((-1, -1))

    `\x1b[31mBug at\x1b[0m ${line->Int.toString}:${col->Int.toString}

${left}\x1b[31m${char}\x1b[0m${right}

${errorMessage(error)}`
  }

  Console.error(errorString)
}

let getSourceAndInput = async (args: array<string>) => {
  let sourceFile = args->Array.at(2)
  let inputFile = args->Array.at(3)

  switch (sourceFile, inputFile) {
  | (Some(sourceDir), Some(inputDir)) =>
    let source = await file(sourceDir)->File.text
    let input = await file(inputDir)->File.text

    Ok((source, input))
  | (Some(sourceDir), None) =>
    let source = await file(sourceDir)->File.text
    Ok((source, ""))
  | _ => Error(#MissingParemeter)
  }
}

// let listen = (a: result<list<tree>, syntaxError>) => {
//   Console.log(a->Result.map(v => {
//     Console.log(v->List.toArray)
//   }))
//   a
// }

switch (await getSourceAndInput(argv)) {
| Ok((source, input)) => 
  let startTime = nanoseconds()
  
  let res = switch (
  source
  ->tokenize
  ->parse
  // ->listen
  ->Result.map(generateCode)
  ->Result.map(code => bootstrap(code, input))
  ) {
  | Error(e) => handleError(e, source)
  | Ok(output) => await write("output.js", output)
  }

  let endTime = nanoseconds()

  Console.log3("Compiled in", (endTime - startTime) / 1000000.0, "ms")
  res
| Error(#MissingParemeter) => Console.log("Missing source code file")
}
