open Prelude
open Bindings
let ops = [">", "<", "+", "-", "[", "]", ".", ","]

type operation =
| Left
| Right
| Inc
| Dec
| Output
| Input
| Debug

type token =
| ...operation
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

let rec buildTree = (tokens: list<token>) => switch tokens {
| list{} => (list{}, list{})
| list{RBracket(_), ...tail} => (list{}, tail)
| list{LBracket(_), ...tail} =>
  let (children, remaining) = buildTree(tail)
  let (siblings, final) = buildTree(remaining)
  (list{LoopNode(children), ...siblings}, final)
| list{NoOp, ...tail} => buildTree(tail)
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

console.log("Runned in ", end - start, "ms")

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

let rec generateCode = (tree: list<tree>) => switch tree {
| list{} => ""
| list{OpNode(Left), ...tail} => "mp = mp > 0 ? mp - 1 : 0;\n" + generateCode(tail)
| list{OpNode(Right), ...tail} => "mp++;\n" + generateCode(tail)
| list{OpNode(Inc), ...tail} => "mem[mp] = mod((mem[mp] ?? 0) + 1, 256);\n" + generateCode(tail)
| list{OpNode(Dec), ...tail} => "mem[mp] = mod((mem[mp] ?? 0) - 1, 256);\n" + generateCode(tail)
| list{OpNode(Output), ...tail} => "process.stdout.write(String.fromCharCode(mem[mp] ?? 0));\n" + generateCode(tail)
| list{OpNode(Input), ...tail} => "mem[mp] = read();\n" + generateCode(tail)
| list{OpNode(Debug), ...tail} => "l.debug(mem, mp);\n" + generateCode(tail)
| list{LoopNode(children), ...tail} => `while (mem[mp] > 0) {
  ${generateCode(children)}}
${generateCode(tail)}`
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

switch (await getSourceAndInput(argv)) {
| Ok((source, input)) => 
  let startTime = nanoseconds()
  
  let res = switch (
  source
  ->tokenize
  ->parse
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
