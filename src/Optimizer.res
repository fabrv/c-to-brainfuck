open Prelude

type tokens = 
| Move(int)
| Modify(int)
| LBracket
| RBracket
| Input
| Output
| Debug
| NoOp

let charToToken = (char) => {
  switch char {
  | "[" => LBracket
  | "]" => RBracket
  | "." => Output
  | "," => Input
  | "#" => Debug
  | _ => NoOp
  }
}

let isMove = char => [">", "<"]->Array.includes(char)
let isModify = char => ["+", "-"]->Array.includes(char)

let countChar = (value, toFind) =>
  value
  ->List.filter(char => char == toFind)
  ->List.length

let calcMoves = value => {
  let left = value->countChar("<")
  let right = value->countChar(">")

  right - left
}

let calcModifies = value => {
  let inc = value->countChar("+")
  let dec = value->countChar("-")

  inc - dec
}

let rec tokenize = (chars: ListExt.t<string>) => {
  switch chars {
  | list{} => (list{}, list{})
  | list{head, ...tail} if (["[", "]", ".", ",", "#"]->Array.includes(head)) =>
    let (siblings, final) = tokenize(tail)
    (list{head->charToToken, ...siblings}, final)
  | list{head, ...tail} if (head == "+" || head == "-") =>
    let (moves, remaining) = tail->ListExt.span(isModify)
    let (siblings, final) = tokenize(remaining)
    let token = Modify(list{head, ...moves}->calcModifies)
    (list{token, ...siblings}, final)
  | list{head, ...tail} if (head == "<" || head == ">") =>
    let (moves, remaining) = tail->ListExt.span(isMove)
    let (siblings, final) = tokenize(remaining)
    let token = Move(list{head, ...moves}->calcMoves)
    (list{token, ...siblings}, final)
  | list{_, ...tail} => tokenize(tail)
  }
}

let tokensToCode = token => switch token {
  | Modify(val) => Operations.modify(val)
  | Move(val) => Operations.move(val)
  | Input => ","
  | Output => "."
  | Debug => "#"
  | LBracket => "["
  | RBracket => "]"
  | NoOp => ""
}

let run = source =>
  source
  ->String.replaceAll("\n", "")
  ->String.split("")
  ->List.fromArray
  ->tokenize
  ->Tuple.fst
  ->List.toArray
  ->Array.map(tokensToCode)
  ->Array.join("")