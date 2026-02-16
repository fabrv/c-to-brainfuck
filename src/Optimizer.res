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

let tokenize = (chars: ListExt.t<string>) => {
  let tokens = ref(list{})
  let remaining = ref(chars)

  let continue = ref(true)
  while continue.contents {
    switch remaining.contents {
    | list{} => continue := false
    | list{head, ...tail} if (["[", "]", ".", ",", "#"]->Array.includes(head)) => {
        tokens := list{head->charToToken, ...tokens.contents}
        remaining := tail
      }
    | list{head, ...tail} if (head == "+" || head == "-") => {
        let (moves, rest) = tail->ListExt.span(isModify)
        let token = Modify(list{head, ...moves}->calcModifies)
        tokens := list{token, ...tokens.contents}
        remaining := rest
      }
    | list{head, ...tail} if (head == "<" || head == ">") => {
        let (moves, rest) = tail->ListExt.span(isMove)
        let token = Move(list{head, ...moves}->calcMoves)
        tokens := list{token, ...tokens.contents}
        remaining := rest
      }
    | list{_, ...tail} => remaining := tail
    }
  }

  (tokens.contents->List.reverse, list{})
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
  //->StringExt.newLineEvery(100)
