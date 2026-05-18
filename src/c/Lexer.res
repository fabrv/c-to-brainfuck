type token =
  | Identifier(string)
  | Constant(string)
  | Int
  | Void
  | Return
  | OpenParen
  | CloseParen
  | OpenBrace
  | CloseBrace
  | Semicolon
  | LineComment(string)
  | BlockComment(string)
  | BitwiseComp
  | Minus
  | Decrement
  | Plus
  | Increment
  | Asterisk
  | Slash
  | Percent
  | Exclamation
  | And
  | Or
  | Equal
  | NotEqual
  | LessThan
  | GreaterThan
  | LessOrEqual
  | GreaterOrEqual
  | Assign

type pattern = {
  pattern: string,
  make: string => token,
}

let indexToPosition = (source: string, index: int): (int, int) => {
  let substring = source->String.substring(~start=0, ~end=index)
  let lines = substring->String.split("\n")
  let line = lines->Array.length - 1
  let column = lines->Array.getUnsafe(line)->String.length
  (line, column)
}

let patterns: array<pattern> = [
  {pattern: "//[^\\n]*", make: s => LineComment(s)},
  {pattern: "/\\*[\\s\\S]*?\\*/", make: s => BlockComment(s)},
  {pattern: "int\\b", make: _ => Int},
  {pattern: "void\\b", make: _ => Void},
  {pattern: "return\\b", make: _ => Return},
  {pattern: "[a-zA-Z_]\\w*\\b", make: s => Identifier(s)},
  {pattern: "[0-9]+\\b", make: s => Constant(s)},
  {pattern: "\\(", make: _ => OpenParen},
  {pattern: "\\)", make: _ => CloseParen},
  {pattern: "{", make: _ => OpenBrace},
  {pattern: "}", make: _ => CloseBrace},
  {pattern: ";", make: _ => Semicolon},
  {pattern: "\\~", make: _ => BitwiseComp},
  {pattern: "\\-\\-", make: _ => Decrement},
  {pattern: "\\-", make: _ => Minus},
  {pattern: "\\+\\+", make: _ => Increment},
  {pattern: "\\+", make: _ => Plus},
  {pattern: "\\*", make: _ => Asterisk},
  {pattern: "\\/", make: _ => Slash},
  {pattern: "\\%", make: _ => Percent},
  {pattern: "!", make: _ => Exclamation},
  {pattern: "&&", make: _ => And},
  {pattern: "\\|\\|", make: _ => Or},
  {pattern: "==", make: _ => Equal},
  {pattern: "!=", make: _ => NotEqual},
  {pattern: "<", make: _ => LessThan},
  {pattern: ">", make: _ => GreaterThan},
  {pattern: "<=", make: _ => LessOrEqual},
  {pattern: ">=", make: _ => GreaterThan},
  {pattern: "=", make: _ => Assign},
]

let anchorWrapper = pattern => `^(?:${pattern})`->RegExp.fromString
type matchedToken = {token: token, length: int, rest: string}

let headToken = input => {
  patterns
  ->Array.filterMap(({pattern, make}) => {
    input
    ->String.match(anchorWrapper(pattern))
    ->Option.map(match => {
      let fullMatch = match->RegExp.Result.fullMatch
      let rest = input->String.substring(~start=fullMatch->String.length)

      {
        token: make(fullMatch),
        length: fullMatch->String.length,
        rest,
      }
    })
  })
  ->Array.reduce(None, (acc, {token, length, rest}) => {
    let aLength = acc->Option.mapOr(0, ({length}) => length)

    length > aLength ? Some({token, length, rest}) : acc
  })
}

let tokenize = (source: string) => {
  let rec loop = (source: string, index: int) => {
    let str = source->String.trimStart
    let diff = source->String.length - str->String.length

    switch str === "" {
    | true => Ok(list{})
    | false =>
      switch str->headToken {
      | None => Error((#UnknownExpression, index + diff))
      | Some({token, length, rest}) =>
        loop(rest, index + length + diff)->Result.map(res => list{token, ...res})
      }
    }
  }

  loop(source, 0)
}

