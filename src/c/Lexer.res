type tokenKind =
  | Identifier
  | Constant
  | Int
  | Void
  | Return
  | OpenParen
  | CloseParen
  | OpenBrace
  | CloseBrace
  | Semicolon
  | LineComment
  | BlockComment

type pattern = {
  pattern: string,
  kind: tokenKind
}

type token = {
  kind: tokenKind,
  value: string
}

let indexToPosition = (source: string, index: int): (int, int) => {
  let substring = source->String.substring(~start=0, ~end=index)
  let lines = substring->String.split("\n")
  let line = lines->Array.length - 1
  let column = lines->Array.getUnsafe(line)->String.length
  (line, column)
}

let patterns: array<pattern> = [
  {
    pattern: "//[^\\n]*",
    kind: LineComment
  },
  {
    pattern: "/\\*[\\s\\S]*?\\*/",
    kind: BlockComment
  },
  {
    pattern: "int\\b",
    kind: Int
  },
  {
    pattern: "void\\b",
    kind: Void
  },
  {
    pattern: "return\\b",
    kind: Return
  },
  {
    pattern: "[a-zA-Z_]\\w*\\b",
    kind: Identifier
  },
  {
    pattern: "[0-9]+\\b",
    kind: Constant
  },
  {
    pattern: "\\(",
    kind: OpenParen
  },
  {
    pattern: "\\)",
    kind: CloseParen
  },
  {
    pattern: "{",
    kind: OpenBrace
  },
  {
    pattern: "}",
    kind: CloseBrace
  },
  {
    pattern: ";",
    kind: Semicolon
  },
]

let anchorWrapper = pattern => `^(?:${pattern})`->RegExp.fromString
type matchedToken = {match: string, kind: tokenKind, rest: string}

let headToken = input => {
  patterns
  ->Array.filterMap(({pattern, kind}) => {
    input
    ->String.match(anchorWrapper(pattern))
    ->Option.map(match => {
      let fullMatch = match->RegExp.Result.fullMatch
      let rest = input->String.substring(~start=fullMatch->String.length)

      {
        match: fullMatch,
        kind,
        rest
      }
    })
  })
  ->Array.reduce(None, (acc, {match, kind, rest}) => {
    let aLength = acc
    ->Option.mapOr(0, ({match}) => match->String.length)
    let bLength = match->String.length

    bLength > aLength ? Some({match, kind, rest}) : acc
  })
}

let tokenize = (source: string) => {
  let rec loop = (source: string, index: int) => {
    let str = source->String.trimStart
    let diff = source->String.length - str->String.length
  
    switch str === "" {
      | true => Ok(list{})
      | false => {
        switch str->headToken {
          | None => Error((#UnknownExpression, index+diff))
          | Some({match, rest, kind}) => {
            loop(rest, index+match->String.length+diff)
            ->Result.map(res =>  list{{kind, value: match}, ...res})
          }
        }
      }
    }
  }

  loop(source, 0)
}

// let test = `
// int intTest(void) {
//     return 2;
// }
// `->tokenize
// Console.log(test->Result.map(t => t->List.toArray))
