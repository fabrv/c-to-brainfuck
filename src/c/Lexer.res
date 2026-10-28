type token =
  | Identifier(string)
  | IntConst(string, string) // digits, lowercase suffix ("", "l", "u", "ul")
  | FloatConst(float)
  | CharConst(int)
  | StringLit(array<int>)
  // keywords
  | KwInt
  | KwLong
  | KwUnsigned
  | KwSigned
  | KwDouble
  | KwChar
  | KwVoid
  | KwReturn
  | KwIf
  | KwElse
  | KwDo
  | KwWhile
  | KwFor
  | KwBreak
  | KwContinue
  | KwStatic
  | KwExtern
  | KwGoto
  | KwSwitch
  | KwCase
  | KwDefault
  | KwSizeof
  | KwStruct
  | KwUnion
  // punctuation
  | Punct(string)

exception LexError(string, int)

let keywords = Dict.fromArray([
  ("int", KwInt),
  ("long", KwLong),
  ("unsigned", KwUnsigned),
  ("signed", KwSigned),
  ("double", KwDouble),
  ("char", KwChar),
  ("void", KwVoid),
  ("return", KwReturn),
  ("if", KwIf),
  ("else", KwElse),
  ("do", KwDo),
  ("while", KwWhile),
  ("for", KwFor),
  ("break", KwBreak),
  ("continue", KwContinue),
  ("static", KwStatic),
  ("extern", KwExtern),
  ("goto", KwGoto),
  ("switch", KwSwitch),
  ("case", KwCase),
  ("default", KwDefault),
  ("sizeof", KwSizeof),
  ("struct", KwStruct),
  ("union", KwUnion),
])

// Longest first, so the first match is the longest one.
let puncts = [
  "<<=", ">>=",
  "->", "++", "--", "&&", "||", "==", "!=", "<=", ">=", "<<", ">>",
  "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=",
  "(", ")", "{", "}", "[", "]", ";", ",", ".", "?", ":",
  "~", "-", "+", "*", "/", "%", "!", "&", "|", "^", "<", ">", "=",
]

let indexToPosition = (source: string, index: int): (int, int) => {
  let substring = source->String.substring(~start=0, ~end=index)
  let lines = substring->String.split("\n")
  let line = lines->Array.length - 1
  let column = lines->Array.getUnsafe(line)->String.length
  (line, column)
}

let floatRe = %re("/^(?:(?:[0-9]*\.[0-9]+|[0-9]+\.?)[eE][+-]?[0-9]+|[0-9]*\.[0-9]+|[0-9]+\.)/")
let intRe = %re("/^[0-9]+([lL][uU]|[uU][lL]|[lL]|[uU])?/")
let identRe = %re("/^[A-Za-z_][A-Za-z0-9_]*/")
let isWordChar = c => %re("/[A-Za-z0-9_.]/")->RegExp.test(c)

let matchAt = (re, rest) =>
  switch re->RegExp.exec(rest) {
  | Some(m) => Some(m->RegExp.Result.fullMatch)
  | None => None
  }

let escape = (c: string) =>
  switch c {
  | "'" => Some(39)
  | "\"" => Some(34)
  | "?" => Some(63)
  | "\\" => Some(92)
  | "a" => Some(7)
  | "b" => Some(8)
  | "f" => Some(12)
  | "n" => Some(10)
  | "r" => Some(13)
  | "t" => Some(9)
  | "v" => Some(11)
  | _ => None
  }

let tokenize = (source: string): array<token> => {
  let tokens = []
  let n = source->String.length
  let i = ref(0)
  let charAt = k => source->String.charAt(k)

  // Reads one (possibly escaped) character of a char/string literal.
  let readChar = (quote: string) => {
    let c = charAt(i.contents)
    if i.contents >= n || c == "\n" || c == quote {
      throw(LexError("bad character literal", i.contents))
    } else if c == "\\" {
      switch escape(charAt(i.contents + 1)) {
      | Some(v) =>
        i := i.contents + 2
        v
      | None => throw(LexError("unknown escape sequence", i.contents))
      }
    } else {
      i := i.contents + 1
      source->String.charCodeAt(i.contents - 1)->Option.getOr(0)
    }
  }

  while i.contents < n {
    let c = charAt(i.contents)
    let rest = source->String.slice(~start=i.contents, ~end=Math.Int.min(n, i.contents + 512))
    if c == " " || c == "\n" || c == "\t" || c == "\r" || c == "\x0b" || c == "\x0c" {
      i := i.contents + 1
    } else if c == "'" {
      i := i.contents + 1
      let v = readChar("'")
      if charAt(i.contents) != "'" {
        throw(LexError("unterminated character constant", i.contents))
      }
      i := i.contents + 1
      tokens->Array.push(CharConst(v))
    } else if c == "\"" {
      i := i.contents + 1
      let bytes = []
      while charAt(i.contents) != "\"" {
        bytes->Array.push(readChar("\""))
      }
      i := i.contents + 1
      tokens->Array.push(StringLit(bytes))
    } else {
      let start = i.contents
      let checkBoundary = len => {
        if isWordChar(charAt(start + len)) {
          throw(LexError("invalid constant", start))
        }
      }
      // A float constant must be tried before an integer one ("1.5", "1e3").
      switch (matchAt(floatRe, rest), matchAt(intRe, rest)) {
      | (Some(f), int) if int->Option.mapOr(true, s => f->String.length > s->String.length) =>
        checkBoundary(f->String.length)
        i := start + f->String.length
        tokens->Array.push(FloatConst(f->Float.fromString->Option.getOr(0.)))
      | (_, Some(s)) =>
        checkBoundary(s->String.length)
        i := start + s->String.length
        let digits = s->String.replaceRegExp(%re("/[lLuU]+$/"), "")
        let suffix = s->String.sliceToEnd(~start=digits->String.length)->String.toLowerCase
        let suffix = suffix == "lu" ? "ul" : suffix
        tokens->Array.push(IntConst(digits, suffix))
      | (None, None) =>
        switch matchAt(identRe, rest) {
        | Some(word) =>
          i := start + word->String.length
          tokens->Array.push(keywords->Dict.get(word)->Option.getOr(Identifier(word)))
        | None =>
          switch puncts->Array.find(p => rest->String.startsWith(p)) {
          | Some(p) =>
            i := start + p->String.length
            tokens->Array.push(Punct(p))
          | None => throw(LexError(`unexpected character '${c}'`, start))
          }
        }
      }
    }
  }
  tokens
}

let tokenToString = t =>
  switch t {
  | Identifier(s) => s
  | IntConst(d, s) => d ++ s
  | FloatConst(f) => f->Float.toString
  | CharConst(c) => `'${String.fromCharCode(c)}'`
  | StringLit(_) => "<string>"
  | Punct(p) => p
  | _ => "<keyword>"
  }
