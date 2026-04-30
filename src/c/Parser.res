open Lexer

type rec tree =
  | ReturnStatement(int)
  | Function(string, tree)
  | Program(tree)

let parseStatement = (tokens: list<token>) => {
  switch tokens {
    | list{
      Return,
      Constant(val),
      Semicolon,
      ...tail
    } =>
      switch val->Int.fromString {
      | Some(int) => Ok(ReturnStatement(int), tail)
      | None => Error("Unexpected literal value")
      }
    | list{Return, Constant(_), ..._} => Error("Expected semicolon")
    | list{Return, ..._} => Error("Expected literal")
    | _ => Error("Expected return")
  }
}

let parseFunction = (tokens: list<token>) => {
  switch tokens {
    | list{
      Int,
      Identifier(name),
      OpenParen,
      Void,
      CloseParen,
      OpenBrace,
      ...tail
    } =>
      parseStatement(tail)->Result.flatMap(((body, rest)) => {
        switch rest {
          | list{CloseBrace, ...tail1} => Ok(Function(name, body), tail1)
          | _ => Error("Expected closing brace '}'")
        }
      })
    | list{
      Int,
      Identifier(_),
      OpenParen,
      Void,
      CloseParen,
      ..._
    } => Error("Expected opening brace '{'")
    | list{
      Int,
      Identifier(_),
      OpenParen,
      ..._
    } => Error("Expected closing parenthesis ')'")
    | list{
      Int,
      Identifier(_),
      ..._
    } => Error("Expected opening parenthesis '('")
    | list{
      Int,
      ..._
    } => Error("Expected opening Identifier")
    | _ => Error("Expected function")
  }
}

let parseProgram = tokens => {
  parseFunction(tokens)->Result.flatMap(((tree, tail)) => {
    switch tail {
    | list{} => Ok(Program(tree))
    | list{_, ..._} => Error("Unexpected end of program")
    }
  })
}

let parse = tokens => {
  tokens
  ->List.filter(t => {
    switch t {
    | LineComment(_)
    | BlockComment(_) => false
    | _ => true
    }
  })
  ->parseProgram
}

let rec prettyPrint = (tree: tree, indent: int): string => {
  let pad = String.repeat("  ", indent)
  switch tree {
  | ReturnStatement(value) => `${pad}ReturnStatement(${Int.toString(value)})`
  | Function(name, body) =>
    `${pad}Function("${name}")\n${prettyPrint(body, indent + 1)}`
  | Program(body) =>
    `${pad}Program\n${prettyPrint(body, indent + 1)}`
  }
}


