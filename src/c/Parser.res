open Lexer

type unaryOperator =
  | BitwiseComp
  | Negate

type binaryOperator =
  | Multiply
  | Divide
  | Add
  | Substract
  | Mod

type rec tree =
  | ReturnStatement(tree)
  | Function(string, tree)
  | Program(tree)
  | Literal(int)
  | UnaryOp(unaryOperator, tree)
  | BinaryOp(binaryOperator, tree, tree)

let precedence = op => switch op {
  | Add | Substract => 1
  | Multiply | Divide | Mod => 2
}

let parseConstant = (tokens: list<token>) => {
  switch tokens {
  | list{Constant(val), ...tail} =>
    switch val->Int.fromString {
    | None => Error("Unexpected literal value")
    | Some(int) => Ok(Literal(int), tail)
    }
  | _ => Error("Expected literal")
  }
}

let rec parseExpression = (tokens: list<token>, ~minPrec: int=0) => {
  let parsePrimary = (tokens: list<token>) => {
    switch tokens {
    | list{Constant(_), ..._} => parseConstant(tokens)
    | list{Minus, ...tail} =>
      parseExpression(tail)
      ->Result.map(((expr, tail1)) => ((UnaryOp(Negate, expr), tail1)))
    | list{BitwiseComp, ...tail} =>
      parseExpression(tail)
      ->Result.map(((expr, tail1)) => ((UnaryOp(BitwiseComp, expr), tail1)))
    | list{OpenParen, ...tail} =>
      parseExpression(tail)
      ->Result.flatMap(((expr, tail1)) => {
        switch tail1 {
        | list{CloseParen, ...rest} => Ok(expr, rest)
        | _ => Error("Expected closing parenthesis ')'")
        }
      })
    | _ => Error("Unexpected expression")
    }
  }

  parsePrimary(tokens)
  ->Result.flatMap(((left, rest)) => {
    let rec climb = (left, tokens) => {
      switch tokens {
      | list{Plus, ...rest} if precedence(Add) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Add)+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Add, left, right), rest2)
        })
      | list{Asterisk, ...rest} if precedence(Multiply) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Multiply)+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Multiply, left, right), rest2)
        })
      | list{Slash, ...rest} if precedence(Divide) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Divide)+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Divide, left, right), rest2)
        })
      | list{Minus, ...rest} if precedence(Substract) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Substract)+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Substract, left, right), rest2)
        })
      | list{Percent, ...rest} if precedence(Mod) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Mod)+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Mod, left, right), rest2)
        })
      | _ => Ok((left, tokens))
      }
    }

    climb(left, rest)
  })
}

let parseStatement = (tokens: list<token>) => {
  switch tokens {
    | list{
      Return,
      ...tail
    } =>
      parseExpression(tail)->Result.flatMap(((expr, tail1)) => {
        switch tail1 {
        | list{Semicolon, ...rest} => Ok(ReturnStatement(expr), rest)
        | _ => Error("Expected semicolon")
        }
      })
    | _ => Error("Expected return statement")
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
  | ReturnStatement(body) => `${pad}ReturnStatement(\n${prettyPrint(body, indent + 1)})`
  | Function(name, body) =>
    `${pad}Function("${name}",\n${prettyPrint(body, indent + 1)})`
  | Program(body) =>
    `${pad}Program(\n${prettyPrint(body, indent + 1)})`
  | UnaryOp(op, body) =>
    let operation = switch op {
    | BitwiseComp => "BitwiseComp"
    | Negate => "Negate"
    }

    `${pad}${operation}(\n${prettyPrint(body, indent + 1)})`
  | Literal(value) => `${pad}Literal(${value->Int.toString})`
  | BinaryOp(op, left, right) =>
    let operation = switch op {
    | Add => "Add"
    | Multiply => "Multiply"
    | Divide => "Divide"
    | Substract => "Substract"
    | Mod => "Mod"
    }
    `${pad}${operation}(\n${prettyPrint(left, indent + 1)},\n${prettyPrint(right, indent+1)})`
  }
}

