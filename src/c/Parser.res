open Lexer

type unaryOperator =
  | BitwiseComp
  | Negate
  | Not

type arithmeticOperator =
  | Multiply
  | Divide
  | Add
  | Substract
  | Mod

type logicOperator =
  | And
  | Or

type comparisonOperator =
  | Equal
  | NotEqual
  | LessThan
  | LessOrEqual
  | GreaterThan
  | GreaterOrEqual

type binaryOperator =
  | Arithmetic(arithmeticOperator)
  | Logic(logicOperator)
  | Comparison(comparisonOperator)

type rec tree =
  | ReturnStatement(tree)
  | Function(string, tree)
  | Program(tree)
  | Literal(int)
  | UnaryOp(unaryOperator, tree)
  | BinaryOp(binaryOperator, tree, tree)

let precedence = op => switch op {
  | Logic(Or) => 5
  | Logic(And) => 10
  | Comparison(Equal) | Comparison(NotEqual) => 30
  | Comparison(LessThan) | Comparison(LessOrEqual) => 35
  | Comparison(GreaterThan) | Comparison(GreaterOrEqual) => 35
  | Arithmetic(Add) | Arithmetic(Substract) => 45
  | Arithmetic(Multiply) | Arithmetic(Divide) | Arithmetic(Mod) => 50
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
    | list{Exclamation, ...tail} =>
      parseExpression(tail)
      ->Result.map(((expr, tail1)) => ((UnaryOp(Not, expr), tail1)))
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
      | list{Plus, ...rest} if precedence(Arithmetic(Add)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Arithmetic(Add))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Arithmetic(Add), left, right), rest2)
        })
      | list{Asterisk, ...rest} if precedence(Arithmetic(Multiply)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Arithmetic(Multiply))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Arithmetic(Multiply), left, right), rest2)
        })
      | list{Slash, ...rest} if precedence(Arithmetic(Divide)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Arithmetic(Divide))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Arithmetic(Divide), left, right), rest2)
        })
      | list{Minus, ...rest} if precedence(Arithmetic(Substract)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Arithmetic(Substract))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Arithmetic(Substract), left, right), rest2)
        })
      | list{Percent, ...rest} if precedence(Arithmetic(Mod)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Arithmetic(Mod))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Arithmetic(Mod), left, right), rest2)
        })
      | list{LessThan, ...rest} if precedence(Comparison(LessThan)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Comparison(LessThan))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Comparison(LessThan), left, right), rest2)
        })
      | list{LessOrEqual, ...rest} if precedence(Comparison(LessOrEqual)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Comparison(LessOrEqual))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Comparison(LessOrEqual), left, right), rest2)
        })
      | list{GreaterThan, ...rest} if precedence(Comparison(GreaterThan)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Comparison(GreaterThan))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Comparison(GreaterThan), left, right), rest2)
        })
      | list{GreaterOrEqual, ...rest} if precedence(Comparison(GreaterOrEqual)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Comparison(GreaterOrEqual))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Comparison(GreaterOrEqual), left, right), rest2)
        })
      | list{Equal, ...rest} if precedence(Comparison(Equal)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Comparison(Equal))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Comparison(Equal), left, right), rest2)
        })
      | list{NotEqual, ...rest} if precedence(Comparison(NotEqual)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Comparison(NotEqual))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Comparison(NotEqual), left, right), rest2)
        })
      | list{And, ...rest} if precedence(Logic(And)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Logic(And))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Logic(And), left, right), rest2)
        })
      | list{Or, ...rest} if precedence(Logic(Or)) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Logic(Or))+1)
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Logic(Or), left, right), rest2)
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
    | Not => "Not"
    }

    `${pad}${operation}(\n${prettyPrint(body, indent + 1)})`
  | Literal(value) => `${pad}Literal(${value->Int.toString})`
  | BinaryOp(op, left, right) =>
    let operation = switch op {
    | Arithmetic(Add) => "Add"
    | Arithmetic(Multiply) => "Multiply"
    | Arithmetic(Divide) => "Divide"
    | Arithmetic(Substract) => "Substract"
    | Arithmetic(Mod) => "Mod"
    | Comparison(LessThan) => "LessThan"
    | Comparison(Equal) => "Equal"
    | Comparison(NotEqual) => "NotEqual"
    | Comparison(LessOrEqual) => "LessOrEqual"
    | Comparison(GreaterThan) => "GreaterThan"
    | Comparison(GreaterOrEqual) => "GreaterOrEqual"
    | Logic(And) => "And"
    | Logic(Or) => "Or"
    }
    `${pad}${operation}(\n${prettyPrint(left, indent + 1)},\n${prettyPrint(right, indent+1)})`
  }
}

