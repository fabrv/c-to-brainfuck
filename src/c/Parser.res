open Lexer

type unaryOperator =
  | BitwiseComp
  | Negate
  | Not

type arithmeticOperator =
  | Multiply
  | Divide
  | Add
  | Subtract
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

type rec exp =
  | Literal(int)
  | UnaryOp(unaryOperator, exp)
  | BinaryOp(binaryOperator, exp, exp)
  | Var(string)
  | Assignment(exp, exp)

type rec statement =
  | Return(exp)
  | Null
  | Expression(exp)

type blockItem =
  | Statement(statement)
  | Declaration(string, option<exp>)

type rec tree =
  | Function(string, list<blockItem>)
  | Program(tree)
  | BlockItem(blockItem)
  | Expression(exp)

let precedence = (token: token) => switch token {
  | Assign => Some(1)
  | Or => Some(5)
  | And => Some(10)
  | Equal | NotEqual => Some(30)
  | LessThan | LessOrEqual => Some(35)
  | GreaterThan | GreaterOrEqual => Some(35)
  | Plus | Minus => Some(45)
  | Asterisk | Slash | Percent => Some(50)
  | _ => None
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
    | list{Identifier(name), ...tail} => Ok(Var(name), tail)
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
      | list{token, ...rest} =>
        switch precedence(token) {
        | Some(prec) if prec >= minPrec =>
          let nextMinPrec = switch token {
          | Assign => prec
          | _ => prec + 1
          }

          parseExpression(rest, ~minPrec=nextMinPrec)
          ->Result.flatMap(((right, rest2)) => {
            let expr = switch token {
            | Assign => Assignment(left, right)
            | Plus => BinaryOp(Arithmetic(Add), left, right)
            | Minus => BinaryOp(Arithmetic(Subtract), left, right)
            | Asterisk => BinaryOp(Arithmetic(Multiply), left, right)
            | Slash => BinaryOp(Arithmetic(Divide), left, right)
            | Percent => BinaryOp(Arithmetic(Mod), left, right)
            | LessThan => BinaryOp(Comparison(LessThan), left, right)
            | LessOrEqual => BinaryOp(Comparison(LessOrEqual), left, right)
            | GreaterThan => BinaryOp(Comparison(GreaterThan), left, right)
            | GreaterOrEqual => BinaryOp(Comparison(GreaterOrEqual), left, right)
            | Equal => BinaryOp(Comparison(Equal), left, right)
            | NotEqual => BinaryOp(Comparison(NotEqual), left, right)
            | And => BinaryOp(Logic(And), left, right)
            | Or => BinaryOp(Logic(Or), left, right)
            | _ => BinaryOp(Arithmetic(Add), left, right)  // Unreachable
            }
            climb(expr, rest2)
          })
        | _ => Ok((left, tokens))
        }
      | _ => Ok((left, tokens))
      }
    }

    climb(left, rest)
  })
}

let parseDeclaration = (tokens: list<token>) => {
  switch tokens {
  | list{Int, Identifier(name), Semicolon, ...tail} =>
    Ok(Declaration(name, None), tail)
  | list{Int, Identifier(name), Assign, ...tail} =>
    parseExpression(tail)->Result.flatMap(((expr, tail1)) => {
      switch tail1 {
      | list{Semicolon, ...rest} => Ok(Declaration(name, Some(expr)), rest)
      | _ => Error("Expected semicolon")
      }
    })
  | _ => Error("Expected data type")
  }
}

let parseStatement = (tokens): result<(blockItem, list<token>), string> => {
  switch tokens {
    | list{Semicolon, ...tail} => Ok(Statement(Null), tail)
    | list{
      Return,
      ...tail
    } =>
      parseExpression(tail)->Result.flatMap(((expr, tail1)) => {
        switch tail1 {
        | list{Semicolon, ...rest} => Ok(Statement(Return(expr)), rest)
        | _ => Error("Expected semicolon")
        }
      })
    | list{
      ...tail
    } =>
      parseExpression(tail)->Result.flatMap(((expr, tail1)) => {
        switch tail1 {
        | list{Semicolon, ...rest} => Ok(Statement(Expression(expr)), rest)
        | _ => Error("Expected semicolon")
        }
      })
  }
}

let parseBlockItem = (tokens: list<token>) => {
  switch tokens {
  | list{Int, ...tail} => parseDeclaration(list{Int, ...tail})
  | list{...tail} => parseStatement(tail)
  }
}

let rec parseBlock = (tokens: list<token>, ~acc=list{}) => {
  switch parseBlockItem(tokens) {
  | Ok((stmt, tail)) => parseBlock(tail, ~acc=list{...acc, stmt})
  | Error(error) =>
    Console.error(error)
    (acc, tokens)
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
      let (body, rest) = parseBlock(tail)
      switch rest {
        | list{CloseBrace, ...tail1} => Ok(Function(name, body), tail1)
        | _ => Error("Expected closing brace '}'")
      }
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
  let printStatement = statement => {
    switch statement {
    | Return(body) => `Return(\n${prettyPrint(Expression(body), indent + 1)})`
    | Null => `Null`
    | Expression(body) => `Expression(\n${prettyPrint(Expression(body), indent + 1)})`
    }
  }
  let pad = String.repeat("  ", indent)
  switch tree {
  | BlockItem(Declaration(name, expr)) =>
    switch expr {
    | Some(body) => 
      `${pad}Declaration(${name}, \n${prettyPrint(Expression(body), indent + 1)})`
    | None => `${pad}Declaration(${name})`
    }
  | BlockItem(Statement(stmt)) => pad + printStatement(stmt)
  | Function(name, body) =>
    let bodyStr = body
    ->List.toArray
    ->Array.map(blockItem => {
      let item = BlockItem(blockItem)
      prettyPrint(item, indent + 1)
    })
    ->Array.join(",\n")

    `${pad}Function(${name}, [\n\r${bodyStr}])`
  | Program(body) =>
    `${pad}Program(\n${prettyPrint(body, indent + 1)})`
  | Expression(UnaryOp(op, body)) =>
    let operation = switch op {
    | BitwiseComp => "BitwiseComp"
    | Negate => "Negate"
    | Not => "Not"
    }

    `${pad}${operation}(\n${prettyPrint(Expression(body), indent + 1)})`
  | Expression(Literal(value)) => `${pad}Literal(${value->Int.toString})`
  | Expression(Var(value)) => `${pad}Var(${value})`
  | Expression(Assignment(left, right)) =>
    `${pad}Assignment(${prettyPrint(Expression(left), indent + 1)}, ${prettyPrint(Expression(right), indent + 1)})`
  | Expression(BinaryOp(op, left, right)) =>
    let operation = switch op {
    | Arithmetic(Add) => "Add"
    | Arithmetic(Multiply) => "Multiply"
    | Arithmetic(Divide) => "Divide"
    | Arithmetic(Subtract) => "Subtract"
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
    `${pad}${operation}(\n${prettyPrint(Expression(left), indent + 1)},\n${prettyPrint(Expression(right), indent+1)})`
  }
}

