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
  | Assign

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

let precedence = op => switch op {
  | Assign => 1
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
      | list{Assign, ...rest} if precedence(Assign) >= minPrec =>
        parseExpression(rest, ~minPrec=precedence(Assign))
        ->Result.flatMap(((right, rest2)) => {
          climb(BinaryOp(Assign, left, right), rest2)
        })
      | _ => Ok((left, tokens))
      }
    }

    climb(left, rest)
  })
}

let parseDeclaration = (tokens: list<token>) => {
  Console.log(tokens->List.toArray)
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

let parseStatement = (tokens: list<token>) => {
  let? Ok(stmt, tail) = switch tokens {
    | list{Semicolon, ...tail} => Ok(Null, tail)
    | list{
      Return,
      ...tail
    } =>
      parseExpression(tail)->Result.flatMap(((expr, tail1)) => {
        switch tail1 {
        | list{Semicolon, ...rest} => Ok(Return(expr), rest)
        | _ => Error("Expected semicolon")
        }
      })
    | list{
      ...tail
    } =>
      parseExpression(tail)->Result.flatMap(((expr, tail1)) => {
        switch tail1 {
        | list{Semicolon, ...rest} => Ok(Return(expr), rest)
        | _ => Error("Expected semicolon")
        }
      })
  }

  Ok(Statement(stmt), tail)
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
      Console.log(body->List.toArray)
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
    | Assign => "Assign"
    }
    `${pad}${operation}(\n${prettyPrint(Expression(left), indent + 1)},\n${prettyPrint(Expression(right), indent+1)})`
  }
}

