open Parser

let rec generate = tree => {
  switch tree {
  | Literal(value) => `LDI ${value->Int.toString}\n`
  | UnaryOp(Negate, expr) => generate(expr) + `DEC A\nNOT A\n`
  | UnaryOp(BitwiseComp, expr) => generate(expr) + `NOT A\n`
  | BinaryOp(op, left, right) =>
    let operation = switch op {
    | Multiply => "MUL"
    | Divide => "DIV"
    | Add => "ADD"
    | Substract => "SUB"
    | Mod => "MOD"
    }

    `${generate(right)}
PUSH A
${generate(left)}
POP B
${operation} B
`
  | ReturnStatement(expr) => generate(expr) + `RET\n`
  | Function(name, body) => `${name}:\n${generate(body)}`
  | Program(body) => `_main:
CALL main
JMP _end
${generate(body)}
_end:`
  }
}

