open Parser

let rec generate = tree => {
  switch tree {
  | ReturnStatement(value) => `LDI ${value->Int.toString}\nRET\n`
  | Function(name, body) => `${name}:\n${generate(body)}`
  | Program(body) => `_main:
CALL main
JMP _end
${generate(body)}
_end:`
  }
}

