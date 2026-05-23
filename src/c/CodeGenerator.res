open Parser
open Prelude

type reg = A | B | C | D | E | IP | FP | SP

let regToString = reg => switch reg {
| A => "A"
| B => "B"
| C => "C"
| D => "D"
| E => "E"
| IP => "IP"
| FP => "FP"
| SP => "SP"
}

type instr =
  | ADD(reg)
  | SUB(reg)
  | MUL(reg)
  | DIV(reg)
  | MOD(reg)
  | AND(reg)
  | OR(reg)
  | XOR(reg)
  | NOT
  | MOV(reg)
  | STO(reg)
  | ST(reg)
  | LDI(int)
  | LDO(reg, int)
  | SHL(reg)
  | SHR(reg)
  | CMP(reg)
  | TST
  | JMP(string)
  | JEQ(string)
  | JNE(string)
  | JLT(string)
  | JGT(string)
  | JLE(string)
  | JGE(string)
  | JMPR(reg)
  | CALL(string)
  | PUSH(reg)
  | POP(reg)
  | INC(reg)
  | DEC(reg)
  | OUT(reg)
  | INP(reg)
  | BOOL(reg)
  | RET
  | Label(string)
  | DEBUG

let rec generateADT = (tree, next) => {
  switch tree {
  | Expression(Literal(value)) => (list{LDI(value)}, next)
  | Expression(UnaryOp(op, expr)) =>
    let (code, c1) = generateADT(Expression(expr), next)
    let opInstr = switch op {
    | Negate => list{DEC(A), NOT}
    | BitwiseComp => list{NOT}
    | Not =>
      list{
        TST,
        JEQ(`.L${(c1+1)->Int.toString}`),
        LDI(0),
        JMP(`.L${(c1+2)->Int.toString}`),
        Label(`.L${(c1+1)->Int.toString}`),
        LDI(1),
        Label(`.L${(c1+2)->Int.toString}`),
      }
    }
    
    (
      list{
        ...code,
        ...opInstr
      },
      c1+2
    )
  | Expression(BinaryOp(Arithmetic(op), left, right)) =>
    let operation = switch op {
    | Multiply => MUL(B)
    | Divide => DIV(B)
    | Add => ADD(B)
    | Substract => SUB(B)
    | Mod => MOD(B)
    }

    let (rightCode, c1) = generateADT(Expression(right), next)
    let (leftCode, c2) = generateADT(Expression(left), c1)

    (
      list{
        ...rightCode,
        PUSH(A),
        ...leftCode,
        POP(B),
        operation
      },
      c2
    )
  | Expression(BinaryOp(Logic(op), left, right)) =>
    let (leftCode, c1) = generateADT(Expression(left), next)
    let (rightCode, c2) = generateADT(Expression(right), c1)

    (
      list{
        ...leftCode,
        TST,
        switch op {
        | And => JEQ(`.L${(c2+1)->Int.toString}`)
        | Or => JNE(`.L${(c2+1)->Int.toString}`)
        },
        ...rightCode,
        TST,
        switch op {
        | And => JEQ(`.L${(c2+1)->Int.toString}`)
        | Or => JNE(`.L${(c2+1)->Int.toString}`)
        },
        switch op {
        | And => LDI(1)
        | Or => LDI(0)
        },
        JMP(`.L${(c2+2)->Int.toString}`),
        Label(`.L${(c2+1)->Int.toString}`),
        switch op {
        | And => LDI(0)
        | Or => LDI(1)
        },
        Label(`.L${(c2+2)->Int.toString}`),
      },
      c2+2
    )
  | Expression(BinaryOp(Comparison(op), left, right)) =>
    let (rightCode, c1) = generateADT(Expression(right), next)
    let (leftCode, c2) = generateADT(Expression(left), c1)
    (
      list{
        ...rightCode,
        PUSH(A),
        ...leftCode,
        POP(B),
        CMP(B),
        switch op {
        | Equal => JEQ(`.L${(c2+1)->Int.toString}`)
        | NotEqual => JNE(`.L${(c2+1)->Int.toString}`)
        | LessThan => JLT(`.L${(c2+1)->Int.toString}`)
        | GreaterThan => JGT(`.L${(c2+1)->Int.toString}`)
        | LessOrEqual => JLE(`.L${(c2+1)->Int.toString}`)
        | GreaterOrEqual => JGE(`.L${(c2+1)->Int.toString}`)
        },
        LDI(0),
        JMP(`.L${(c2+2)->Int.toString}`),
        Label(`.L${(c2+1)->Int.toString}`),
        LDI(1),
        Label(`.L${(c2+2)->Int.toString}`)
      },
      c2+2
    )
  | BlockItem(Statement(Return(expr))) =>
    let (code, c) = generateADT(Expression(expr), next)
    (
      list{...code, RET},
      c
    )
  | Function(name, body) =>
    let (code, c) = body
    ->List.reduce((list{}, next), ((adt, counter), item) => {
      let (code, c) = generateADT(BlockItem(item), counter)
      
      (
        list{...code, ...adt},
        c
      )
    })

    (
      list{Label(name), ...code},
      c
    )
  | Program(body) =>
    let (code, c) = generateADT(body, next)

    (
      list{
        Label("_main"),
        CALL("main"),
        JMP("_end"),
        ...code,
        Label("_end")
      },
      c
    )
  }
}

let toString = (instructions) => {
  let instrToString = (instruction: instr) => {
    switch instruction {
    | ADD(reg) => `  ADD ${reg->regToString}`
    | SUB(reg) => `  SUB ${reg->regToString}`
    | MUL(reg) => `  MUL ${reg->regToString}`
    | DIV(reg) => `  DIV ${reg->regToString}`
    | MOD(reg) => `  MOD ${reg->regToString}`
    | AND(reg) => `  AND ${reg->regToString}`
    | OR(reg) => `  OR ${reg->regToString}`
    | XOR(reg) => `  XOR ${reg->regToString}`
    | NOT => `  NOT`
    | MOV(reg) => `  MOV ${reg->regToString}`
    | STO(reg) => `  STO ${reg->regToString}`
    | ST(reg) => `  ST ${reg->regToString}`
    | LDI(imm) => `  LDI ${imm->Int.toString}`
    | LDO(reg, offset) => `  LDO ${reg->regToString} ${offset->Int.toString}`
    | SHL(reg) => `  SHL ${reg->regToString}`
    | SHR(reg) => `  SHR ${reg->regToString}`
    | CMP(reg) => `  CMP ${reg->regToString}`
    | TST => `  TST`
    | JMP(label) => `  JMP ${label}`
    | RET => `  RET`
    | DEBUG => `  DEBUG`
    | JEQ(label) => `  JEQ ${label}`
    | JNE(label) => `  JNE ${label}`
    | JLT(label) => `  JLT ${label}`
    | JGT(label) => `  JGT ${label}`
    | JLE(label) => `  JLE ${label}`
    | JGE(label) => `  JGE ${label}`
    | JMPR(reg) => `  JMPR ${reg->regToString}`
    | CALL(label) => `  CALL ${label}`
    | PUSH(reg) => `  PUSH ${reg->regToString}`
    | POP(reg) => `  POP ${reg->regToString}`
    | INC(reg) => `  INC ${reg->regToString}`
    | DEC(reg) => `  DEC ${reg->regToString}`
    | OUT(reg) => `  OUT ${reg->regToString}`
    | INP(reg) => `  INP ${reg->regToString}`
    | BOOL(reg) => `  BOOL ${reg->regToString}`
    | Label(label) => `${label}:`
    }
  }

  instructions
  ->List.map(instrToString)
  ->List.toArray
  ->Array.join("\n")
}

let generate = (tree) => {
  generateADT(tree, 0)
  ->Tuple.fst
  ->toString
}
