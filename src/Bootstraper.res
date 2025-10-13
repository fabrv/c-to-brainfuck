open Operations
type reg =
| IP
| BP
| SP
| A
| B
| C
| D
| E

let regToInt = reg => switch reg {
| A => 0
| B => 1
| C => 2
| D => 3
| E => 4
| IP => 5
| BP => 6
| SP => 7
}

type tempRegs = 
| AT
| BT
| CT
| DT
| ET
| FT
| GT
| HT

type position = High | Low
type regWithPos = Reg(reg, position)
type regs = Reg(reg, position) | TempReg(tempRegs)
type value = Reg(reg, position) | Literal(int) | TempReg(tempRegs)

let regsToVal = (regs: regs): value => switch regs {
| Reg(reg, position) => Reg(reg, position)
| TempReg(tempReg) => TempReg(tempReg)
}

let tempToInt = temp => switch temp {
| AT => 0
| BT => 1
| CT => 2
| DT => 3
| ET => 4
| FT => 5
| GT => 6
| HT => 7
}

let regSize = 2

let toReg = (reg, ~high=false) => {
  let val = regToInt(reg)
  let toLow = high ? 0 : 1
  move((val * regSize) + toLow)
}

let fromReg = (reg, ~high=false) => {
  let val = regToInt(reg)
  let toLow = high ? 0 : 1
  move(-1 * ((val * regSize) + toLow))
}

let toTemp = tempRegs => {
  move((regSize * 8) + tempRegs->tempToInt)
}

let fromTemp = tempRegs => {
  move(-1 * ((regSize * 8) + tempRegs->tempToInt))
}

let toHex = int => {
  int
  ->Int.toString(~radix=16)
  ->String.padStart(4, "0")
  ->String.slice(~start=-4)
}

let splitHex = hex => {
  let hexHigh = hex->String.substring(~start=0, ~end=2)
  let hexLow = hex->String.substring(~start=2)

  (hexHigh, hexLow)
}

let toDecimal = hex => {
  hex
  ->Int.fromString(~radix=16)
  ->Option.getOr(0)
}

let rec load = (reg, num, ~high=false) => {
  if (high == false && num > 255) {
    let (highHex, lowHex) = num->toHex->splitHex 

    [
      load(reg, toDecimal(highHex), ~high=true),
      load(reg, toDecimal(lowHex), ~high=false)
    ]->Array.join("")
  } else {
    [
      toReg(reg, ~high=high),
      clearCell,
      modify(num),
      fromReg(reg, ~high=high)
    ]->Array.join("")
  }
}

let clearReg = (reg, ~high=false) => [
  toReg(reg, ~high=high),
  clearCell,
  fromReg(reg, ~high=high)
]->Array.join("")

let toBinary = "[>+<[-]]>[<+>-]<"

let loadTemp = (tempReg, value) => switch value {
| Reg(reg, position) =>
  let high = position === High
  [
    toTemp(tempReg),
    clearCell,
    fromTemp(tempReg),
    toReg(reg, ~high=high),
    loop([
      fromReg(reg, ~high=high),
      toTemp(tempReg),
      modify(1),
      ">+<",
      fromTemp(tempReg),
      toReg(reg, ~high=high),
      modify(-1)
    ]),
    fromReg(reg, ~high=high),
    toTemp(tempReg),
    move(1),
    loop([
      move(-1),
      fromTemp(tempReg),
      toReg(reg, ~high=high),
      modify(1),
      fromReg(reg, ~high=high),
      toTemp(tempReg),
      ">-"
    ]),
    move(-1),
    fromTemp(tempReg)
  ]->Array.join("")
| Literal(value) => [
  toTemp(tempReg),
  clearCell,
  modify(value),
  fromTemp(tempReg),
  ]->Array.join("")
| TempReg(_) => "ToDo"
}

let toMem = value => switch value {
  | Reg(reg, position) =>
    [
      loadTemp(HT, Reg(reg, position)),
      toTemp(HT),
      ">>>[-]<<<[>>>+<<<-]>>>[>>>[-]<<<[>>>+<<<-]+>>>-]+<"
    ]->Array.join("")
  | Literal(value) =>
    let offset = Math.abs((value % 255)->Int.toFloat)->Float.toInt + 25
    move(offset + (value * 3))
  | TempReg(_) => "ToDo"
}


let fromMem = (~literal=?) => switch literal {
  | None => [
    "<<[<<<]",
    fromTemp(HT)
  ]->Array.join("")
  | Some(value) =>
    let offset = Math.abs((value % 255)->Int.toFloat)->Float.toInt + 25
    move(-(offset + (value * 3)))
}

let directionsFromVal = value => switch value {
| Literal(_) => ("", "")
| Reg(reg, position) =>
  let high = position === High
  (toReg(reg, ~high=high), fromReg(reg, ~high=high))
| TempReg(reg) =>
  (toTemp(reg), fromTemp(reg))
}

let directionsFromRegs = (value: regs) => switch value {
| Reg(reg, position) =>
  let high = position === High
  (toReg(reg, ~high=high), fromReg(reg, ~high=high))
| TempReg(reg) =>
  (toTemp(reg), fromTemp(reg))
}

module TempStack = {
  let push = value => {
    let (to, from) = directionsFromVal(value) 

    let code = switch value {
    | Reg(_, _) | TempReg(_) =>
      [
        toMem(Reg(E, Low)),
        clearCell,
        fromMem(),
        to,
        loop([
          from,
          toMem(Reg(E, Low)),
          modify(1),
          fromMem(),
          toTemp(AT),
          modify(1),
          fromTemp(AT),
          to,
          modify(-1)
        ]),
        from,
        toTemp(AT),
        loop([
          fromTemp(AT),
          to,
          modify(1),
          from,
          toTemp(AT),
          modify(-1)
        ]),
        fromTemp(AT)
      ]->Array.join("")
    | Literal(value) => [
        toMem(Reg(E, Low)),
        clearCell,
        modify(value),
        fromMem()
      ]->Array.join("")
    }

    [
      code,
      toReg(E, ~high=false),
      modify(1),
      fromReg(E, ~high=false),
    ]->Array.join("")
  }

 let pop = (reg: option<regs>) => switch reg {
  | None => [
    toReg(E, ~high=false),
    modify(-1),
    fromReg(E, ~high=false),
    toMem(Reg(E, Low)),
    clearCell,
    fromMem(),
  ]->Array.join("")
  | Some(reg) =>
    let (to, from) = directionsFromRegs(reg)
    [
      toReg(E, ~high=false),
      modify(-1),
      fromReg(E, ~high=false),
      to,
      clearCell,
      from,
      toMem(Reg(E, Low)),
      loop([
        fromMem(),
        to,
        modify(1),
        from,
        toMem(Reg(E, Low)),
        modify(-1)
      ]),
      fromMem(),
    ]->Array.join("")
 }
}

let cond = (value: value, pos, neg) => {
  [
    TempStack.push(Literal(1)),
    TempStack.push(value),
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      pos->Array.join(""),
      toMem(Reg(E, Low)),
      move(-3),
      clearCell,
      move(-3),
      modify(-1),
      move(3),
    ]),
    move(-3),
    loop([
      fromMem(),
      neg->Array.join(""),
      toMem(Reg(E, Low)),
      move(-6),
      modify(-1),
    ]),
    fromMem(),
    TempStack.pop(None),
    TempStack.pop(None),
  ]->Array.join("\n")
}

let int16Increment = (reg: reg) => {
  [
    toReg(reg, ~high=false),
    modify(1),
    fromReg(reg, ~high=false),
    cond(
      Reg(reg, Low),
      [],
      [
        toReg(reg, ~high=true),
        modify(1),
        fromReg(reg, ~high=true)
      ]
    )
  ]->Array.join("")
}

let int16Decrement = (reg: reg) => {
  [
    cond(
      Reg(reg, Low),
      [],
      [
        toReg(reg, ~high=true),
        modify(-1),
        fromReg(reg, ~high=true)
      ]
    ),
    toReg(reg, ~high=false),
    modify(-1),
    fromReg(reg, ~high=false),
  ]->Array.join("")
}

let internalOr = (Reg(regA, positionA): regWithPos, Reg(regB, positionB): regWithPos) => [
  TempStack.push(Reg(regA, positionA)),
  toMem(Reg(E, Low)),
  move(-3),
  "[<+>-]<",
  toBinary,
  "[>+<-]>",
  fromMem(),
  TempStack.push(Reg(regB, positionB)),
  toMem(Reg(E, Low)),
  move(-3),
  "[<+>-]<",
  toBinary,
  "[>+<-]>",
  "[<<<+>>>-]",
  fromMem(),
  TempStack.pop(None),
  TempStack.pop(Some(TempReg(BT))),
]->Array.join("")

let int16Add = (regA: reg, value: value) => {
  switch value {
  | Literal(val) if (val < 0) => Array.make(~length={Math.abs(val->Int.toFloat)->Float.toInt}, int16Decrement(regA))->Array.join("")
  | Literal(val) if (val > 0) => Array.make(~length={Math.abs(val->Int.toFloat)->Float.toInt}, int16Increment(regA))->Array.join("")
  | Literal(_) => ""
  | Reg(regB, _)  => 
    [
      TempStack.push(Reg(regB, High)),
      TempStack.push(Reg(regB, Low)),
      internalOr(Reg(regB, High), Reg(regA, Low)),
      toTemp(BT),
      loop([
        fromTemp(BT),
        int16Decrement(regB),
        int16Increment(regA),
        internalOr(Reg(regB, High), Reg(regB, Low)),
        toTemp(BT),
      ]),
      fromTemp(BT),
      TempStack.pop(Some(Reg(regB, Low))),
      TempStack.pop(Some(Reg(regB, High))),
    ]->Array.join("")
  | TempReg(_) => "ToDO"
  }
}

let add = (regA: regs, value: value) => {
  let (toA, fromA) = directionsFromRegs(regA)
  let (toB, fromB) = directionsFromVal(value)

  switch value {
  | Literal(val) => [
      toA,
      modify(val),
      fromA
    ]->Array.join("")
  | TempReg(_) | Reg(_, _) => [
      TempStack.push(value),
      toB,
      loop([
        fromB,
        toA,
        modify(1),
        fromA,
        toB,
        modify(-1)
      ]),
      fromB,
      toMem(Reg(E, Low)),
      move(-3),
      loop([
        fromMem(),
        toB,
        modify(1),
        fromB,
        toMem(Reg(E, Low)),
        move(-3),
        modify(-1)
      ]),
      fromMem(),
      TempStack.pop(None),
    ]->Array.join("")
  }
}

let sub = (regA: regs, value: value) => {
  let (toA, fromA) = directionsFromRegs(regA)
  let (toB, fromB) = directionsFromVal(value)

  switch value {
  | Literal(val) => [
      toA,
      modify(-val),
      fromA
    ]->Array.join("")
  | TempReg(_) | Reg(_, _) => [
      TempStack.push(value),
      toB,
      loop([
        fromB,
        toA,
        modify(-1),
        fromA,
        toB,
        modify(-1)
      ]),
      fromB,
      toMem(Reg(E, Low)),
      move(-3),
      loop([
        fromMem(),
        toB,
        modify(1),
        fromB,
        toMem(Reg(E, Low)),
        move(-3),
        modify(-1)
      ]),
      fromMem(),
      TempStack.pop(None),
    ]->Array.join("")
  }
}

let complement = (regs: regs) => {
  [
    TempStack.push(regs->regsToVal),
    toMem(Reg(E, Low)),
    move(-3),
    "<->[<->-]<[>+<-]>#",
    fromMem(),
    TempStack.pop(Some(regs)),
    debug,
  ]->Array.join("")
}

let int16Sub = (regA: reg, value: value) => {
  switch value {
  | Literal(val) if (val < 0) => Array.make(~length={Math.abs(val->Int.toFloat)->Float.toInt}, int16Increment(regA))->Array.join("")
  | Literal(val) if (val > 0) => Array.make(~length={Math.abs(val->Int.toFloat)->Float.toInt}, int16Decrement(regA))->Array.join("")
  | Literal(_) => ""
  | Reg(regB, _)  => 
    [
      TempStack.push(Reg(regB, High)),
      TempStack.push(Reg(regB, Low)),
      internalOr(Reg(regB, High), Reg(regA, Low)),
      toTemp(BT),
      loop([
        fromTemp(BT),
        int16Decrement(regB),
        int16Decrement(regA),
        internalOr(Reg(regB, High), Reg(regB, Low)),
        toTemp(BT),
      ]),
      fromTemp(BT),
      TempStack.pop(Some(Reg(regB, Low))),
      TempStack.pop(Some(Reg(regB, High))),
    ]->Array.join("")
  | TempReg(_) => "ToDO"
  }
}

let code = [
  load(A, "0503"->toDecimal),
  load(B, "0001"->toDecimal),
  int16Sub(B, Reg(A, Low))
]->Array.join("\n")

await Bindings.write("test.brainfuck", code->Optimizer.run)