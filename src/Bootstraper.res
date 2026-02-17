open Operations
open Prelude
open Snippets

type reg =
| IP
| FP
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
| FP => 6
| SP => 7
}

let intToReg = int => switch int {
| 0 => A
| 1 => B
| 2 => C
| 3 => D
| 4 => E
| 5 => IP
| 6 => FP
| 7 => SP
| _ => A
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
| TempReg(sourceTemp) => [
  toTemp(tempReg),
  clearCell,
  fromTemp(tempReg),
  toTemp(sourceTemp),
  loop([
    fromTemp(sourceTemp),
    toTemp(tempReg),
    modify(1),
    fromTemp(tempReg),
    toTemp(sourceTemp),
    modify(-1)
  ]),
  fromTemp(sourceTemp)
  ]->Array.join("")
}

let toMem = value => switch value {
  | Reg(reg, position) =>
    [
      loadTemp(HT, Reg(reg, position)),
      toTemp(HT),
      ">>>[-]<<<[>>>+<<<-]>>>[>>>[-]<<<[>>>+<<<-]+>>>-]+<"
    ]->Array.join("")
  | Literal(value) =>
    let offset = 25
    move(offset + (value * 3))
  | TempReg(treg) => [
    loadTemp(HT, TempReg(treg)),
    toTemp(HT),
    ">>>[-]<<<[>>>+<<<-]>>>[>>>[-]<<<[>>>+<<<-]+>>>-]+<"
  ]->Array.join("")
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

let regsToValue: regs => value = regs => switch regs {
| Reg(reg, position) => Reg(reg, position)
| TempReg(reg) => TempReg(reg) 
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

let if_ = (value: value, pos, neg) => {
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
    if_(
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
    if_(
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

let _int16Sub = (regA: reg, value: value) => {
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

let mul = (regA: regs, value: value) => {
  let (toA, fromA) = directionsFromRegs(regA)

  [
    TempStack.push(regsToValue(regA)),
    TempStack.push(regsToValue(regA)),
    TempStack.push(value),
    toA,
    clearCell,
    fromA,
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      move(-3),
      loop([
        fromMem(),
        toA,
        modify(1),
        fromA,
        toMem(Reg(E, Low)),
        move(-6),
        modify(-1),
      ]),
      move(-3),
      loop([
        move(2),
        modify(1),
        move(1),
        modify(1),
        move(-3),
        modify(-1)
      ]),
      move(2),
      loop([
        move(-2),
        modify(1),
        move(2),
        modify(-1)
      ]),
      move(4),
      modify(-1),
    ]),
    fromMem(),
    TempStack.pop(None),
    TempStack.pop(None),
    TempStack.pop(None),
  ]->Array.join("")
}

let while_ = (value: value, body: array<string>) => {
  let (toA, fromA) = directionsFromVal(value)

  switch value {
  | Literal(val) if val !== 0 => [
    TempStack.push(Literal(1)),
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      body->Array.join(""),
      toMem(Reg(E, Low)),
      move(-3)
    ]),
    fromMem()
  ]->Array.join("")
  | Literal(val) if val === 0 => ""
  | _ => [
    toA,
    loop([
      fromA,
      body->Array.join(""),
      toA
    ]),
    fromA
  ]->Array.join("")
  }
}

let moveValue = (dest: regs, source: value) => {
  let (toDest, fromDest) = directionsFromRegs(dest)
  let (toSource, fromSource) = directionsFromVal(source)

  switch source {
  | Literal(val) =>
    [
      toDest,
      clearCell,
      modify(val),
      fromDest
    ]->Array.join("")
  | TempReg(_) | Reg(_, _) =>
    [
      toDest,
      clearCell,
      fromDest,
      toSource,
      loop([
        fromSource,
        toDest,
        modify(1),
        fromDest,
        toSource,
        modify(-1)
      ]),
      fromSource
    ]->Array.join("")
  }
}

let div = (regA: regs, value: value) => [
  loadTemp(FT, value),
  while_(regA->regsToValue, [
    sub(regA, Literal(1)),
    sub(TempReg(FT), Literal(1)),
    if_(TempReg(FT), [], [
      add(TempReg(ET), Literal(1)),
      if_(regA->regsToValue, [
        loadTemp(FT, value),
      ], [])
    ])
  ]),
  moveValue(regA, TempReg(ET)),
  loadTemp(FT, Literal(0))
]->Array.join("")

let mod = (regA: regs, value: value) => {
  let (toDest, fromDest) = directionsFromRegs(regA)

  [
    loadTemp(FT, value),
    while_(regA->regsToValue, [
      sub(regA, Literal(1)),
      sub(TempReg(FT), Literal(1)),
      if_(TempReg(FT), [], [
        if_(regA->regsToValue, [
          loadTemp(FT, value),
        ], [])
      ])
    ]),
    TempStack.push(value),
    TempStack.pop(Some(regA)),
    toTemp(FT),
    loop([
      fromTemp(FT),
      toDest,
      modify(-1),
      fromDest,
      toTemp(FT),
      modify(-1)
    ]),
    fromTemp(FT),
  ]->Array.join("")
}

let and_ = (regA: regs, value: value) => {
  let (toDest, fromDest) = directionsFromRegs(regA)
  [
    if_(regA->regsToValue, [
      if_(value, [
        toDest,
        clearCell,
        modify(1),
        fromDest
      ], [
        toDest,
        clearCell,
        fromDest,
      ])
    ], [
      toDest,
      clearCell,
      fromDest,
    ])
  ]->Array.join("")
}

let or_ = (regA: regs, value: value) => {
  let (toDest, fromDest) = directionsFromRegs(regA)
  [
    if_(regA->regsToValue, [
      toDest,
      clearCell,
      modify(1),
      fromDest
    ], [
      if_(value, [
        toDest,
        clearCell,
        modify(1),
        fromDest
      ], [
        toDest,
        clearCell,
        fromDest,
      ])
    ])
  ]->Array.join("")
}

let xor = (regA: regs, value: value) => {
  let (toDest, fromDest) = directionsFromRegs(regA)
  [
    if_(regA->regsToValue, [
      if_(value, [
        toDest,
        clearCell,
        fromDest,
      ], [
        toDest,
        clearCell,
        modify(1),
        fromDest
      ])
    ], [
      if_(value, [
        toDest,
        clearCell,
        modify(1),
        fromDest
      ], [
        toDest,
        clearCell,
        fromDest,
      ])
    ])
  ]->Array.join("")
}

let shl = (regA: regs, value: value) => {
  [
    TempStack.push(value),
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      mul(regA, Literal(2)),
      toMem(Reg(E, Low)),
      move(-3),
      modify(-1)
    ]),
    fromMem(),
    TempStack.pop(None)
  ]->Array.join("")
}

let shr = (regA: regs, value: value) => {
  [
    TempStack.push(value),
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      div(regA, Literal(2)),
      toMem(Reg(E, Low)),
      move(-3),
      modify(-1)
    ]),
    fromMem(),
    TempStack.pop(None)
  ]->Array.join("")
}

let eq = sub

type case = (value, array<string>)
let cond = (a: regs, cases: array<case>, default: array<string>) => {
  [
    loadTemp(DT, regsToValue(a)),
    cases->ArrayExt.toReverse->Array.reduce(default, (acc, (value, expr)) => {
      [
        TempStack.push(TempReg(DT)),
        TempStack.pop(Some(a)),
        eq(a, value),
        if_(regsToValue(a), acc, expr),
      ]
    })->Array.join(""),
    moveValue(a, TempReg(DT))
  ]->Array.join("")
}

let complement = (regs: regs) => {
  [
    TempStack.push(regs->regsToValue),
    toMem(Reg(E, Low)),
    move(-3),
    "<->[<->-]<[>+<-]>",
    fromMem(),
    TempStack.pop(Some(regs)),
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

let toInt16Mem = value => switch value {
  | Reg(reg, _) =>
    [
      loadTemp(GT, Reg(reg, High)),
      loadTemp(HT, Reg(reg, Low)),
      toTemp(GT),
      loop([
        move(786),
        modify(1),
        move(-786),
        modify(-1),
      ]),
      move(1),
      loop([
        move(786),
        modify(1),
        move(-786),
        modify(-1),
      ]),
      move(786),
      int16Crawler
    ]->Array.join("")
  | Literal(value) =>
    let offset = 811
    move(offset + (value * 4))
  | TempReg(_) => "ToDo"
}

let fromInt16Mem = (~literal=?) => {
  switch literal {
  | Some(val) => move(-(811 + (val * 4)))
  | None => [
      "<<<[<<<<]",
      move(-804)
    ]->Array.join("")
  }
}

let ld = (regA: regs, value: value) => {
  let from = switch value {
  | Literal(val) => fromInt16Mem(~literal=val)
  | _ => fromInt16Mem()
  }
  [
    TempStack.push(Literal(0)),
    TempStack.push(Literal(0)),
    moveValue(regA, Literal(0)),
    toInt16Mem(value),
    loop([
      from,
      toMem(Reg(E, Low)),
      move(-3),
      modify(1),
      move(-3),
      modify(1),
      fromMem(),
      toInt16Mem(value),
      modify(-1)
    ]),
    from,
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      toInt16Mem(value),
      modify(1),
      from,
      toMem(Reg(E, Low)),
      move(-3),
      modify(-1),
    ]),
    fromMem(),
    TempStack.pop(None),
    TempStack.pop(Some(regA))
  ]->Array.join("")
}

let st = (regA: regs, value: value) => {
  let from = switch value {
  | Literal(val) => fromInt16Mem(~literal=val)
  | _ => fromInt16Mem()
  }
  [
    toInt16Mem(value),
    clearCell,
    from,
    TempStack.push(regA->regsToValue),
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      toInt16Mem(value),
      modify(1),
      from,
      toMem(Reg(E, Low)),
      move(-3),
      modify(-1),
    ]),
    fromMem(),
    TempStack.pop(None),
  ]->Array.join("")
}

module Stack = {
  let push = (Reg(reg, position): regWithPos) => {
    let high = position == High
    [
      TempStack.push(Reg(reg, position)),
      toInt16Mem(Reg(SP, Low)),
      clearCell,
      fromInt16Mem(),
      toReg(reg, ~high=high),
      loop([
        fromReg(reg, ~high=high),
        toInt16Mem(Reg(SP, Low)),
        modify(1),
        fromInt16Mem(),
        toReg(reg, ~high=high),
        modify(-1),
      ]),
      fromReg(reg, ~high=high),
      TempStack.pop(Some(Reg(reg, position))),
      int16Increment(SP)
    ]->Array.join("")
  }

  let pop = (maybeReg: option<regWithPos>) => {
    switch maybeReg {
      | Some(Reg(reg, position)) => [
        toInt16Mem(Reg(SP, Low)),
        move(-4),
        loop([
          fromInt16Mem(),
          toReg(reg, ~high=position == High),
          modify(1),
          fromReg(reg, ~high=position == High),
          toInt16Mem(Reg(SP, Low)),
          move(-4),
          modify(-1),
        ]),
        fromInt16Mem(),
        int16Decrement(SP),
      ]->Array.join("")
      | None => [
        toInt16Mem(Reg(SP, Low)),
        move(-4),
        clearCell,
        fromInt16Mem(),
        int16Decrement(SP)
      ]->Array.join("")
    }
  }
}

let readMem = (dest: regs, memAddr: int) => {
  let (toDest, fromDest) = directionsFromRegs(dest)
  [
    toDest,
    clearCell,
    fromDest,
    toMem(Literal(memAddr)),
    loop([
      fromMem(~literal=memAddr),
      toDest,
      modify(1),
      fromDest,
      toMem(Literal(memAddr)),
      modify(-1),
    ]),
    fromMem(~literal=memAddr),
  ]->Array.join("")
}

let cmp = (regA: regs, value: value) => {
  [
    TempStack.push(regA->regsToValue),
    TempStack.push(value),
    loadTemp(ET, value),
    and_(TempReg(ET), regA->regsToValue),
    while_(TempReg(ET), [
      toMem(Reg(E, Low)),
      move(-3),
      modify(-1),
      fromMem(),
      sub(regA, Literal(1)),
      TempStack.pop(Some(TempReg(ET))),
      TempStack.push(TempReg(ET)),
      and_(TempReg(ET), regA->regsToValue),
    ]),
    TempStack.pop(Some(TempReg(ET))),
    if_(regA->regsToValue, [], [
      if_(TempReg(ET), [
        toMem(Literal(254)),
        modify(1),
        fromMem(~literal=254),
      ], [
        toMem(Literal(255)),
        modify(1),
        fromMem(~literal=255),
      ])
    ]),
    loadTemp(ET, Literal(0)),
    TempStack.pop(Some(regA))
  ]->Array.join("")
}

// TODO: THIS EVENTUALLY HAS TO USE 16bit ADD
let addInstructions = (offset: int) => {
  let aToA = [(Literal(0), [
    TempStack.push(Reg(A, Low)),
    toMem(Reg(E, Low)),
    move(-3),
    loop([
      fromMem(),
      toReg(A),
      modify(1),
      fromReg(A),
      toMem(Reg(E, Low)),
      move(-3),
      modify(-1),
    ]),
    fromMem(),
    TempStack.pop(None),
  ])]

  let instructions = [1,2,3,4,5,6,7]->Array.map(reg => (Literal(reg + offset), [add(Reg(A, Low), Reg(reg->intToReg, Low))]))

  aToA->Array.concat(instructions)
}

// TODO: THIS EVENTUALLY HAS TO USE 16bit SUB
let subInstructions = (offset: int) => {
  let aToA = [(Literal(offset), [load(A, 0)])]

  let instructions = [1,2,3,4,5,6,7]->Array.map(reg => (Literal(reg + offset), [sub(Reg(A, Low), Reg(reg->intToReg, Low))]))

  aToA->Array.concat(instructions)
}

// TODO: THIS EVENTUALLY HAS TO USE 16bit MUL
let mulInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [mul(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let divInstructions = (offset: int) => {
  let aToA = [(Literal(offset), [load(A, 1)])]
  let instructions = [1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [div(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
  aToA->Array.concat(instructions)
}

let modInstructions = (offset: int) => {
  let aToA = [(Literal(offset), [load(A, 0)])]
  let instructions = [1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [mod(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
  aToA->Array.concat(instructions)
}

let andInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [and_(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let orInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [or_(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let xorInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [xor(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let shlInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [shl(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let shrInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [shr(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let movInstructions = (offset: int) => {
  let aToA = [(Literal(offset), [])]
  let instructions = [1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [moveValue(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
  aToA->Array.concat(instructions)
}

let stoInstructions = (offset: int) => {
  let aToA = [(Literal(offset), [])]
  let instructions = [1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [moveValue(Reg(reg->intToReg, Low), Reg(A, Low))])
  )
  aToA->Array.concat(instructions)
}

let ldInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [ld(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let stInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [st(Reg(A, Low), Reg(reg->intToReg, Low))])
  )
}

let ldi = (offset: int) => {
  (Literal(offset), [
    int16Increment(IP),
    ld(Reg(A, Low), Reg(IP, Low)),
  ]) 
}

let ldoInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(offset + reg), [
      int16Increment(IP),
      ld(Reg(A, Low), Reg(IP, Low)),
      add(Reg(A, Low), Reg(reg->intToReg, Low)),
      ld(Reg(A, Low), Reg(A, Low))
    ]) 
  )
}

let cmpInstructions = (offset: int) => {
  let aToA = [(Literal(offset), [
    toMem(Literal(255)),
    modify(1),
    fromMem(~literal=255)
  ])]
  let instructions = [1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [cmp(Reg(reg->intToReg, Low), Reg(A, Low))])
  )
  aToA->Array.concat(instructions)
}

let tst = (offset: int) => {
  (Literal(offset), [
    if_(Reg(A, Low), [], [
      toMem(Literal(255)),
      modify(1),
      fromMem(~literal=255)
    ])
  ])
}

let jmp = (offset: int) => {
  (Literal(offset), [
    TempStack.push(Reg(A, Low)),
    TempStack.push(Reg(A, High)),
    int16Increment(IP),
    ld(Reg(A, High), Reg(IP, Low)),
    int16Increment(IP),
    ld(Reg(A, Low), Reg(IP, Low)),
    moveValue(Reg(A, High), Reg(IP, High)),
    moveValue(Reg(A, Low), Reg(IP, Low)),
    TempStack.pop(Some(Reg(A, High))),
    TempStack.pop(Some(Reg(A, Low)))
  ])
}

let jeq = (offset: int) => {
  (Literal(offset), [
    toMem(Literal(255)),
    loop([
      fromMem(~literal=255),
      jmp(offset)->Tuple.snd->Array.join(""),
      toMem(Literal(255)),
      clearCell,
    ]),
    fromMem(~literal=255)
  ])
}

let jne = (offset: int) => {
  (Literal(offset), [
    TempStack.push(TempReg(ET)),
    readMem(TempReg(ET), 255),
    if_(TempReg(ET), [], [
      jmp(offset)->Tuple.snd->Array.join("")
    ]),
    TempStack.pop(Some(TempReg(ET))),
  ])
}

let jlt = (offset: int) => {
  (Literal(offset), [
    TempStack.push(TempReg(ET)),
    readMem(TempReg(ET), 254),
    if_(TempReg(ET), [
      jmp(offset)->Tuple.snd->Array.join("")
    ], []),
    TempStack.pop(Some(TempReg(ET))),
  ])
}

let jgt = (offset: int) => {
  (Literal(offset), [
    TempStack.push(TempReg(ET)),
    toMem(Literal(255)),
    "[<+>-]<",
    fromMem(~literal=254),
    readMem(TempReg(ET), 254),
    if_(TempReg(ET), [], [
      jmp(offset)->Tuple.snd->Array.join("")
    ]),
    TempStack.pop(Some(TempReg(ET))),
  ])
}

let jle = (offset: int) => {
  (Literal(offset), [
    TempStack.push(TempReg(ET)),
    toMem(Literal(255)),
    "[<+>-]<",
    fromMem(~literal=254),
    readMem(TempReg(ET), 254),
    if_(TempReg(ET), [
      jmp(offset)->Tuple.snd->Array.join("")
    ], []),
    TempStack.pop(Some(TempReg(ET))),
  ])
}

let jge = (offset: int) => {
  (Literal(offset), [
    TempStack.push(TempReg(ET)),
    readMem(TempReg(ET), 254),
    if_(TempReg(ET), [], [
      jmp(offset)->Tuple.snd->Array.join("")
    ]),
    TempStack.pop(Some(TempReg(ET))),
  ])
}
let call = (offset: int) => {
  (Literal(offset), [
    int16Increment(IP),
    int16Increment(IP),
    int16Increment(IP),
    Stack.push(Reg(IP, High)),
    Stack.push(Reg(IP, Low)),
    int16Decrement(IP),
    int16Decrement(IP),
    int16Decrement(IP),
    jmp(offset)->Tuple.snd->Array.join(""),
  ])
}

let ret = (offset: int) => {
  (Literal(offset), [
    Stack.pop(Some(Reg(IP, Low))),
    Stack.pop(Some(Reg(IP, High))),
  ])
}

let jmprInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg => {
    let r = reg->intToReg
    (Literal(reg + offset), [
      TempStack.push(Reg(r, High)),
      TempStack.push(Reg(r, Low)),
      moveValue(Reg(IP, High), Reg(r, High)),
      moveValue(Reg(IP, Low), Reg(r, Low)),
      TempStack.pop(Some(Reg(r, Low))),
      TempStack.pop(Some(Reg(r, High))),
    ])
  })
}

let pushInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [Stack.push(Reg(reg->intToReg, Low))])
  )
}


let popInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [Stack.pop(Some(Reg(reg->intToReg, Low)))])
  )
}

let incInstructions = (offset: int) => {
  [0, 1, 2, 3, 4, 5, 6, 7]->Array.map(reg =>
    (Literal(reg + offset), [int16Increment(reg->intToReg)])
  )
}

let noOp = (offset: int) => {
  (Literal(offset), [
    int16Increment(IP),
  ])
}

let eval = (regs) => [
  cond(regs, [
    // Arithmetics
    ...addInstructions(0),
    ...subInstructions(1*8),
    ...mulInstructions(2*8),
    ...divInstructions(3*8),
    ...modInstructions(4*8),
    ...andInstructions(5*8),
    ...orInstructions(6*8),
    ...xorInstructions(7*8),

    // Mem managment
    ...movInstructions(8*8),
    ...stoInstructions(9*8),
    ...ldInstructions(10*8),
    ...stInstructions(11*8),
    ldi(12*8),
    ...ldoInstructions(13*8),

    // Bit ops
    ...shlInstructions(14*8),
    ...shrInstructions(15*8),

    // Compare
    ...cmpInstructions(16*8),
    tst(17*8),
    jmp(18*8),
    jeq(19*8),
    jne(20*8),
    jlt(21*8),
    jgt(22*8),
    jle(23*8),
    jge(24*8),
    ...jmprInstructions(25*8),

    // Branching
    call(26*8),
    ret(27*8),

    // Stack
    ...pushInstructions(28*8),
    ...popInstructions(29*8),
    ...incInstructions(30*8),
    noOp(31*8)
  ], []),
]->Array.join("")

let runLoop = () => {[
  toInt16Mem(Reg(IP, Low)),
  loop([
    fromInt16Mem(),
    toTemp(CT),
    modify(1),
    fromTemp(CT),
    toInt16Mem(Reg(IP, Low)),
    modify(-1)
  ]),
  fromInt16Mem(),
  toTemp(CT),
  modify(-255),
  loop([
    modify(255),
    fromTemp(CT),
    eval(TempReg(CT)),
    int16Increment(IP),
    toTemp(CT),
    clearCell,
    fromTemp(CT),
    toInt16Mem(Reg(IP, Low)),
    loop([
      fromInt16Mem(),
      toTemp(CT),
      modify(1),
      fromTemp(CT),
      toInt16Mem(Reg(IP, Low)),
      modify(-1),
    ]),
    fromInt16Mem(),
    toTemp(CT),
    modify(-255),
  ]),
  fromTemp(CT)
]->Array.join("")}

let code = [
  load(A, 127),
  load(B, 3),
  load(C, 88),
  Stack.push(Reg(C, Low)),
  load(C, 23),
  Stack.push(Reg(C, Low)),
  load(C, 255),
  Stack.push(Reg(C, Low)),
  runLoop()
]->Array.join("\n")

await Bindings.write("test.brainfuck", code->Optimizer.run)
