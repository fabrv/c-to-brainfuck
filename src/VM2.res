open Operations

// type half = H | L | X
type reg =
  | A
  | B
  | C
  | D
  | E
  | IP
  | FP
  | SP
  | T0 // T Regs are for internal VM uses, not exposed to users
  | T1
  | T2
  | T3
  | T4
  | T5
  | T6
  | T7
  | Flags

// type regRef = (reg, half)

let wordSize = 4
let getRegOffset = reg => (switch reg {
  | A => 0
  | B => 1
  | C => 2
  | D => 3
  | E => 4
  | IP => 5
  | FP => 6
  | SP => 7
  | T0 => 8
  | T1 => 9
  | T2 => 10
  | T3 => 11
  | T4 => 12
  | T5 => 13
  | T6 => 14
  | Flags => 15
  | T7 => 16
}) * wordSize

module Patterns = {
  let if_ = (q: int, then_: array<string>, else_: array<string>) => {
    let temp0 = q
    let temp1 = q + 1
    Array.flat([
      [
        // temp0[-] temp1[-]
        move(temp0), clearCell,
        move(1), clearCell,
        // x[temp0+temp1+x-]
        move(-temp1),
        loop([
          move(temp0), "+",
          move(1), "+",
          move(-temp1), "-"
        ]),
        // temp0[x+temp0-]
        move(temp0),
        loop([
          move(-temp0), "+",
          move(temp0), "-"
        ]),
        // +
        "+",
        // move to temp1
        move(1),
      ],
      // temp1[ code1 temp0- temp1[-] ]
      [loop([
        move(-temp1),
        then_->Array.join(""),
        move(temp0),
        "[-]", move(1), clearCell
      ])
      ],
      [
        // move to temp0
        move(-1),
      ],
      // temp0[ code2 temp0- ]
      [loop([
        move(-temp0),
        else_->Array.join(""),
        move(temp0),"[-]"
      ])],
      // return to x
      [move(-temp0)],
    ])->Array.join("")
  }

  // Checks if a 16-bit word (H, L) is non-zero using OR logic
  // tempOffset: offset to temp storage for if_ calls
  //   t0 = tempOffset     -> used for first if_ (checking H)
  //   t1 = tempOffset-1   -> used for second if_ (checking L, called from L position)
  // flagOffset: offset to flag storage
  //   trueFlag  = flagOffset     -> TRUE flag
  //   falseFlag = flagOffset+1   -> FALSE flag
  let wordIf = (tempOffset: int, flagOffset: int, then_: array<string>, else_: array<string>) => {
    let trueFlag = flagOffset
    let falseFlag = flagOffset + 1
    [
      // Clear TRUE and FALSE flag positions
      [move(trueFlag), clearCell],
      [move(1), clearCell],
      [move(-falseFlag)],
      // Check H: if non-zero set TRUE flag, else set FALSE flag
      [if_(tempOffset, [move(trueFlag), "+", move(-trueFlag)], [move(falseFlag), "+", move(-falseFlag)])],
      // Move to L, Check L: if non-zero set TRUE flag, else set FALSE flag
      // From L position, offsets to flags are one less
      [">", if_(tempOffset-1, [move(trueFlag - 1), "+", move(-(trueFlag - 1))], [move(falseFlag - 1), "+", move(-(falseFlag - 1))])],
      // Move to TRUE flag and run then_ if it exists
      [move(trueFlag - 1), "[[-]", move(-trueFlag), then_->Array.join(""), move(falseFlag), clearCell, move(-1), "]", move(-(trueFlag - 1))],
      // Move to FALSE flag and run else_ if it exists
      [move(falseFlag - 1), "[[-]", move(-falseFlag), else_->Array.join(""), move(falseFlag), "]", move(-falseFlag)],
    ]->Array.flat->Array.join("")
  }

  // Will increment a 2 mem cell value by one.
  // If low byte overflows, it will increment high by 1
  // It assumes the current location is the high cell
  let wordInc = (tempOffset: int) => {
    [
      ">+",
      if_(tempOffset-1, [], [
        "<+>"
      ]),
      "<"
    ]->Array.join("")
  }

  // Will decrement a 2 mem cell value by one.
  // If low byte overflows, it will increment high by 1
  // It assumes the current location is the high cell
  let wordDec = (tempOffset: int) => {
    [
      ">",
      if_(tempOffset-1, [], [
        "<->"
      ]),
      "-<"
    ]->Array.join("")
  }

  let moveTo = (moveOffset: int) => {
    loop([
      move(moveOffset),"+",
      move(-moveOffset),"-"
    ])
  }

  let copy = (tempOffset: int, moveOffset: int) => {
    [
      loop([
        move(tempOffset),"+",
        move(-tempOffset),
        move(moveOffset),"+",
        move(-moveOffset),"-",
      ]),
      move(tempOffset),
      moveTo(-tempOffset),
      move(-tempOffset)
    ]->Array.join("")
  }

  let crawler = [
    wordIf(2, 6, [move(10), "+", move(-10)], []),
    move(10),
    loop([
      clearCell,
      move(-10),
      moveTo(8),
      "+",
      move(1),
      moveTo(8),
      move(7),
      wordDec(6),
      wordIf(2, 6, [move(10), "+", move(-10)], []),
      move(10),
    ]),
    move(-6),
  ]->Array.join("")

  let crawlerReturn = [
    move(-12),
    loop([
      clearCell,
      move(-8)
    ]),
    move(8)
  ]->Array.join("")

  let memOperation = (rx: reg, code: array<string>) => {
    [
      move(rx->getRegOffset),
      copy(2, (T7->getRegOffset - rx->getRegOffset) + 12),
      move(1),
      copy(2, (T7->getRegOffset - rx->getRegOffset) + 12),
      move((T7->getRegOffset - rx->getRegOffset) + 11),
      crawler,
      code->Array.join(""),
      crawlerReturn,
      move(-((T7->getRegOffset - rx->getRegOffset) + 12)),
      move(-(rx->getRegOffset))
    ]->Array.join("")
  }

  let toMem = reg => [
    move(reg->getRegOffset),
    copy(2, (T7->getRegOffset - reg->getRegOffset) + 12),
    move(1),
    copy(1, (T7->getRegOffset - reg->getRegOffset) + 12),
    move((T7->getRegOffset - reg->getRegOffset) + 11),
    crawler,
  ]->Array.join("")

  let fromMem = reg => [
    crawlerReturn,
    move(-((T7->getRegOffset - reg->getRegOffset) + 12)),
    move(-(reg->getRegOffset))
  ]->Array.join("")
}

let getHighLow = (value) => {
  let mod = (n: int, m: int) => ((n % m) + m) % m
  let hex = mod(value, 65536)
  ->Int.toString(~radix=16)
  ->String.padStart(4, "0")
  ->String.slice(~start=-4)

  
  let high = hex
  ->String.substring(~start=0, ~end=2)
  ->Int.fromString(~radix=16)
  ->Option.getOr(0)

  let low = hex
  ->String.substring(~start=2)
  ->Int.fromString(~radix=16)
  ->Option.getOr(0)

  (high, low)
}

let regInc = reg => {
  [
    move(reg->getRegOffset),
    Patterns.wordInc(2),
    move(-(reg->getRegOffset)),
  ]->Array.join("")
}

let regDec = reg => {
  [
    move(reg->getRegOffset),
    Patterns.wordDec(2),
    move(-(reg->getRegOffset)),
  ]->Array.join("")
}

let add = (reg: reg) => {
  let toT0 = T0->getRegOffset - reg->getRegOffset
  [
    move(reg->getRegOffset),
    Patterns.copy(2, toT0),
    move(1),
    Patterns.copy(1, toT0),
    move(-1),
    Patterns.wordIf(2, 6, [
      move(toT0+2),
      modify(1),
      move(-(toT0+2)),
    ], []),
    move(toT0+2),
    loop([
      clearCell,
      move(-(T0->getRegOffset+2)),
      Patterns.wordInc(2),
      move(T0->getRegOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [
        move(2),
        modify(1),
        move(-2),
      ], []),
      move(2)
    ]),
    move(-(T0->getRegOffset+2))
  ]->Array.join("")
}

let sub = (reg: reg) => {
  switch reg {
    | A => [
      clearCell,
      move(1),
      clearCell,
      move(-2)
    ]->Array.join("")
    | _ =>
      let toT0 = T0->getRegOffset - reg->getRegOffset
      [
        move(reg->getRegOffset),
        Patterns.copy(2, toT0),
        move(1),
        Patterns.copy(1, toT0),
        move(-1),
        Patterns.wordIf(2, 6, [
          move(toT0+2),
          modify(1),
          move(-(toT0+2)),
        ], []),
        move(toT0+2),
        loop([
          clearCell,
          move(-(T0->getRegOffset+2)),
          Patterns.wordDec(2),
          move(T0->getRegOffset),
          Patterns.wordDec(2),
          Patterns.wordIf(2, 6, [
            move(2),
            modify(1),
            move(-2),
          ], []),
          move(2)
        ]),
        move(-(T0->getRegOffset+2))
      ]->Array.join("")
  }
}

let mul = (reg: reg) => {
  let toT1 = T1->getRegOffset
  let toT2 = T2->getRegOffset
  let regOffset = reg->getRegOffset
  [
    Patterns.copy(2, toT1),
    move(1),
    Patterns.copy(1, toT1),
    move(-1),

    move(regOffset),
    Patterns.copy(2, toT2 - regOffset),
    move(1),
    Patterns.copy(1, toT2 - regOffset),
    move(-1),
    move(-regOffset),

    clearCell,
    move(1),
    clearCell,
    move(-1),

    move(toT2),
    Patterns.wordIf(2, 6, [
      move(2),
      modify(1),
      move(-2),
    ], []),
    move(2),

    loop([
      clearCell,
      move(-(toT2+2)),

      add(T1),

      move(T2->getRegOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [
        move(2),
        modify(1),
        move(-2),
      ], []),
      move(2)
    ]),

    move(-(T2->getRegOffset+2))
  ]->Array.join("")
}

let copyRegs = (regA: reg, regB: reg) => {
  let distance = regB->getRegOffset - regA->getRegOffset
  regA == regB
  ? ""
  :[
    move(regA->getRegOffset),
    Patterns.copy(2, distance),
    ">",
    Patterns.copy(1, distance),
    move(-(regA->getRegOffset + 1)),
  ]->Array.join("")
}

let div = (reg: reg) => {
  switch reg {
  | A => [
      clearCell,
      move(1),
      clearCell,
      modify(1),
      move(-1),
    ]->Array.join("")
  | _ => [
      copyRegs(A, T0),
      "[-]>[-]<",
      copyRegs(reg, T1),
      move(T0->getRegOffset),
      Patterns.wordIf(2, 6, [move(8), "+", move(-8)], []),
      move(8),
      loop([
        clearCell,
        move(-8),
        Patterns.wordDec(2),
        move(4),
        Patterns.wordDec(2),
        Patterns.wordIf(2, 6, [], [move(8), "+", move(-8)]),
        move(8),
        loop([
          clearCell,
          move(-(T3->getRegOffset)),
          copyRegs(reg, T1),
          Patterns.wordInc(2),
          move(T3->getRegOffset),
        ]),
        move(-12),
        Patterns.wordIf(2, 6, [move(8), "+", move(-8)], []),
        move(8),
      ]),
      move(-3),
      clearCell,
      move(-(T1->getRegOffset + 1)),
    ]->Array.join("")
  }
}

let mod_ = (reg: reg) => {
  switch reg {
  | A => [
      clearCell,
      move(1),
      clearCell,
      move(-1),
    ]->Array.join("")
  | _ =>
    let toT1 = T1->getRegOffset
    let toT2 = T2->getRegOffset
    let toT3 = T3->getRegOffset
    let toT4 = T4->getRegOffset
    let toT5 = T5->getRegOffset
    let regOffset = reg->getRegOffset

    let setFlag = [move(2), modify(1), move(-2)]

    let makeSubLoop = (srcOffset: int, counterOffset: int) => loop([
      clearCell,
      move(-(counterOffset + 2)),
      move(srcOffset),
      Patterns.wordDec(2),
      move(counterOffset - srcOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, setFlag, []),
      move(2),
    ])

    let checkT1GeqT2 = {
      let subT5FromT3 = makeSubLoop(toT3, toT5)
      [
        move(toT3),
        clearCell,
        move(1),
        clearCell,
        move(-1),
        move(toT5 - toT3),
        clearCell,
        move(1),
        clearCell,
        move(-1),
        move(-toT5),
        // Copy T1 to T3
        move(toT1),
        Patterns.copy(2, toT3 - toT1),
        move(1),
        Patterns.copy(1, toT3 - toT1),
        move(-1),
        move(-toT1),
        move(toT2),
        Patterns.copy(2, toT5 - toT2),
        move(1),
        Patterns.copy(1, toT5 - toT2),
        move(-1),
        move(-toT2),
        move(toT5),
        Patterns.wordIf(2, 6, setFlag, []),
        move(2),
        subT5FromT3,
        move(-(toT5 + 2)),
        move(toT3),
        Patterns.if_(2, [], [
          move(toT1 - toT3 + 2),
          modify(1),
          move(-(toT1 - toT3 + 2)),
        ]),
        move(-toT3),
      ]->Array.join("")
    }

    let subtractT2FromT1 = {
      let innerLoop = makeSubLoop(toT1, toT4)
      [
        move(toT2),
        Patterns.copy(2, toT4 - toT2),
        move(1),
        Patterns.copy(1, toT4 - toT2),
        move(-1),
        move(-toT2),
        move(toT4),
        Patterns.wordIf(2, 6, setFlag, []),
        move(2),
        innerLoop,
        move(-(toT4 + 2)),
      ]->Array.join("")
    }

    // Main mod loop
    let mainLoopBody = [
      clearCell,
      move(-(toT1 + 2)),
      subtractT2FromT1,
      checkT1GeqT2,
      move(toT1 + 2),
    ]->Array.join("")

    [
      Patterns.copy(2, toT1),
      move(1),
      Patterns.copy(1, toT1),
      move(-1),

      move(regOffset),
      Patterns.copy(2, toT2 - regOffset),
      move(1),
      Patterns.copy(1, toT2 - regOffset),
      move(-1),
      move(-regOffset),

      move(toT2),
      Patterns.wordIf(2, 6, [
        move(-toT2),
        checkT1GeqT2,
        move(toT2),
      ], []),
      move(toT1 - toT2 + 2),

      loop([mainLoopBody]),

      move(-(toT1 + 2)),
      clearCell,
      move(1),
      clearCell,
      move(-1),
      move(toT1),
      Patterns.copy(2, -toT1),
      move(1),
      Patterns.copy(1, -toT1),
      move(-1),
      move(-toT1),
      move(toT2),
      "[-]>[-]>>>[-]>[-]<<<<<",
      move(-toT2),
    ]->Array.join("")
  }
}

let and_ = (reg: reg) => {
  let regOffset = reg->getRegOffset
  let flagPos = T0->getRegOffset + 2
  [
    move(flagPos),
    clearCell,
    move(-flagPos),
    Patterns.wordIf(2, 6, [
      move(regOffset),
      Patterns.wordIf(2, 6, [
        move(flagPos - regOffset),
        modify(1),
        move(-(flagPos - regOffset)),
      ], []),
      move(-regOffset),
    ], []),
    clearCell,
    move(1),
    clearCell,
    move(-1),
    move(flagPos),
    Patterns.moveTo(-flagPos + 1),
    move(-flagPos + 1),
    move(-1),
  ]->Array.join("")
}

let or_ = (reg: reg) => {
  let regOffset = reg->getRegOffset
  let flagPos = T0->getRegOffset + 2
  [
    move(flagPos),
    clearCell,
    move(-flagPos),
    Patterns.wordIf(2, 6, [
      move(flagPos),
      modify(1),
      move(-flagPos),
    ], []),
    move(regOffset),
    Patterns.wordIf(2, 6, [
      move(flagPos - regOffset),
      modify(1),
      move(-(flagPos - regOffset)),
    ], []),
    move(-regOffset),
    clearCell,
    move(1),
    clearCell,
    move(-1),
    move(flagPos),
    Patterns.if_(2, [
      clearCell,
      move(-flagPos + 1),
      modify(1),
      move(flagPos - 1),
    ], []),
    move(-flagPos),
  ]->Array.join("")
}

let xor_ = (reg: reg) => {
  let regOffset = reg->getRegOffset
  let flagPos = T0->getRegOffset + 2
  [
    move(flagPos),
    clearCell,
    move(-flagPos),
    Patterns.wordIf(2, 6, [
      move(flagPos),
      modify(1),
      move(-flagPos),
    ], []),
    move(regOffset),
    Patterns.wordIf(2, 6, [
      move(flagPos - regOffset),
      modify(1),
      move(-(flagPos - regOffset)),
    ], []),
    move(-regOffset),
    clearCell,
    move(1),
    clearCell,
    move(-1),
    move(flagPos),
    Patterns.if_(2, [
      modify(-1),
      Patterns.if_(2, [], [
        move(-flagPos + 1),
        modify(1),
        move(flagPos - 1),
      ]),
    ], []),
    clearCell,
    move(-flagPos),
  ]->Array.join("")
}

let push = (reg: reg) => {
  [
    copyRegs(reg, T0),
    move(T0->getRegOffset),
    Patterns.wordIf(2, 6, [move(10), "+", move(-10)],[]),
    move(10),
    loop([
      clearCell,
      move(-(T0->getRegOffset + 10)),
      Patterns.memOperation(SP, [
        Patterns.wordInc(2)
      ]),
      move(T0->getRegOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [move(10), "+", move(-10)],[]),
      move(10)
    ]),
    move(-(T0->getRegOffset + 10)),
    regInc(SP)
  ]->Array.join("")
}

let pushImmediate = (immediate: int) => {
  let (high, low) = getHighLow(immediate)

  [
    Patterns.memOperation(SP, [
      modify(high),">",modify(low),"<"
    ]),
    regInc(SP),
  ]->Array.join("")
}

let pop = (reg: reg) => {
  let toSP = Patterns.toMem(SP)++move(-8)
  let fromSP = move(8)++Patterns.fromMem(SP)

  [
    move(reg->getRegOffset),
    clearCell,
    move(1),
    clearCell,
    move(-(reg->getRegOffset+1)),
    toSP,
    loop([
      fromSP,
      move(reg->getRegOffset),"+",
      move(-(reg->getRegOffset)),
      toSP,"-",
    ]),
    move(1),
    loop([
      move(-1),
      fromSP,
      move(reg->getRegOffset+1),"+",
      move(-(reg->getRegOffset+1)),
      toSP,
      move(1),"-"
    ]),
    move(-1),
    fromSP,
    move(SP->getRegOffset),
    Patterns.wordDec(2),
    move(-(SP->getRegOffset))
  ]->Array.join("")
}

let sto = (reg: reg) => {
  switch reg {
  | A => ""
  | _ => [
    move(reg->getRegOffset),
    "[-]>[-]<",
    move(-(reg->getRegOffset)),
    Patterns.copy(2, reg->getRegOffset),
    move(1),
    Patterns.copy(1, reg->getRegOffset),
    move(-1)
  ]->Array.join("")
  }
}

let mov = (reg: reg) => {
  switch reg {
  | A => ""
  | _ => [
    "[-]>[-]<",
    move(reg->getRegOffset),
    Patterns.copy(2, -(reg->getRegOffset)),
    ">",
    Patterns.copy(1, -(reg->getRegOffset)),
    move(-(reg->getRegOffset + 1))
  ]->Array.join("")
  }
}

let ld = (reg: reg) => {
  let actualReg = reg == A ? T6 : reg

  [
    reg == A ? sto(T6) : "",
    "[-]>[-]<",
    Patterns.toMem(actualReg),
    loop([
      move(12),"+",move(-12),
      Patterns.fromMem(actualReg),"+",
      Patterns.toMem(actualReg),"-",
    ]),
    move(1),
    loop([
      move(12),"+",move(-13),
      Patterns.fromMem(actualReg),">+<",
      Patterns.toMem(actualReg),">-",
    ]),
    move(-1),
    move(12),
    Patterns.moveTo(-12),
    move(1),
    Patterns.moveTo(-12),
    move(-13),
    Patterns.fromMem(actualReg),
    reg == A ? [
      move(T6->getRegOffset),
      "[-]>[-]<",
      move(-(T6->getRegOffset))
    ]->Array.join("") : ""
  ]->Array.join("")
}

let st = (reg: reg) => {
  [
    sto(T6),
    Patterns.toMem(reg),
    "[-]>[-]<",
    Patterns.fromMem(reg),
    move(T6->getRegOffset),
    loop([
      move(-(T6->getRegOffset)),
      Patterns.memOperation(reg, ["+"]),
      move(T6->getRegOffset),"-"
    ]),
    ">",
    loop([
      move(-(T6->getRegOffset + 1)),
      Patterns.memOperation(reg, [">+<"]),
      move(T6->getRegOffset + 1),"-"
    ]),
    move(-(T6->getRegOffset + 1)),
  ]->Array.join("")
}

let ldi = (immediate: int) => {
  let (high, low) = getHighLow(immediate)
  [
    "[-]>[-]<",
    modify(high),
    ">", modify(low),"<"
  ]->Array.join("")
}

let addRegs = (a: reg, b: reg) => {
  [
    copyRegs(b, T0),
    move(T0->getRegOffset),
    Patterns.wordIf(2, 6, [move(10), "+", move(-10)], []),
    move(10),
    loop([
      clearCell,
      move(-(T0->getRegOffset + 10)),
      move(a->getRegOffset),
      Patterns.wordInc(2),
      move(-(a->getRegOffset)),
      move(T0->getRegOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [move(10), "+", move(-10)], []),
      move(10),
    ]),
    move(-(T0->getRegOffset + 10))
  ]->Array.join("")
}

let subRegs = (a: reg, b: reg) => {
  [
    copyRegs(b, T0),
    move(T0->getRegOffset),
    Patterns.wordIf(2, 6, [move(10), "+", move(-10)], []),
    move(10),
    loop([
      clearCell,
      move(-(T0->getRegOffset + 10)),
      move(a->getRegOffset),
      Patterns.wordDec(2),
      move(-(a->getRegOffset)),
      move(T0->getRegOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [move(10), "+", move(-10)], []),
      move(10),
    ]),
    move(-(T0->getRegOffset + 10))
  ]->Array.join("")
}

let loadAny = (reg, immediate) => {
  let (high, low) = getHighLow(immediate)

  [
    move(reg->getRegOffset),
    "[-]>[-]",
    modify(low),
    "<", modify(high),
    move(-(reg->getRegOffset)),
  ]->Array.join("")
}

let ldo = (reg: reg, offset: int) => {
  let (high, low) = getHighLow(offset)

  [
    move(T1->getRegOffset),
    "[-]>[-]",
    modify(low),
    "<", modify(high),
    move(-(T1->getRegOffset)),
    addRegs(T1, reg),
    ld(T1),
    move(T1->getRegOffset),
    "[-]>[-]<",
    move(-(T1->getRegOffset)),
  ]->Array.join("")
}

let shiftLeft = (reg: reg) => {
  let toT1 = T1->getRegOffset + 1 - (reg->getRegOffset + 1)
  [
    move(reg->getRegOffset + 1),
    Patterns.copy(2, toT1),
    move(-(reg->getRegOffset + 1)),
    move(T1->getRegOffset + 1),
    loop([
      move(-(T1->getRegOffset + 1)),
      add(A),  // A = A + A (double)
      move(T1->getRegOffset + 1),
      "-"
    ]),
    clearCell,
    move(-(T1->getRegOffset + 1)),
  ]->Array.join("")
}

let shiftRight = (reg: reg) => {
  switch reg {
  | A => "[-]>[-]<"
  | _ =>  [
    move(T5->getRegOffset),">++<",
    move(-(T5->getRegOffset)),
    copyRegs(reg, T6),
    move(T6->getRegOffset),
    Patterns.wordIf(2, 6, [move(10), "+", move(-10)], []),
    move(10),
    loop([
      clearCell,
      move(-(T6->getRegOffset+10)),
      div(T5),
      move(T6->getRegOffset),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [move(10), "+", move(-10)], []),
      move(10),
    ]),
    move(-(T6->getRegOffset + 10)),
    move(T5->getRegOffset),
    "[-]>[-]<",
    move(-(T5->getRegOffset))
  ]->Array.join("")
  }
}

let cmp = (reg: reg) => {
  switch reg {
  | A => [
    move(Flags->getRegOffset),
    "+",
    move(-(Flags->getRegOffset)),
  ]->Array.join("")
  | _ => [
    move(Flags->getRegOffset),
    "[-]>[-]<",
    move(-(Flags->getRegOffset)),
    copyRegs(A, T5),
    copyRegs(reg, T6),
    move(T5->getRegOffset),
    Patterns.wordIf(2, 6, [move(8), "+", move(-8)], []),
    move(4),
    Patterns.wordIf(2, 6, [move(4), "+", move(-4)], []),
    move(4),"--",
    Patterns.if_(2, ["[-]"], ["+",]),
    loop([
      clearCell,
      move(-4),
      Patterns.wordDec(2),
      move(-4),
      Patterns.wordDec(2),
      Patterns.wordIf(2, 6, [move(8), "+", move(-8)], []),
      move(4),
      Patterns.wordIf(2, 6, [move(4), "+", move(-4)], []),
      move(4),"--",
      Patterns.if_(2, ["[-]"], ["+",]),
    ]),
    move(-8),
    Patterns.wordIf(2, 6, [move(9), "+", move(-9)], [move(8), "+", move(-8)]),
    move(4),
    Patterns.wordIf(2, 6, [move(4), "-", move(-4)], []),
    "[-]>[-]<<<<[-]<[-]",
    move(-(T5->getRegOffset)),
  ]->Array.join("")
  }
}

// tst() tests if A === 0, sets Flags accordingly
// Flags.H = EQ (1 if A == 0, 0 otherwise)
// Flags.L = GT (1 if A > 0, 0 otherwise)
let tst = () => {
  [
    move(Flags->getRegOffset),
    "[-]>[-]<",
    move(-(Flags->getRegOffset)),
    Patterns.wordIf(2, 6, [
      // A is non-zero, so set GT flag (A > 0)
      move(Flags->getRegOffset + 1),
      "+",
      move(-(Flags->getRegOffset + 1)),
    ], [
      // A is zero, so set EQ flag (A == 0)
      move(Flags->getRegOffset),
      "+",
      move(-(Flags->getRegOffset)),
    ]),
  ]->Array.join("")
}

let jmp = (immediate: int) => {
  let (high, low) = getHighLow(immediate) 
  [
    move(IP->getRegOffset),
    "[-]>[-]<",
    modify(high),
    ">", modify(low),
    move(-(IP->getRegOffset + 1))
  ]->Array.join("")
}

let jeq = (value: int) => {
  [
    move(Flags->getRegOffset),
    Patterns.if_(2, [
      move(-(Flags->getRegOffset)),
      jmp(value),
      move(Flags->getRegOffset),
    ], []),
    move(-(Flags->getRegOffset)),
  ]->Array.join("")
}

let jne = (value: int) => {
  [
    move(Flags->getRegOffset),
    Patterns.if_(2, [], [
      move(-(Flags->getRegOffset)),
      jmp(value),
      move(Flags->getRegOffset),
    ]),
    move(-(Flags->getRegOffset)),
  ]->Array.join("")
}

let jgt = (value: int) => {
  [
    move(Flags->getRegOffset + 1),
    Patterns.if_(1, [
      move(-(Flags->getRegOffset + 1)),
      jmp(value),
      move(Flags->getRegOffset + 1),
    ], []),
    move(-(Flags->getRegOffset + 1)),
  ]->Array.join("")
}

let jle = (value: int) => {
  [
    move(Flags->getRegOffset + 1),
    Patterns.if_(1, [], [
      move(-(Flags->getRegOffset + 1)),
      jmp(value),
      move(Flags->getRegOffset + 1),
    ]),
    move(-(Flags->getRegOffset + 1)),
  ]->Array.join("")
}

let jge = (value: int) => {
  [
    move(Flags->getRegOffset),
    Patterns.copy(4, 2),">",
    Patterns.copy(5, 1),">",
    Patterns.if_(4, [
      move(-(Flags->getRegOffset + 2)),
      jmp(value),
      move(Flags->getRegOffset + 2),
    ], []),
    clearCell,
    move(-(Flags->getRegOffset + 2)),
  ]->Array.join("")
}

let jlt = (value: int) => {
  [
    move(Flags->getRegOffset),
    Patterns.copy(4, 2),">",
    Patterns.copy(5, 1),">",
    Patterns.if_(4, [], [
      move(-(Flags->getRegOffset + 2)),
      jmp(value),
      move(Flags->getRegOffset + 2),
    ]),
    clearCell,
    move(-(Flags->getRegOffset + 2)),
  ]->Array.join("")
}

let jmpr = (reg: reg) => {
  [
    move(IP->getRegOffset),
    "[-]>[-]<",
    move(-(IP->getRegOffset)),
    copyRegs(reg, IP)
  ]->Array.join("")
}

let print = (reg: reg) => {
  [
    move(reg->getRegOffset + 1),
    ".",
    move(-(reg->getRegOffset + 1))
  ]->Array.join("")
}

let input = (reg: reg) => {
  [
    move(reg->getRegOffset),
    "[-]>[-]<,>,<",
    move(-(reg->getRegOffset))
  ]->Array.join("")
}

let call = (immediate: int) => {
  [
    move(FP->getRegOffset),
    "[-]>[-]<",
    move(-(FP->getRegOffset)),
    copyRegs(SP, FP),
    push(IP),
    jmp(immediate),
  ]->Array.join("")
}

let ret = pop(IP)

let inc = () => regInc
let dec = () => regDec
let nop = () => ""

let complement = [
  loadAny(T7, 0),
  copyRegs(A, T7),
  loadAny(A, 0),
  regDec(A),
  sub(T7),
  loadAny(T7, 0),
]->Array.join("")

let boolean = reg => [
  move(reg->getRegOffset),
  Patterns.wordIf(2, 6, ["[-]->[-]-<"], []),
  move(-(reg->getRegOffset)),
]->Array.join("")

let run = (instructions: array<string>) => {
  let instructionCode = (code, i) => {
    [
      loadAny(T0, i),
      move(T1->getRegOffset),
      "[-]>[-]<",
      move(-(T1->getRegOffset)),
      copyRegs(IP, T1),
      subRegs(T1, T0),
      move(T1->getRegOffset),
      Patterns.wordIf(2, 6, [], [
        move(-(T1->getRegOffset)),
        // vvv INSTRUCTION CODE vvv
        code,
        // ^^^ INSTRUCTION CODE ^^^
        regInc(IP),
        // flag "an instruction ran this pass"; a counter would wrap to 0 after 256
        move(-4),"[-]+",move(4),
        move(T1->getRegOffset),
      ]),
      move(-(T1->getRegOffset)),
    ]->Array.join("")
  }

  [
    "+",
    loop([
      clearCell,
      move(4),
      instructions->Array.mapWithIndex(instructionCode)->Array.join(""),
      move(-4),
    ])
  ]->Array.join("")
}

