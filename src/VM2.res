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
  | T7 => 15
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
        "-", move(1), clearCell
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
        move(temp0),"-"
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
}

let add = (reg: reg) => {
  let toT0 = T0->getRegOffset - reg->getRegOffset
  [
    move(reg->getRegOffset),
    Patterns.copy(2, toT0),
    move(1),
    Patterns.copy(1, toT0),
    move(-1),
    Patterns.wordIf(2, 7, [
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
      Patterns.wordIf(2, 7, [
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
        Patterns.wordIf(2, 7, [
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
          Patterns.wordIf(2, 7, [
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
    Patterns.wordIf(2, 7, [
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
      Patterns.wordIf(2, 7, [
        move(2),
        modify(1),
        move(-2),
      ], []),
      move(2)
    ]),

    move(-(T2->getRegOffset+2))
  ]->Array.join("")
}
