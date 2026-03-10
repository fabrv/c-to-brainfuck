open Test
open VM2

let microRun = MicroInterpreter.run
let interpreterRun = Interpreter.run

// Helper to compare memories from both interpreters
let compareMem = (bfCode: string, memLength: int) => {
  let microMem = bfCode->microRun->Result.getOr([])
  let interpMem = bfCode->interpreterRun->Result.getOr([])

  let microSlice = microMem->Array.slice(~end=memLength)
  let interpSlice = interpMem->Array.slice(~end=memLength)

  (microSlice, interpSlice)
}

describe("Interpreter Idioms", () => {
  describe("ClearCell [-]", () => {
    test("clears a cell with value", () => {
      let bfCode = "+++++[-]"
      let (micro, interp) = compareMem(bfCode, 5)

      expect(interp)->Expect.toEqual(micro)
    })

    test("clears a cell that is already zero", () => {
      let bfCode = "[-]"
      let (micro, interp) = compareMem(bfCode, 5)

      expect(interp)->Expect.toEqual(micro)
    })

    test("clears cell at different position", () => {
      let bfCode = ">>>+++++[-]<<<"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("multiple clear cells", () => {
      let bfCode = "+++[-]>++[-]>++++[-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("ClearWord [-]>[-]", () => {
    test("clears two adjacent cells", () => {
      let bfCode = "+++++>+++<[-]>[-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("clears word that is already zero", () => {
      let bfCode = "[-]>[-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("clears word at offset position", () => {
      let bfCode = ">>>>+++++>+++<[-]>[-]<<<<<"
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("Split [>+>>+<<<-]", () => {
    test("splits value to two positions", () => {
      // Split current cell to offset +1 and +3
      let bfCode = "+++++[>+>>+<<<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("splits zero value", () => {
      let bfCode = "[>+>>+<<<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("splits to adjacent cells", () => {
      // Split current cell to offset +1 and +2
      let bfCode = "+++++++++[>+>+<<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("splits with existing values at destinations", () => {
      // Put values at destinations first, then split
      let bfCode = ">++>+++<<+++++[>+>+<<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("Translate [>+<-]", () => {
    test("translates value forward", () => {
      let bfCode = "+++++[>+<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("translates value backward", () => {
      let bfCode = ">+++++[<+>-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("translates zero", () => {
      let bfCode = "[>+<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("translates to position with existing value", () => {
      let bfCode = ">+++<+++++[>+<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("translates multiple positions forward", () => {
      let bfCode = "+++++[>>>+<<<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("Copy (split + translate combination)", () => {
    test("copies value using temp cell", () => {
      // Copy from 0 to 2 using 1 as temp: split to 1,2 then translate 1 back to 0
      let bfCode = "+++++[>+>+<<-]>[<+>-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("copies zero value", () => {
      let bfCode = "[>+>+<<-]>[<+>-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("copies to position with existing value", () => {
      let bfCode = ">>+++<<+++++[>+>+<<-]>[<+>-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("If pattern", () => {
    test("if true branch executes when cell is non-zero", () => {
      let bfCode = "+"+Patterns.if_(2, [
        ">>>>+<<<<"
      ], [
        ">>>>++<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("if false branch executes when cell is zero", () => {
      let bfCode = ""+Patterns.if_(2, [
        ">>>>+<<<<"
      ], [
        ">>>>++<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("if with larger temp offset", () => {
      let bfCode = "+"+Patterns.if_(5, [
        ">>>>>>>>+<<<<<<<<"
      ], [
        ">>>>>>>>++<<<<<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })

    test("if preserves original value", () => {
      let bfCode = "+++++"+Patterns.if_(2, [
        ">>>>+<<<<"
      ], [
        ">>>>++<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("nested operations in if branches", () => {
      let bfCode = "+++"+Patterns.if_(2, [
        ">>>>+++++[-]<<<<"
      ], [
        ">>>>++[-]<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("WordInc pattern", () => {
    test("increments word from 0 to 1", () => {
      let bfCode = Patterns.wordInc(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("increments low byte without overflow", () => {
      let bfCode = ">++++<" ++ Patterns.wordInc(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("increments with overflow from low to high byte", () => {
      // L=255, after increment should be H=1, L=0
      let bfCode = ">" ++ String.repeat("+", 255) ++ "<" ++ Patterns.wordInc(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("increments with existing high byte and overflow", () => {
      // H=5, L=255 -> H=6, L=0
      let bfCode = String.repeat("+", 5) ++ ">" ++ String.repeat("+", 255) ++ "<" ++ Patterns.wordInc(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("multiple increments", () => {
      let bfCode = Patterns.wordInc(2) ++ Patterns.wordInc(2) ++ Patterns.wordInc(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("WordDec pattern", () => {
    test("decrements word from 1 to 0", () => {
      let bfCode = ">+<" ++ Patterns.wordDec(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("decrements low byte without underflow", () => {
      let bfCode = ">+++++<" ++ Patterns.wordDec(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("decrements with underflow from high to low byte", () => {
      // H=1, L=0 -> H=0, L=255
      let bfCode = "+" ++ Patterns.wordDec(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("decrements with existing values", () => {
      // H=5, L=10 -> H=5, L=9
      let bfCode = String.repeat("+", 5) ++ ">" ++ String.repeat("+", 10) ++ "<" ++ Patterns.wordDec(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("multiple decrements", () => {
      let bfCode = ">+++++<" ++ Patterns.wordDec(2) ++ Patterns.wordDec(2) ++ Patterns.wordDec(2)
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("WordIf pattern", () => {
    test("executes else branch when word is zero (H=0, L=0)", () => {
      let bfCode = Patterns.wordIf(2, 6, [
        ">>>>>>>>>>+<<<<<<<<<<"
      ], [
        ">>>>>>>>>>++<<<<<<<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })

    test("executes then branch when H is non-zero (H=1, L=0)", () => {
      let bfCode = "+" ++ Patterns.wordIf(2, 6, [
        ">>>>>>>>>>+<<<<<<<<<<"
      ], [
        ">>>>>>>>>>++<<<<<<<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })

    test("executes then branch when L is non-zero (H=0, L=1)", () => {
      let bfCode = ">+<" ++ Patterns.wordIf(2, 6, [
        ">>>>>>>>>>+<<<<<<<<<<"
      ], [
        ">>>>>>>>>>++<<<<<<<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })

    test("executes then branch when both are non-zero (H=1, L=1)", () => {
      let bfCode = "+>+<" ++ Patterns.wordIf(2, 6, [
        ">>>>>>>>>>+<<<<<<<<<<"
      ], [
        ">>>>>>>>>>++<<<<<<<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })

    test("wordIf with larger values", () => {
      let bfCode = String.repeat("+", 10) ++ ">" ++ String.repeat("+", 20) ++ "<" ++ Patterns.wordIf(2, 6, [
        ">>>>>>>>>>+++<<<<<<<<<<"
      ], [
        ">>>>>>>>>>.<<<<<<<<<<"
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("Crawler pattern", () => {
    test("crawler with small value", () => {
      // Set word to 2 and run crawler
      let bfCode = ">++<" ++ Patterns.crawler
      let (micro, interp) = compareMem(bfCode, 30)

      expect(interp)->Expect.toEqual(micro)
    })

    test("crawler with value 1", () => {
      let bfCode = ">+<" ++ Patterns.crawler
      let (micro, interp) = compareMem(bfCode, 20)

      expect(interp)->Expect.toEqual(micro)
    })

    test("crawler with value 3", () => {
      let bfCode = ">+++<" ++ Patterns.crawler
      let (micro, interp) = compareMem(bfCode, 40)

      expect(interp)->Expect.toEqual(micro)
    })

    test("crawler with zero value", () => {
      let bfCode = Patterns.crawler
      let (micro, interp) = compareMem(bfCode, 20)

      expect(interp)->Expect.toEqual(micro)
    })

    test("crawler with high byte set", () => {
      // H=1, L=0 means value is 256
      // This would create a lot of memory, so use smaller value
      // H=0, L=5 means value is 5
      let bfCode = ">+++++<" ++ Patterns.crawler
      let (micro, interp) = compareMem(bfCode, 60)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("Combined idioms", () => {
    test("clear cell then translate", () => {
      let bfCode = "+++++[-]>+++[<+>-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("split then clear", () => {
      let bfCode = "+++++[>+>+<<-]>>[-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("if with wordInc inside", () => {
      let bfCode = "+" ++ Patterns.if_(2, [
        Patterns.wordInc(4)
      ], [
        ""
      ])
      let (micro, interp) = compareMem(bfCode, 15)

      expect(interp)->Expect.toEqual(micro)
    })

    test("wordIf with clear inside", () => {
      let bfCode = ">+<" ++ Patterns.wordIf(2, 6, [
        ">>>>>>>>>>+++++[-]<<<<<<<<<<"
      ], [
        ""
      ])
      let (micro, interp) = compareMem(bfCode, 20)

      expect(interp)->Expect.toEqual(micro)
    })

    test("multiple moves and modifies", () => {
      let bfCode = "+++>++>+<<<>>>++<<<>>><<<+++"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("nested loops", () => {
      let bfCode = "++[>++[>+<-]<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })

  describe("Edge cases", () => {
    test("empty code", () => {
      let bfCode = ""
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("only moves", () => {
      let bfCode = ">>><<<>>><<<"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("only modifies", () => {
      let bfCode = "+++++-----+++"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("overflow on single cell", () => {
      let bfCode = String.repeat("+", 260)
      let (micro, interp) = compareMem(bfCode, 5)

      expect(interp)->Expect.toEqual(micro)
    })

    test("underflow on single cell", () => {
      let bfCode = "---"
      let (micro, interp) = compareMem(bfCode, 5)

      expect(interp)->Expect.toEqual(micro)
    })

    test("loop that never executes", () => {
      let bfCode = "[>+<-]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })

    test("deeply nested loops", () => {
      let bfCode = "+[[-]+[-]]"
      let (micro, interp) = compareMem(bfCode, 10)

      expect(interp)->Expect.toEqual(micro)
    })
  })
})
