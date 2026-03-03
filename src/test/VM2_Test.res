open Test
open VM2

describe("VM2", () => {
  describe("Patterns", () => {
    test("Validate `if_` on positive case", () => {
      let bfCode = "+"+Patterns.if_(1, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->MicroInterpreter.run
        ->Result.map(mem => mem->Array.getUnsafe(5))

      expect(output->Result.isOk)->Expect.toBeTrue
      expect(output->Result.getOr(0))->Expect.toBe(1)
    })


    test("Validate `if_` on negative case", () => {
      let bfCode = ""+Patterns.if_(1, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->MicroInterpreter.run
        ->Result.map(mem => mem->Array.getUnsafe(5))

      expect(output->Result.isOk)->Expect.toBeTrue
      expect(output->Result.getOr(0))->Expect.toBe(2)
    })

    test("Validate `if_` on positive case with junk in nth position", () => {
      // Put junk (value 5) in position 1 before running if_
      let bfCode = "+>+++++<"+Patterns.if_(1, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->MicroInterpreter.run
        ->Result.map(mem => mem->Array.getUnsafe(5))

      expect(output->Result.isOk)->Expect.toBeTrue
      expect(output->Result.getOr(0))->Expect.toBe(1)
    })

    test("Validate `if_` on negative case with junk in nth position", () => {
      // Put junk (value 3) in position 1 before running if_
      let bfCode = ">+++<"+Patterns.if_(1, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->MicroInterpreter.run
        ->Result.map(mem => mem->Array.getUnsafe(5))

      expect(output->Result.isOk)->Expect.toBeTrue
      expect(output->Result.getOr(0))->Expect.toBe(2)
    })

    test("Validate `if_` on positive case with q=3", () => {
      let bfCode = "+"+Patterns.if_(3, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->MicroInterpreter.run
        ->Result.map(mem => mem->Array.getUnsafe(5))

      expect(output->Result.isOk)->Expect.toBeTrue
      expect(output->Result.getOr(0))->Expect.toBe(1)
    })

    test("Validate `if_` on negative case with q=3", () => {
      let bfCode = ""+Patterns.if_(3, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->MicroInterpreter.run
        ->Result.map(mem => mem->Array.getUnsafe(5))

      expect(output->Result.isOk)->Expect.toBeTrue
      expect(output->Result.getOr(0))->Expect.toBe(2)
    })

    describe("wordIf", () => {
      // Using position 10 for result to avoid conflict with temp positions
      let thenBranch = [">>>>>>>>>>+<<<<<<<<<<"]  // adds 1 to position 10
      let elseBranch = [">>>>>>>>>>++<<<<<<<<<<"]  // adds 2 to position 10

      test("Validate `wordIf` when H=0, L=0", () => {
        // Both H and L are 0 → only else_ runs
        let bfCode = "" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->MicroInterpreter.run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(2)
      })

      test("Validate `wordIf` when H=1, L=1", () => {
        // Both H and L are 1 → only then_ runs
        let bfCode = "+>+<" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->MicroInterpreter.run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(1)
      })

      test("Validate `wordIf` when H=1, L=0", () => {
        // H=1, L=0 → only then_ runs (OR logic)
        let bfCode = "+" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->MicroInterpreter.run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(1)
      })

      test("Validate `wordIf` when H=0, L=1", () => {
        // H=0, L=1 → only then_ runs (OR logic)
        let bfCode = ">+<" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->MicroInterpreter.run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(1)
      })
    })

    describe("wordInc", () => {
      test("simple increment: H=0, L=0 → H=0, L=1", () => {
        let bfCode = Patterns.wordInc(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // L
      })

      test("no overflow: H=0, L=254 → H=0, L=255", () => {
        let bfCode = ">" ++ String.repeat("+", 254) ++ "<" ++ Patterns.wordInc(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // L
      })

      test("overflow: H=0, L=255 → H=1, L=0", () => {
        let bfCode = ">" ++ String.repeat("+", 255) ++ "<" ++ Patterns.wordInc(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(1)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })

      test("overflow with existing H: H=5, L=255 → H=6, L=0", () => {
        let bfCode = String.repeat("+", 5) ++ ">" ++ String.repeat("+", 255) ++ "<" ++ Patterns.wordInc(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(6)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })
    })

    describe("wordDec", () => {
      test("simple decrement: H=0, L=1 → H=0, L=0", () => {
        let bfCode = ">+<" ++ Patterns.wordDec(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })

      test("no underflow: H=5, L=1 → H=5, L=0", () => {
        let bfCode = String.repeat("+", 5) ++ ">+<" ++ Patterns.wordDec(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(5)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })

      test("underflow: H=1, L=0 → H=0, L=255", () => {
        let bfCode = "+" ++ Patterns.wordDec(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // L
      })

      test("underflow with wrap: H=0, L=0 → H=255, L=255", () => {
        let bfCode = Patterns.wordDec(4)
        let output = bfCode->MicroInterpreter.run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(255)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // L
      })
    })
  })
})
