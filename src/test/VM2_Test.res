open Test
open VM2
open Operations

let run = MicroInterpreter.run

describe("VM2", () => {
  describe("Patterns", () => {
    test("Validate `if_` on positive case", () => {
      let bfCode = "+"+Patterns.if_(1, [
        ">>>>>+<<<<<"
      ], [
        ">>>>>++<<<<<"
      ])
      let output = bfCode
        ->run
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
        ->run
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
        ->run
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
        ->run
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
        ->run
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
        ->run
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
          ->run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(2)
      })

      test("Validate `wordIf` when H=1, L=1", () => {
        // Both H and L are 1 → only then_ runs
        let bfCode = "+>+<" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(1)
      })

      test("Validate `wordIf` when H=1, L=0", () => {
        // H=1, L=0 → only then_ runs (OR logic)
        let bfCode = "+" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(1)
      })

      test("Validate `wordIf` when H=0, L=1", () => {
        // H=0, L=1 → only then_ runs (OR logic)
        let bfCode = ">+<" ++ Patterns.wordIf(2, 7, thenBranch, elseBranch)
        let output = bfCode
          ->run
          ->Result.map(mem => mem->Array.getUnsafe(10))

        expect(output->Result.isOk)->Expect.toBeTrue
        expect(output->Result.getOr(0))->Expect.toBe(1)
      })
    })

    describe("wordInc", () => {
      test("simple increment: H=0, L=0 → H=0, L=1", () => {
        let bfCode = Patterns.wordInc(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // L
      })

      test("no overflow: H=0, L=254 → H=0, L=255", () => {
        let bfCode = ">" ++ String.repeat("+", 254) ++ "<" ++ Patterns.wordInc(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // L
      })

      test("overflow: H=0, L=255 → H=1, L=0", () => {
        let bfCode = ">" ++ String.repeat("+", 255) ++ "<" ++ Patterns.wordInc(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(1)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })

      test("overflow with existing H: H=5, L=255 → H=6, L=0", () => {
        let bfCode = String.repeat("+", 5) ++ ">" ++ String.repeat("+", 255) ++ "<" ++ Patterns.wordInc(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(6)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })
    })

    describe("wordDec", () => {
      test("simple decrement: H=0, L=1 → H=0, L=0", () => {
        let bfCode = ">+<" ++ Patterns.wordDec(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })

      test("no underflow: H=5, L=1 → H=5, L=0", () => {
        let bfCode = String.repeat("+", 5) ++ ">+<" ++ Patterns.wordDec(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(5)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // L
      })

      test("underflow: H=1, L=0 → H=0, L=255", () => {
        let bfCode = "+" ++ Patterns.wordDec(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // L
      })

      test("underflow with wrap: H=0, L=0 → H=255, L=255", () => {
        let bfCode = Patterns.wordDec(4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(255)  // H
        expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // L
      })
    })

    describe("moveTo", () => {
      test("move value to positive offset", () => {
        // Start with value 42 at position 0, move to position 5
        let bfCode = String.repeat("+", 42) ++ Patterns.moveTo(5)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // source is cleared
        expect(mem->Array.getUnsafe(5))->Expect.toBe(42)  // destination has the value
      })

      test("move value to negative offset", () => {
        // Start at position 5 with value 100, move to position 2
        let bfCode = ">>>>>" ++ String.repeat("+", 100) ++ Patterns.moveTo(-3)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(5))->Expect.toBe(0)    // source is cleared
        expect(mem->Array.getUnsafe(2))->Expect.toBe(100)  // destination has the value
      })

      test("move zero value", () => {
        // Move 0 to position 3 (should do nothing, both stay 0)
        let bfCode = Patterns.moveTo(3)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)
        expect(mem->Array.getUnsafe(3))->Expect.toBe(0)
      })

      test("move adds to existing value at destination", () => {
        // Destination has 10, source has 5, result should be 15
        let bfCode = String.repeat("+", 5) ++ ">>>" ++ String.repeat("+", 10) ++ "<<<" ++ Patterns.moveTo(3)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // source is cleared
        expect(mem->Array.getUnsafe(3))->Expect.toBe(15)  // destination has sum
      })
    })

    describe("copy", () => {
      test("copy value to positive offset", () => {
        // Copy value 42 from position 0 to position 5, using position 2 as temp
        let bfCode = String.repeat("+", 42) ++ Patterns.copy(2, 5)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(42)  // source preserved
        expect(mem->Array.getUnsafe(2))->Expect.toBe(0)   // temp is cleared
        expect(mem->Array.getUnsafe(5))->Expect.toBe(42)  // destination has the copy
      })

      test("copy value to negative offset", () => {
        // Start at position 5 with value 100, copy to position 2, using position 6 as temp
        let bfCode = ">>>>>" ++ String.repeat("+", 100) ++ Patterns.copy(1, -3)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(5))->Expect.toBe(100)  // source preserved
        expect(mem->Array.getUnsafe(6))->Expect.toBe(0)    // temp is cleared
        expect(mem->Array.getUnsafe(2))->Expect.toBe(100)  // destination has the copy
      })

      test("copy zero value", () => {
        // Copy 0 to position 3 (source and dest both stay 0)
        let bfCode = Patterns.copy(1, 3)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(0)
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // temp
        expect(mem->Array.getUnsafe(3))->Expect.toBe(0)
      })

      test("copy adds to existing value at destination", () => {
        // Destination has 10, source has 5, result should be 15, source preserved
        let bfCode = String.repeat("+", 5) ++ ">>>" ++ String.repeat("+", 10) ++ "<<<" ++ Patterns.copy(1, 3)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(5)   // source preserved
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)   // temp is cleared
        expect(mem->Array.getUnsafe(3))->Expect.toBe(15)  // destination has sum
      })

      test("copy large value (255)", () => {
        let bfCode = String.repeat("+", 255) ++ Patterns.copy(1, 4)
        let output = bfCode->run

        expect(output->Result.isOk)->Expect.toBeTrue
        let mem = output->Result.getOr([])
        expect(mem->Array.getUnsafe(0))->Expect.toBe(255)  // source preserved
        expect(mem->Array.getUnsafe(1))->Expect.toBe(0)    // temp is cleared
        expect(mem->Array.getUnsafe(4))->Expect.toBe(255)  // destination has the copy
      })
    })
  })

  // Register offsets: A=0, B=4, C=8, D=12, E=16, IP=20, FP=24, SP=28, T0=32...
  // Each register is 4 bytes, word is stored in first 2 bytes (H, L)
  // Note: add/sub preserve the source register (non-destructive operations)
  describe("add", () => {
    test("add B to A: A=0, B=5 → A=5, B=5", () => {
      // Set B.L = 5 (position 5)
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ add(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(5)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("add B to A: A=10, B=5 → A=15, B=5", () => {
      // Set A.L = 10 (position 1), B.L = 5 (position 5)
      let bfCode = ">" ++ String.repeat("+", 10) ++ ">>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ add(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(15)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)   // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)   // B.L (preserved)
    })

    test("add B to A with overflow: A=250, B=10 → A=260 (H=1, L=4), B=10", () => {
      // Set A.L = 250 (position 1), B.L = 10 (position 5)
      let bfCode = ">" ++ String.repeat("+", 250) ++ ">>>>" ++ String.repeat("+", 10) ++ "<<<<<" ++ add(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(1)   // A.H (overflow)
      expect(mem->Array.getUnsafe(1))->Expect.toBe(4)   // A.L (260 - 256 = 4)
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)   // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(10)  // B.L (preserved)
    })

    test("add B to A: A=0, B=0 → A=0, B=0", () => {
      let bfCode = add(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(0)  // B.L
    })

    test("add C to A: A=0, C=100 → A=100, C=100", () => {
      // Set C.L = 100 (position 9)
      let bfCode = ">>>>>>>>>" ++ String.repeat("+", 100) ++ "<<<<<<<<<" ++ add(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)    // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(100)  // A.L
      expect(mem->Array.getUnsafe(8))->Expect.toBe(0)    // C.H
      expect(mem->Array.getUnsafe(9))->Expect.toBe(100)  // C.L (preserved)
    })

    test("add with high byte: A=0, B=(H=1,L=0) → A=(H=1,L=0), B=(H=1,L=0)", () => {
      // Set B.H = 1 (position 4)
      let bfCode = ">>>>" ++ "+" ++ "<<<<" ++ add(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(1)  // B.H (preserved)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(0)  // B.L
    })

    test("add A to A (self-add): A=5 → A=10", () => {
      // Set A.L = 5 (position 1)
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ add(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(10)  // A.L (5 + 5 = 10)
    })

    test("add A to A with overflow: A=200 → A=400 (H=1, L=144)", () => {
      // Set A.L = 200 (position 1)
      let bfCode = ">" ++ String.repeat("+", 200) ++ "<" ++ add(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(1)    // A.H (overflow)
      expect(mem->Array.getUnsafe(1))->Expect.toBe(144)  // A.L (400 - 256 = 144)
    })
  })

  describe("sub", () => {
    test("sub B from A: A=10, B=5 → A=5, B=5", () => {
      // Set A.L = 10 (position 1), B.L = 5 (position 5)
      let bfCode = ">" ++ String.repeat("+", 10) ++ ">>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ sub(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(5)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("sub B from A: A=5, B=5 → A=0, B=5", () => {
      // Set A.L = 5 (position 1), B.L = 5 (position 5)
      let bfCode = ">" ++ String.repeat("+", 5) ++ ">>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ sub(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("sub B from A with underflow: A=5, B=10 → A=(H=255,L=251), B=10", () => {
      // Set A.L = 5 (position 1), B.L = 10 (position 5)
      let bfCode = ">" ++ String.repeat("+", 5) ++ ">>>>" ++ String.repeat("+", 10) ++ "<<<<<" ++ sub(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(255)  // A.H (underflow)
      expect(mem->Array.getUnsafe(1))->Expect.toBe(251)  // A.L (5 - 10 wraps)
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)    // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(10)   // B.L (preserved)
    })

    test("sub B from A: A=0, B=0 → A=0, B=0", () => {
      let bfCode = sub(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(0)  // B.L
    })

    test("sub C from A: A=100, C=30 → A=70, C=30", () => {
      // Set A.L = 100 (position 1), C.L = 30 (position 9)
      let bfCode = ">" ++ String.repeat("+", 100) ++ ">>>>>>>>" ++ String.repeat("+", 30) ++ "<<<<<<<<<" ++ sub(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(70)  // A.L
      expect(mem->Array.getUnsafe(8))->Expect.toBe(0)   // C.H
      expect(mem->Array.getUnsafe(9))->Expect.toBe(30)  // C.L (preserved)
    })

    test("sub with high byte: A=(H=1,L=0), B=(H=0,L=1) → A=(H=0,L=255), B=(H=0,L=1)", () => {
      // Set A.H = 1 (position 0), B.L = 1 (position 5)
      let bfCode = "+" ++ ">>>>>" ++ "+" ++ "<<<<<" ++ sub(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)    // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(255)  // A.L (256 - 1 = 255)
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)    // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(1)    // B.L (preserved)
    })

    test("sub A from A (self-sub): A=10 → A=0", () => {
      // Set A.L = 10 (position 1)
      let bfCode = ">" ++ String.repeat("+", 10) ++ "<" ++ sub(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (10 - 10 = 0)
    })

    test("sub A from A with high byte: A=(H=1,L=5) → A=0", () => {
      // Set A.H = 1, A.L = 5
      let bfCode = "+" ++ ">" ++ String.repeat("+", 5) ++ "<" ++ sub(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L
    })
  })

  describe("mul", () => {
    test("mul B to A: A=3, B=4 → A=12, B=4", () => {
      // Set A.L = 3 (position 1), B.L = 4 (position 5)
      let bfCode = ">" ++ String.repeat("+", 3) ++ ">>>>" ++ String.repeat("+", 4) ++ "<<<<<" ++ mul(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(12)  // A.L (3 * 4 = 12)
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)   // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(4)   // B.L (preserved)
    })

    test("mul by zero: A=5, B=0 → A=0, B=0", () => {
      // Set A.L = 5
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ mul(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (5 * 0 = 0)
    })

    test("mul zero by value: A=0, B=5 → A=0, B=5", () => {
      // Set B.L = 5
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ mul(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 * 5 = 0)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("mul with overflow: A=20, B=15 → A=300 (H=1, L=44)", () => {
      // Set A.L = 20, B.L = 15
      let bfCode = ">" ++ String.repeat("+", 20) ++ ">>>>" ++ String.repeat("+", 15) ++ "<<<<<" ++ mul(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(1)   // A.H (300 = 256 + 44)
      expect(mem->Array.getUnsafe(1))->Expect.toBe(44)  // A.L
      expect(mem->Array.getUnsafe(5))->Expect.toBe(15)  // B.L (preserved)
    })

    test("mul A by A (self-mul/square): A=5 → A=25", () => {
      // Set A.L = 5
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ mul(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(25)  // A.L (5 * 5 = 25)
    })

    test("mul by one: A=42, B=1 → A=42, B=1", () => {
      // Set A.L = 42, B.L = 1
      let bfCode = ">" ++ String.repeat("+", 42) ++ ">>>>+<<<<<" ++ mul(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(42)  // A.L (42 * 1 = 42)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(1)   // B.L (preserved)
    })
  })

  describe("div", () => {
    test("div B from A: A=12, B=4 → A=3, B=4", () => {
      // Set A.L = 12 (position 1), B.L = 4 (position 5)
      let bfCode = ">" ++ String.repeat("+", 12) ++ ">>>>" ++ String.repeat("+", 4) ++ "<<<<<" ++ div(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(3)  // A.L (12 / 4 = 3)
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(4)  // B.L (preserved)
    })

    test("div with remainder: A=10, B=3 → A=3, B=3", () => {
      // 10 / 3 = 3 remainder 1
      let bfCode = ">" ++ String.repeat("+", 10) ++ ">>>>" ++ String.repeat("+", 3) ++ "<<<<<" ++ div(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(3)  // A.L (10 / 3 = 3)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(3)  // B.L (preserved)
    })

    test("div by zero: A=5, B=0 → A=0, B=0", () => {
      // Set A.L = 5
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ div(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (div by zero = 0)
    })

    test("div zero by value: A=0, B=5 → A=0, B=5", () => {
      // Set B.L = 5
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ div(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 / 5 = 0)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("div A by A (self-div): A=5 → A=1", () => {
      // Set A.L = 5
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ div(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (5 / 5 = 1)
    })

    test("div by one: A=42, B=1 → A=42, B=1", () => {
      // Set A.L = 42, B.L = 1
      let bfCode = ">" ++ String.repeat("+", 42) ++ ">>>>+<<<<<" ++ div(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)   // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(42)  // A.L (42 / 1 = 42)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(1)   // B.L (preserved)
    })

    test("div smaller by larger: A=3, B=5 → A=0, B=5", () => {
      // 3 / 5 = 0
      let bfCode = ">" ++ String.repeat("+", 3) ++ ">>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ div(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (3 / 5 = 0)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })
  })

  describe("mod", () => {
    test("mod with no remainder: A=12, B=4 → A=0, B=4", () => {
      // 12 % 4 = 0
      let bfCode = ">" ++ String.repeat("+", 12) ++ ">>>>" ++ String.repeat("+", 4) ++ "<<<<<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (12 % 4 = 0)
      expect(mem->Array.getUnsafe(4))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(5))->Expect.toBe(4)  // B.L (preserved)
    })

    test("mod with remainder: A=10, B=3 → A=1, B=3", () => {
      // 10 % 3 = 1
      let bfCode = ">" ++ String.repeat("+", 10) ++ ">>>>" ++ String.repeat("+", 3) ++ "<<<<<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (10 % 3 = 1)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(3)  // B.L (preserved)
    })

    test("mod by zero: A=5, B=0 → A=5, B=0", () => {
      // 5 % 0 = 5 (no subtraction happens)
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(5)  // A.L (5 % 0 = 5)
    })

    test("mod zero by value: A=0, B=5 → A=0, B=5", () => {
      // 0 % 5 = 0
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 % 5 = 0)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("mod A by A (self-mod): A=5 → A=0", () => {
      // 5 % 5 = 0
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ mod_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (5 % 5 = 0)
    })

    test("mod by one: A=42, B=1 → A=0, B=1", () => {
      // 42 % 1 = 0
      let bfCode = ">" ++ String.repeat("+", 42) ++ ">>>>+<<<<<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (42 % 1 = 0)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(1)  // B.L (preserved)
    })

    test("mod smaller by larger: A=3, B=5 → A=3, B=5", () => {
      // 3 % 5 = 3
      let bfCode = ">" ++ String.repeat("+", 3) ++ ">>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(3)  // A.L (3 % 5 = 3)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })

    test("mod with larger remainder: A=17, B=5 → A=2, B=5", () => {
      // 17 % 5 = 2
      let bfCode = ">" ++ String.repeat("+", 17) ++ ">>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ mod_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(2)  // A.L (17 % 5 = 2)
      expect(mem->Array.getUnsafe(5))->Expect.toBe(5)  // B.L (preserved)
    })
  })

  describe("and", () => {
    test("and both non-zero: A=5, B=3 → A=1", () => {
      let bfCode = ">" ++ String.repeat("+", 5) ++ ">>>>" ++ String.repeat("+", 3) ++ "<<<<<" ++ and_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (5 && 3 = 1)
    })

    test("and A zero: A=0, B=5 → A=0", () => {
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ and_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 && 5 = 0)
    })

    test("and B zero: A=5, B=0 → A=0", () => {
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ and_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (5 && 0 = 0)
    })

    test("and both zero: A=0, B=0 → A=0", () => {
      let bfCode = and_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 && 0 = 0)
    })

    test("and A with itself (non-zero): A=7 → A=1", () => {
      let bfCode = ">" ++ String.repeat("+", 7) ++ "<" ++ and_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (7 && 7 = 1)
    })

    test("and A with itself (zero): A=0 → A=0", () => {
      let bfCode = and_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 && 0 = 0)
    })

    test("and with high byte set: A=(1,0), B=1 → A=1", () => {
      // A.H = 1 (256), B.L = 1
      let bfCode = "+" ++ ">>>>>" ++ "+" ++ "<<<<<" ++ and_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (256 && 1 = 1)
    })
  })

  describe("or_", () => {
    test("or both non-zero: A=5, B=3 → A=1", () => {
      let bfCode = ">" ++ String.repeat("+", 5) ++ ">>>>" ++ String.repeat("+", 3) ++ "<<<<<" ++ or_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (5 || 3 = 1)
    })

    test("or A zero: A=0, B=5 → A=1", () => {
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ or_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (0 || 5 = 1)
    })

    test("or B zero: A=5, B=0 → A=1", () => {
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ or_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (5 || 0 = 1)
    })

    test("or both zero: A=0, B=0 → A=0", () => {
      let bfCode = or_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 || 0 = 0)
    })

    test("or A with itself (non-zero): A=7 → A=1", () => {
      let bfCode = ">" ++ String.repeat("+", 7) ++ "<" ++ or_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (7 || 7 = 1)
    })

    test("or A with itself (zero): A=0 → A=0", () => {
      let bfCode = or_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 || 0 = 0)
    })

    test("or with high byte set: A=(1,0), B=0 → A=1", () => {
      // A.H = 1 (256), B = 0
      let bfCode = "+" ++ or_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (256 || 0 = 1)
    })
  })

  describe("xor_", () => {
    test("xor both non-zero: A=5, B=3 → A=0", () => {
      let bfCode = ">" ++ String.repeat("+", 5) ++ ">>>>" ++ String.repeat("+", 3) ++ "<<<<<" ++ xor_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (5 ^ 3 = 0, both truthy)
    })

    test("xor A zero: A=0, B=5 → A=1", () => {
      let bfCode = ">>>>>" ++ String.repeat("+", 5) ++ "<<<<<" ++ xor_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (0 ^ 5 = 1)
    })

    test("xor B zero: A=5, B=0 → A=1", () => {
      let bfCode = ">" ++ String.repeat("+", 5) ++ "<" ++ xor_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (5 ^ 0 = 1)
    })

    test("xor both zero: A=0, B=0 → A=0", () => {
      let bfCode = xor_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 ^ 0 = 0)
    })

    test("xor A with itself (non-zero): A=7 → A=0", () => {
      let bfCode = ">" ++ String.repeat("+", 7) ++ "<" ++ xor_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (7 ^ 7 = 0, both truthy)
    })

    test("xor A with itself (zero): A=0 → A=0", () => {
      let bfCode = xor_(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(0)  // A.L (0 ^ 0 = 0)
    })

    test("xor with high byte set: A=(1,0), B=0 → A=1", () => {
      // A.H = 1 (256), B = 0
      let bfCode = "+" ++ xor_(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(0))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(1)  // A.L (256 ^ 0 = 1)
    })
  })

  // Register offsets: A=0, B=4, C=8, D=12, E=16, IP=20, FP=24, SP=28, T0=32...
  // Memory starts after registers (at position 64 = 16 regs * 4 bytes)
  // Stack operations use SP to determine memory address
  describe("push", () => {
    test("push B onto stack at SP=0: B=42 → mem[0]=42, SP=1", () => {
      // Set B.L = 42, SP = 0 (default)
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 42) ++ move(-(B->getRegOffset + 1)) ++
        push(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be incremented to 1
      expect(mem->Array.getUnsafe(SP->getRegOffset))->Expect.toBe(0)  // SP.H
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(1)  // SP.L
      // B should be preserved
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(42)  // B.L
    })

    test("push B onto stack at SP=1: B=99 → mem[1]=99, SP=2", () => {
      // Set B.L = 99, SP.L = 1
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 99) ++ move(-(B->getRegOffset + 1)) ++
        move(SP->getRegOffset + 1) ++ "+" ++ move(-(SP->getRegOffset + 1)) ++
        push(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be incremented to 2
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(2)  // SP.L
      // B should be preserved
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(99)  // B.L
    })

    test("push A onto stack: A=(1,5) → SP incremented", () => {
      // Set A.H = 1, A.L = 5
      let bfCode =
        "+" ++ move(1) ++ String.repeat("+", 5) ++ move(-1) ++
        push(A)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be incremented to 1
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(1)  // SP.L
      // A should be preserved
      expect(mem->Array.getUnsafe(0))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(1))->Expect.toBe(5)  // A.L
    })

    test("push twice: B=10, push B, B=20, push B → SP=2", () => {
      // Push B=10, then change B to 20 and push again
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++  // B now = 20
        push(B)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be 2 after two pushes
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(2)  // SP.L
      // B should be 20
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(20)  // B.L
    })

    test("push C onto stack at SP=0: C=255 → SP=1", () => {
      // Set C.L = 255 (max byte value)
      let bfCode =
        move(C->getRegOffset + 1) ++ String.repeat("+", 255) ++ move(-(C->getRegOffset + 1)) ++
        push(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be incremented to 1
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(1)  // SP.L
      // C should be preserved
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(255)  // C.L
    })
  })

  describe("pop", () => {
    test("push then pop: B=42, push B, pop C → C=42", () => {
      // Push B=42 onto stack, then pop into C
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 42) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should have the popped value
      expect(mem->Array.getUnsafe(C->getRegOffset))->Expect.toBe(0)  // C.H
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(42)  // C.L
      // B should still have its value
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(42)  // B.L
    })

    test("push twice, pop once: push 10, push 20, pop → gets 20", () => {
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++  // B = 20
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should have the last pushed value (20)
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(20)  // C.L
    })

    test("push twice, pop twice: push 10, push 20, pop C, pop D → C=20, D=10", () => {
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++  // B = 20
        push(B) ++
        pop(C) ++
        pop(D)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should have 20 (last in, first out)
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(20)  // C.L
      // D should have 10 (first in, last out)
      expect(mem->Array.getUnsafe(D->getRegOffset + 1))->Expect.toBe(10)  // D.L
    })

    test("pop clears destination register: C=99, push B=5, pop C → C=5", () => {
      // Set C to 99, then pop into it (should be overwritten)
      let bfCode =
        move(C->getRegOffset + 1) ++ String.repeat("+", 99) ++ move(-(C->getRegOffset + 1)) ++
        move(B->getRegOffset + 1) ++ String.repeat("+", 5) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should be overwritten with popped value
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(5)  // C.L
    })

    test("push and pop with high byte: B=(1,5), push B, pop C → C=(1,5)", () => {
      // Set B.H = 1, B.L = 5 (value 261)
      let bfCode =
        move(B->getRegOffset) ++ "+" ++ move(1) ++ String.repeat("+", 5) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should have the full word value
      expect(mem->Array.getUnsafe(C->getRegOffset))->Expect.toBe(1)  // C.H
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(5)  // C.L
    })

    test("push zero value: B=0, push B, pop C → C=0", () => {
      // B is already 0, push and pop
      let bfCode = push(B) ++ pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should be 0
      expect(mem->Array.getUnsafe(C->getRegOffset))->Expect.toBe(0)  // C.H
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(0)  // C.L
    })

    test("push max value: B=255, push B, pop C → C=255", () => {
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 255) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // C should have 255
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(255)  // C.L
    })

    test("pop decrements SP: push B, pop C → SP back to 0", () => {
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 42) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be back to 0 after push then pop
      expect(mem->Array.getUnsafe(SP->getRegOffset))->Expect.toBe(0)  // SP.H
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(0)  // SP.L
    })

    test("pop decrements SP: push twice, pop once → SP=1", () => {
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        push(B) ++
        pop(C)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be 1 after two pushes and one pop
      expect(mem->Array.getUnsafe(SP->getRegOffset))->Expect.toBe(0)  // SP.H
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(1)  // SP.L
    })

    test("pop decrements SP: push twice, pop twice → SP=0", () => {
      let bfCode =
        move(B->getRegOffset + 1) ++ String.repeat("+", 10) ++ move(-(B->getRegOffset + 1)) ++
        push(B) ++
        push(B) ++
        pop(C) ++
        pop(D)
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // SP should be 0 after two pushes and two pops
      expect(mem->Array.getUnsafe(SP->getRegOffset))->Expect.toBe(0)  // SP.H
      expect(mem->Array.getUnsafe(SP->getRegOffset + 1))->Expect.toBe(0)  // SP.L
    })
  })

  // mov(reg) copies reg value into A (A = reg)
  describe("mov", () => {
    test("mov B to A: B=42 → A=42, B=42", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(B->getRegOffset + 1)),
        mov(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(42)  // B.L (preserved)
    })

    test("mov C to A: C=100 → A=100, C=100", () => {
      let bfCode = [
        move(C->getRegOffset + 1),
        String.repeat("+", 100),
        move(-(C->getRegOffset + 1)),
        mov(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(100)  // A.L
      expect(mem->Array.getUnsafe(C->getRegOffset))->Expect.toBe(0)  // C.H
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(100)  // C.L (preserved)
    })

    test("mov A to A (no-op): A=50 → A=50", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 50),
        move(-(A->getRegOffset + 1)),
        mov(A),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(50)  // A.L
    })

    test("mov clears A before copy: A=99, B=5 → A=5", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        mov(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("mov with high byte: B=(1,5) → A=(1,5)", () => {
      let bfCode = [
        move(B->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        mov(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(1)  // B.H (preserved)
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(5)  // B.L (preserved)
    })

    test("mov zero value: B=0 → A=0", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 25),
        move(-(A->getRegOffset + 1)),
        mov(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("mov max value: B=255 → A=255", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 255),
        move(-(B->getRegOffset + 1)),
        mov(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(255)  // B.L (preserved)
    })

    test("mov D to A: D=200 → A=200", () => {
      let bfCode = [
        move(D->getRegOffset + 1),
        String.repeat("+", 200),
        move(-(D->getRegOffset + 1)),
        mov(D),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(200)  // A.L
      expect(mem->Array.getUnsafe(D->getRegOffset + 1))->Expect.toBe(200)  // D.L (preserved)
    })
  })

  // sto(reg) copies A value into reg (reg = A)
  describe("sto", () => {
    test("sto A to B: A=42 → B=42, A=42", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(A->getRegOffset + 1)),
        sto(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(42)  // B.L
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H (preserved)
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L (preserved)
    })

    test("sto A to C: A=100 → C=100, A=100", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 100),
        move(-(A->getRegOffset + 1)),
        sto(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(C->getRegOffset))->Expect.toBe(0)  // C.H
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(100)  // C.L
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H (preserved)
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(100)  // A.L (preserved)
    })

    test("sto A to A (no-op): A=50 → A=50", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 50),
        move(-(A->getRegOffset + 1)),
        sto(A),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(50)  // A.L
    })

    test("sto clears reg before copy: A=5, B=99 → B=5", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(B->getRegOffset + 1)),
        sto(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(5)  // B.L
    })

    test("sto with high byte: A=(1,5) → B=(1,5)", () => {
      let bfCode = [
        move(A->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        sto(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(1)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(5)  // B.L
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H (preserved)
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L (preserved)
    })

    test("sto zero value: A=0 → B=0", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 25),
        move(-(B->getRegOffset + 1)),
        sto(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(0)  // B.L
    })

    test("sto max value: A=255 → B=255", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 255),
        move(-(A->getRegOffset + 1)),
        sto(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(255)  // B.L
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L (preserved)
    })

    test("sto A to D: A=200 → D=200", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 200),
        move(-(A->getRegOffset + 1)),
        sto(D),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(D->getRegOffset))->Expect.toBe(0)  // D.H
      expect(mem->Array.getUnsafe(D->getRegOffset + 1))->Expect.toBe(200)  // D.L
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(200)  // A.L (preserved)
    })
  })

  // ld(reg) loads value from memory at address reg into A (A = mem[reg])
  describe("ld", () => {
    test("ld from mem[0]: push 42, B=0, ld B → A=42", () => {
      let bfCode = [
        // Push 42 onto stack (mem[0])
        move(C->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Set B = 0 (address to load from)
        // B is already 0
        // Load from mem[B] into A
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
    })

    test("ld from mem[1]: push twice, B=1, ld B → A=second value", () => {
      let bfCode = [
        // Push 10 onto stack (mem[0])
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Push 99 onto stack (mem[1])
        move(C->getRegOffset + 1),
        String.repeat("+", 89),  // C now = 99
        move(-(C->getRegOffset + 1)),
        push(C),
        // Set B = 1
        move(B->getRegOffset + 1),
        "+",
        move(-(B->getRegOffset + 1)),
        // Load from mem[1] into A
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(99)  // A.L
    })

    test("ld clears A before loading: A=77, push 5, B=0, ld B → A=5", () => {
      let bfCode = [
        // Set A = 77
        move(A->getRegOffset + 1),
        String.repeat("+", 77),
        move(-(A->getRegOffset + 1)),
        // Push 5 onto stack (mem[0])
        move(C->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Load from mem[0] into A (should overwrite 77)
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("ld with high byte in memory: push (1,5), B=0, ld B → A=(1,5)", () => {
      let bfCode = [
        // Set C = (1, 5)
        move(C->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Load from mem[0] into A
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("ld zero from memory: push 0, B=0, ld B → A=0", () => {
      let bfCode = [
        // Push 0 onto stack (C is already 0)
        push(C),
        // Load from mem[0] into A
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("ld max value: push 255, B=0, ld B → A=255", () => {
      let bfCode = [
        // Push 255 onto stack
        move(C->getRegOffset + 1),
        String.repeat("+", 255),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Load from mem[0] into A
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L
    })

    test("ld using C as address: push three values, C=2, ld C → A=third value", () => {
      let bfCode = [
        // Push 10 (mem[0])
        move(D->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(D->getRegOffset + 1)),
        push(D),
        // Push 20 (mem[1])
        move(D->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(D->getRegOffset + 1)),
        push(D),
        // Push 30 (mem[2])
        move(D->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(D->getRegOffset + 1)),
        push(D),
        // Set C = 2
        move(C->getRegOffset + 1),
        String.repeat("+", 2),
        move(-(C->getRegOffset + 1)),
        // Load from mem[2] into A
        ld(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(30)  // A.L
    })

    test("ld preserves address register: push 42, B=0, ld B → B still 0", () => {
      let bfCode = [
        move(C->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(C->getRegOffset + 1)),
        push(C),
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(0)  // B.L (preserved)
    })
  })

  // st(reg) stores A value into memory at address reg (mem[reg] = A)
  describe("st", () => {
    test("st to mem[0]: A=42, B=0, st B, ld B → A=42", () => {
      let bfCode = [
        // Set A = 42
        move(A->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(A->getRegOffset + 1)),
        // Store A to mem[B] (B=0)
        st(B),
        // Clear A
        "[-]>[-]<",
        // Load back from mem[0]
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
    })

    test("st to mem[1]: A=99, B=1, st B, ld B → A=99", () => {
      let bfCode = [
        // Set A = 99
        move(A->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(A->getRegOffset + 1)),
        // Set B = 1
        move(B->getRegOffset + 1),
        "+",
        move(-(B->getRegOffset + 1)),
        // Store A to mem[1]
        st(B),
        // Clear A
        "[-]>[-]<",
        // Load back from mem[1]
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(99)  // A.L
    })

    test("st overwrites memory: push 10, A=50, B=0, st B, ld B → A=50", () => {
      let bfCode = [
        // Push 10 to mem[0]
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Set A = 50
        move(A->getRegOffset + 1),
        String.repeat("+", 50),
        move(-(A->getRegOffset + 1)),
        // Set B = 0
        move(B->getRegOffset),
        "[-]>[-]<",
        move(-(B->getRegOffset)),
        // Store A to mem[0] (overwrite)
        st(B),
        // Clear A
        "[-]>[-]<",
        // Load back
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(50)  // A.L
    })

    test("st with high byte: A=(1,5), B=0, st B, ld B → A=(1,5)", () => {
      let bfCode = [
        // Set A = (1, 5)
        move(A->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        // Store A to mem[0]
        st(B),
        // Clear A
        "[-]>[-]<",
        // Load back
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("st zero value: A=0, B=0, st B, ld B → A=0", () => {
      let bfCode = [
        // A is already 0, store to mem[0]
        st(B),
        // Load back
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("st max value: A=255, B=0, st B, ld B → A=255", () => {
      let bfCode = [
        // Set A = 255
        move(A->getRegOffset + 1),
        String.repeat("+", 255),
        move(-(A->getRegOffset + 1)),
        // Store to mem[0]
        st(B),
        // Clear A
        "[-]>[-]<",
        // Load back
        ld(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L
    })

    test("st using C as address: A=77, C=2, st C, ld C → A=77", () => {
      let bfCode = [
        // Set A = 77
        move(A->getRegOffset + 1),
        String.repeat("+", 77),
        move(-(A->getRegOffset + 1)),
        // Set C = 2
        move(C->getRegOffset + 1),
        String.repeat("+", 2),
        move(-(C->getRegOffset + 1)),
        // Store A to mem[2]
        st(C),
        // Clear A
        "[-]>[-]<",
        // Load back from mem[2]
        ld(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(77)  // A.L
    })

    test("st preserves A: A=42, B=0, st B → A still 42", () => {
      let bfCode = [
        // Set A = 42
        move(A->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(A->getRegOffset + 1)),
        // Store to mem[0]
        st(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L (preserved)
    })
  })

  // ldi(immediate) loads an immediate value into A (A = immediate)
  describe("ldi", () => {
    test("ldi small value: ldi(42) → A=42", () => {
      let bfCode = [ldi(42)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
    })

    test("ldi zero: ldi(0) → A=0", () => {
      let bfCode = [
        // First set A to something
        move(A->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(A->getRegOffset + 1)),
        // Then load 0
        ldi(0),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("ldi max byte: ldi(255) → A=255", () => {
      let bfCode = [ldi(255)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L
    })

    test("ldi with overflow into high byte: ldi(256) → A=(1,0)", () => {
      let bfCode = [ldi(256)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("ldi larger value: ldi(300) → A=(1,44)", () => {
      // 300 = 256 + 44
      let bfCode = [ldi(300)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(44)  // A.L
    })

    test("ldi 16-bit value: ldi(1000) → A=(3,232)", () => {
      // 1000 = 3*256 + 232
      let bfCode = [ldi(1000)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(3)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(232)  // A.L
    })

    test("ldi max 16-bit: ldi(65535) → A=(255,255)", () => {
      let bfCode = [ldi(65535)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(255)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L
    })

    test("ldi clears previous value: A=99, ldi(5) → A=5", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(A->getRegOffset + 1)),
        ldi(5),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("ldi negative underflows: ldi(-1) → A=(255,255)", () => {
      // -1 mod 65536 = 65535 = (255, 255)
      let bfCode = [ldi(-1)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(255)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(255)  // A.L
    })

    test("ldi negative larger: ldi(-10) → A=(255,246)", () => {
      // -10 mod 65536 = 65526 = 255*256 + 246
      let bfCode = [ldi(-10)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(255)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(246)  // A.L
    })
  })

  // ldo(reg, offset) loads from mem[reg + offset] into A, restores reg
  describe("ldo", () => {
    test("ldo with zero offset: B=0, offset=0, mem[0]=42 → A=42", () => {
      let bfCode = [
        // Push 42 to mem[0]
        move(C->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Load from mem[B + 0] = mem[0]
        ldo(B, 0),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
    })

    test("ldo with positive offset: B=0, offset=2, mem[2]=77 → A=77", () => {
      let bfCode = [
        // Push values to mem[0], mem[1], mem[2]
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[0] = 10
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[1] = 20
        move(C->getRegOffset + 1),
        String.repeat("+", 57),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[2] = 77
        // Load from mem[B + 2] = mem[2]
        ldo(B, 2),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(77)  // A.L
    })

    test("ldo with base register: B=1, offset=1, mem[2]=99 → A=99", () => {
      let bfCode = [
        // Push values to mem[0], mem[1], mem[2]
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[0] = 10
        push(C),  // mem[1] = 10
        move(C->getRegOffset + 1),
        String.repeat("+", 89),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[2] = 99
        // Set B = 1
        move(B->getRegOffset + 1),
        "+",
        move(-(B->getRegOffset + 1)),
        // Load from mem[B + 1] = mem[2]
        ldo(B, 1),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(99)  // A.L
    })

    test("ldo restores register: B=5, offset=2 → B still 5", () => {
      let bfCode = [
        // Push value to mem[7]
        move(C->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(C->getRegOffset + 1)),
        // Set SP = 7 to push at mem[7]
        move(SP->getRegOffset + 1),
        String.repeat("+", 7),
        move(-(SP->getRegOffset + 1)),
        push(C),
        // Set B = 5
        move(B->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        // Load from mem[B + 2] = mem[7]
        ldo(B, 2),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
      // B should be restored to 5
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(5)  // B.L
    })

    test("ldo with high byte value: mem[0]=(1,5), ldo(B,0) → A=(1,5)", () => {
      let bfCode = [
        // Set C = (1, 5)
        move(C->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Load from mem[0]
        ldo(B, 0),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("ldo using C as base: C=0, offset=1, mem[1]=50 → A=50", () => {
      let bfCode = [
        // Push values
        move(D->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(D->getRegOffset + 1)),
        push(D),  // mem[0] = 10
        move(D->getRegOffset + 1),
        String.repeat("+", 40),
        move(-(D->getRegOffset + 1)),
        push(D),  // mem[1] = 50
        // Load from mem[C + 1] = mem[1]
        ldo(C, 1),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(50)  // A.L
    })

    test("ldo clears A before load: A=99, ldo(B,0) → A=mem[0]", () => {
      let bfCode = [
        // Push 25 to mem[0]
        move(C->getRegOffset + 1),
        String.repeat("+", 25),
        move(-(C->getRegOffset + 1)),
        push(C),
        // Set A = 99
        move(A->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(A->getRegOffset + 1)),
        // Load should overwrite A
        ldo(B, 0),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(25)  // A.L
    })

    test("ldo(A, 0): A=0, mem[0]=42 → A=42", () => {
      let bfCode = [
        // Push 42 to mem[0]
        move(C->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(C->getRegOffset + 1)),
        push(C),
        // A = 0, load from mem[A + 0] = mem[0]
        ldo(A, 0),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L
    })

    test("ldo(A, 1): A=0, mem[1]=77 → A=77", () => {
      let bfCode = [
        // Push values to mem[0] and mem[1]
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[0] = 10
        move(C->getRegOffset + 1),
        String.repeat("+", 67),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[1] = 77
        // A = 0, load from mem[A + 1] = mem[1]
        ldo(A, 1),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(77)  // A.L
    })

    test("ldo(A, 2): A=1, mem[3]=99 → A=99", () => {
      let bfCode = [
        // Push values to mem[0], mem[1], mem[2], mem[3]
        move(C->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[0] = 10
        push(C),  // mem[1] = 10
        push(C),  // mem[2] = 10
        move(C->getRegOffset + 1),
        String.repeat("+", 89),
        move(-(C->getRegOffset + 1)),
        push(C),  // mem[3] = 99
        // Set A = 1
        move(A->getRegOffset + 1),
        "+",
        move(-(A->getRegOffset + 1)),
        // Load from mem[A + 2] = mem[3]
        ldo(A, 2),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(99)  // A.L
    })

  })

  // shiftLeft(reg) shifts A left by the value in reg (A = A << reg)
  describe("shiftLeft", () => {
    test("shiftLeft by 0: A=5, B=0 → A=5", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(5)  // A.L
    })

    test("shiftLeft by 1: A=5, B=1 → A=10", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        "+",
        move(-(B->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(10)  // A.L
    })

    test("shiftLeft by 2: A=3, B=2 → A=12", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 3),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 2),
        move(-(B->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(12)  // A.L
    })

    test("shiftLeft by 4: A=1, B=4 → A=16", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        "+",
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 4),
        move(-(B->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(16)  // A.L
    })

    test("shiftLeft by 8: A=1, B=8 → A=256 (H=1, L=0)", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        "+",
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 8),
        move(-(B->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(1)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("shiftLeft zero: A=0, B=5 → A=0", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("shiftLeft preserves shift register: A=1, B=3 → B still 3", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        "+",
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 3),
        move(-(B->getRegOffset + 1)),
        shiftLeft(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(8)  // A.L = 1 << 3
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(3)  // B.L (preserved)
    })

    test("shiftLeft using C: A=2, C=3 → A=16", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 2),
        move(-(A->getRegOffset + 1)),
        move(C->getRegOffset + 1),
        String.repeat("+", 3),
        move(-(C->getRegOffset + 1)),
        shiftLeft(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(16)  // A.L = 2 << 3
    })
  })

  // shiftRight(reg) shifts A right by the value in reg (A = A >> reg)
  describe("shiftRight", () => {
    test("shiftRight by 0: A=20, B=0 → A=20", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 20),
        move(-(A->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(20)  // A.L
    })

    test("shiftRight by 1: A=20, B=1 → A=10", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 20),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        "+",
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(10)  // A.L
    })

    test("shiftRight by 2: A=24, B=2 → A=6", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 24),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 2),
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(6)  // A.L
    })

    test("shiftRight by 4: A=128, B=4 → A=8", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 128),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 4),
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(8)  // A.L
    })

    test("shiftRight with truncation: A=15, B=1 → A=7", () => {
      // 15 >> 1 = 7 (truncates 0.5)
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 15),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        "+",
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(7)  // A.L
    })

    test("shiftRight from high byte: A=256, B=8 → A=1", () => {
      let bfCode = [
        // A = 256 = (1, 0)
        move(A->getRegOffset),
        "+",
        move(-(A->getRegOffset)),
        move(B->getRegOffset + 1),
        String.repeat("+", 8),
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(1)  // A.L
    })

    test("shiftRight zero: A=0, B=5 → A=0", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(0)  // A.L
    })

    test("shiftRight preserves shift register: A=16, B=2 → B still 2", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 16),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 2),
        move(-(B->getRegOffset + 1)),
        shiftRight(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(4)  // A.L = 16 >> 2
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(2)  // B.L (preserved)
    })
  })

  // cmp(reg) compares A with reg and sets Flags register
  // Flags.H = EQ (1 if A == reg, 0 otherwise)
  // Flags.L = GT (1 if A > reg, 0 otherwise)
  describe("cmp", () => {
    test("cmp equal: A=10, B=10 → EQ=1, GT=0", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("cmp greater: A=15, B=10 → EQ=0, GT=1", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 15),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("cmp less: A=5, B=10 → EQ=0, GT=0", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("cmp zeros: A=0, B=0 → EQ=1, GT=0", () => {
      let bfCode = [cmp(B)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("cmp A > 0 with B = 0: A=5, B=0 → EQ=0, GT=1", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("cmp A = 0 with B > 0: A=0, B=5 → EQ=0, GT=0", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("cmp with high byte equal: A=(1,5), B=(1,5) → EQ=1, GT=0", () => {
      let bfCode = [
        move(A->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("cmp with high byte greater: A=(2,0), B=(1,255) → EQ=0, GT=1", () => {
      // A = 512, B = 511
      let bfCode = [
        move(A->getRegOffset),
        String.repeat("+", 2),
        move(-(A->getRegOffset)),
        move(B->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 255),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("cmp A with itself: A=42, cmp(A) → EQ=1, GT=0", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(A->getRegOffset + 1)),
        cmp(A),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("cmp using C: A=20, C=15 → EQ=0, GT=1", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 20),
        move(-(A->getRegOffset + 1)),
        move(C->getRegOffset + 1),
        String.repeat("+", 15),
        move(-(C->getRegOffset + 1)),
        cmp(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("cmp does not overwrite T7: T7=99, A=5, B=3, cmp(B) → T7 still 99", () => {
      let bfCode = [
        // Set T7.L = 99
        move(T7->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(T7->getRegOffset + 1)),
        // Set A = 5
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        // Set B = 3
        move(B->getRegOffset + 1),
        String.repeat("+", 3),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // Verify cmp result
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
      // Verify T7 is preserved
      expect(mem->Array.getUnsafe(T7->getRegOffset))->Expect.toBe(0)  // T7.H
      expect(mem->Array.getUnsafe(T7->getRegOffset + 1))->Expect.toBe(99)  // T7.L (preserved)
    })

    test("cmp clears previous Flags: Flags=(1,1), A=5, B=10 → EQ=0, GT=0", () => {
      let bfCode = [
        // Set Flags to (1, 1) first
        move(Flags->getRegOffset),
        "+",
        move(1),
        "+",
        move(-(Flags->getRegOffset + 1)),
        // Set A = 5, B = 10
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 10),
        move(-(B->getRegOffset + 1)),
        cmp(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })
  })

  // tst() tests if A === 0, sets Flags accordingly
  // Flags.H = EQ (1 if A == 0, 0 otherwise)
  // Flags.L = GT (1 if A > 0, 0 otherwise)
  describe("tst", () => {
    test("tst when A=0: A=0 → EQ=1, GT=0", () => {
      let bfCode = [tst()]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("tst when A>0 (low byte): A=5 → EQ=0, GT=1", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("tst when A>0 (high byte): A=(1,0) → EQ=0, GT=1", () => {
      let bfCode = [
        move(A->getRegOffset),
        "+",
        move(-(A->getRegOffset)),
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("tst when A>0 (both bytes): A=(1,5) → EQ=0, GT=1", () => {
      let bfCode = [
        move(A->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("tst clears previous Flags: Flags=(1,1), A=0 → EQ=1, GT=0", () => {
      let bfCode = [
        // Set Flags to (1, 1) first
        move(Flags->getRegOffset),
        "+",
        move(1),
        "+",
        move(-(Flags->getRegOffset + 1)),
        // A is 0
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })

    test("tst clears previous Flags: Flags=(1,1), A=5 → EQ=0, GT=1", () => {
      let bfCode = [
        // Set Flags to (1, 1) first
        move(Flags->getRegOffset),
        "+",
        move(1),
        "+",
        move(-(Flags->getRegOffset + 1)),
        // Set A = 5
        move(A->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(A->getRegOffset + 1)),
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })

    test("tst preserves A: A=42, tst() → A still 42", () => {
      let bfCode = [
        move(A->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(A->getRegOffset + 1)),
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(A->getRegOffset))->Expect.toBe(0)  // A.H
      expect(mem->Array.getUnsafe(A->getRegOffset + 1))->Expect.toBe(42)  // A.L (preserved)
    })

    test("tst with large value: A=1000 → EQ=0, GT=1", () => {
      let bfCode = [
        ldi(1000),
        tst(),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })
  })

  // jmp(immediate) loads an immediate value into IP (IP = immediate)
  describe("jmp", () => {
    test("jmp small value: jmp(42) → IP=42", () => {
      let bfCode = [jmp(42)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jmp zero: jmp(0) → IP=0", () => {
      let bfCode = [
        // First set IP to something
        move(IP->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(IP->getRegOffset + 1)),
        // Then jump to 0
        jmp(0),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jmp max byte: jmp(255) → IP=255", () => {
      let bfCode = [jmp(255)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(255)  // IP.L
    })

    test("jmp with overflow into high byte: jmp(256) → IP=(1,0)", () => {
      let bfCode = [jmp(256)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(1)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jmp larger value: jmp(300) → IP=(1,44)", () => {
      // 300 = 256 + 44
      let bfCode = [jmp(300)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(1)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(44)  // IP.L
    })

    test("jmp 16-bit value: jmp(1000) → IP=(3,232)", () => {
      // 1000 = 3*256 + 232
      let bfCode = [jmp(1000)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jmp max 16-bit: jmp(65535) → IP=(255,255)", () => {
      let bfCode = [jmp(65535)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(255)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(255)  // IP.L
    })

    test("jmp clears previous value: IP=99, jmp(5) → IP=5", () => {
      let bfCode = [
        move(IP->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(IP->getRegOffset + 1)),
        jmp(5),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(5)  // IP.L
    })

    test("jmp negative underflows: jmp(-1) → IP=(255,255)", () => {
      // -1 mod 65536 = 65535 = (255, 255)
      let bfCode = [jmp(-1)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(255)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(255)  // IP.L
    })

    test("jmp negative larger: jmp(-10) → IP=(255,246)", () => {
      // -10 mod 65536 = 65526 = 255*256 + 246
      let bfCode = [jmp(-10)]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(255)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(246)  // IP.L
    })
  })

  // jeq(value) jumps to value if EQ flag is set (A == B from previous cmp)
  describe("jeq", () => {
    test("jeq jumps when equal: A=10, B=10, cmp(B), jeq(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jeq(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jeq does not jump when greater: A=15, B=10, cmp(B), jeq(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jeq(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jeq does not jump when less: A=5, B=10, cmp(B), jeq(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jeq(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jeq with zeros: A=0, B=0, cmp(B), jeq(100) → IP=100", () => {
      let bfCode = [
        cmp(B),  // A and B are both 0
        jeq(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(100)  // IP.L
    })

    test("jeq with 16-bit target: A=5, B=5, cmp(B), jeq(1000) → IP=(3,232)", () => {
      let bfCode = [
        ldi(5),
        sto(B),
        ldi(5),
        cmp(B),
        jeq(1000),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jeq preserves IP when not jumping: IP=50, A=1, B=2, cmp(B), jeq(100) → IP=50", () => {
      let bfCode = [
        jmp(50),  // Set IP to 50
        ldi(2),
        sto(B),
        ldi(1),
        cmp(B),
        jeq(100),  // Should not jump since 1 != 2
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(50)  // IP.L
    })

    test("jeq with high byte equal: A=(1,5), B=(1,5), cmp(B), jeq(77) → IP=77", () => {
      let bfCode = [
        ldi(261),  // (1, 5)
        sto(B),
        ldi(261),
        cmp(B),
        jeq(77),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(77)  // IP.L
    })

    test("jeq does not modify flags: A=10, B=10, cmp(B), jeq(42) → EQ still 1", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jeq(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // Flags should be preserved after jeq
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(1)  // EQ = 1
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })
  })

  // jne(value) jumps to value if EQ flag is NOT set (A != B from previous cmp)
  describe("jne", () => {
    test("jne does not jump when equal: A=10, B=10, cmp(B), jne(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jne(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jne jumps when greater: A=15, B=10, cmp(B), jne(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jne(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jne jumps when less: A=5, B=10, cmp(B), jne(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jne(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jne does not jump with zeros: A=0, B=0, cmp(B), jne(100) → IP=0", () => {
      let bfCode = [
        cmp(B),  // A and B are both 0
        jne(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jne with 16-bit target: A=5, B=10, cmp(B), jne(1000) → IP=(3,232)", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jne(1000),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jne preserves IP when not jumping: IP=50, A=10, B=10, cmp(B), jne(100) → IP=50", () => {
      let bfCode = [
        jmp(50),  // Set IP to 50
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jne(100),  // Should not jump since 10 == 10
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(50)  // IP.L
    })

    test("jne with high byte different: A=(1,5), B=(1,6), cmp(B), jne(77) → IP=77", () => {
      let bfCode = [
        ldi(262),  // (1, 6)
        sto(B),
        ldi(261),  // (1, 5)
        cmp(B),
        jne(77),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(77)  // IP.L
    })

    test("jne does not modify flags: A=5, B=10, cmp(B), jne(42) → EQ still 0, GT still 0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jne(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // Flags should be preserved after jne
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })
  })

  // jgt(value) jumps to value if GT flag is set (A > B from previous cmp)
  describe("jgt", () => {
    test("jgt jumps when greater: A=15, B=10, cmp(B), jgt(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jgt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jgt does not jump when equal: A=10, B=10, cmp(B), jgt(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jgt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jgt does not jump when less: A=5, B=10, cmp(B), jgt(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jgt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jgt does not jump with zeros: A=0, B=0, cmp(B), jgt(100) → IP=0", () => {
      let bfCode = [
        cmp(B),  // A and B are both 0
        jgt(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jgt jumps when A > 0 and B = 0: A=5, B=0, cmp(B), jgt(100) → IP=100", () => {
      let bfCode = [
        ldi(5),
        cmp(B),  // B is 0
        jgt(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(100)  // IP.L
    })

    test("jgt with 16-bit target: A=20, B=10, cmp(B), jgt(1000) → IP=(3,232)", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(20),
        cmp(B),
        jgt(1000),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jgt preserves IP when not jumping: IP=50, A=5, B=10, cmp(B), jgt(100) → IP=50", () => {
      let bfCode = [
        jmp(50),  // Set IP to 50
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jgt(100),  // Should not jump since 5 < 10
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(50)  // IP.L
    })

    test("jgt with high byte greater: A=(2,0), B=(1,255), cmp(B), jgt(77) → IP=77", () => {
      let bfCode = [
        ldi(511),  // (1, 255)
        sto(B),
        ldi(512),  // (2, 0)
        cmp(B),
        jgt(77),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(77)  // IP.L
    })

    test("jgt does not modify flags: A=15, B=10, cmp(B), jgt(42) → GT still 1", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jgt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      // Flags should be preserved after jgt
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })
  })

  // jle(value) jumps to value if GT flag is NOT set (A <= B from previous cmp)
  describe("jle", () => {
    test("jle jumps when less: A=5, B=10, cmp(B), jle(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jle(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jle jumps when equal: A=10, B=10, cmp(B), jle(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jle(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jle does not jump when greater: A=15, B=10, cmp(B), jle(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jle(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jle jumps with zeros: A=0, B=0, cmp(B), jle(100) → IP=100", () => {
      let bfCode = [
        cmp(B),  // A and B are both 0
        jle(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(100)  // IP.L
    })

    test("jle with 16-bit target: A=5, B=10, cmp(B), jle(1000) → IP=(3,232)", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jle(1000),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jle does not modify flags: A=5, B=10, cmp(B), jle(42) → flags preserved", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jle(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })
  })

  // jge(value) jumps to value if EQ OR GT flag is set (A >= B from previous cmp)
  describe("jge", () => {
    test("jge jumps when greater: A=15, B=10, cmp(B), jge(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jge(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jge jumps when equal: A=10, B=10, cmp(B), jge(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jge(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jge does not jump when less: A=5, B=10, cmp(B), jge(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jge(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jge jumps with zeros: A=0, B=0, cmp(B), jge(100) → IP=100", () => {
      let bfCode = [
        cmp(B),  // A and B are both 0
        jge(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(100)  // IP.L
    })

    test("jge with 16-bit target: A=20, B=10, cmp(B), jge(1000) → IP=(3,232)", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(20),
        cmp(B),
        jge(1000),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jge does not modify flags: A=15, B=10, cmp(B), jge(42) → flags preserved", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jge(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(1)  // GT = 1
    })
  })

  // jlt(value) jumps to value if neither EQ nor GT flag is set (A < B from previous cmp)
  describe("jlt", () => {
    test("jlt jumps when less: A=5, B=10, cmp(B), jlt(42) → IP=42", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jlt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
    })

    test("jlt does not jump when equal: A=10, B=10, cmp(B), jlt(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(10),
        cmp(B),
        jlt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jlt does not jump when greater: A=15, B=10, cmp(B), jlt(42) → IP=0", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(15),
        cmp(B),
        jlt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jlt does not jump with zeros: A=0, B=0, cmp(B), jlt(100) → IP=0", () => {
      let bfCode = [
        cmp(B),  // A and B are both 0
        jlt(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jlt jumps when A = 0 and B > 0: A=0, B=5, cmp(B), jlt(100) → IP=100", () => {
      let bfCode = [
        ldi(5),
        sto(B),
        ldi(0),
        cmp(B),
        jlt(100),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(100)  // IP.L
    })

    test("jlt with 16-bit target: A=5, B=10, cmp(B), jlt(1000) → IP=(3,232)", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jlt(1000),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(3)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(232)  // IP.L
    })

    test("jlt does not modify flags: A=5, B=10, cmp(B), jlt(42) → flags preserved", () => {
      let bfCode = [
        ldi(10),
        sto(B),
        ldi(5),
        cmp(B),
        jlt(42),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(Flags->getRegOffset))->Expect.toBe(0)  // EQ = 0
      expect(mem->Array.getUnsafe(Flags->getRegOffset + 1))->Expect.toBe(0)  // GT = 0
    })
  })

  // jmpr(reg) copies reg value into IP (IP = reg)
  describe("jmpr", () => {
    test("jmpr B to IP: B=42 → IP=42, B=42", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 42),
        move(-(B->getRegOffset + 1)),
        jmpr(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(42)  // IP.L
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(0)  // B.H
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(42)  // B.L (preserved)
    })

    test("jmpr C to IP: C=100 → IP=100, C=100", () => {
      let bfCode = [
        move(C->getRegOffset + 1),
        String.repeat("+", 100),
        move(-(C->getRegOffset + 1)),
        jmpr(C),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(100)  // IP.L
      expect(mem->Array.getUnsafe(C->getRegOffset))->Expect.toBe(0)  // C.H
      expect(mem->Array.getUnsafe(C->getRegOffset + 1))->Expect.toBe(100)  // C.L (preserved)
    })

    test("jmpr clears IP before copy: IP=99, B=5 → IP=5", () => {
      let bfCode = [
        move(IP->getRegOffset + 1),
        String.repeat("+", 99),
        move(-(IP->getRegOffset + 1)),
        move(B->getRegOffset + 1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        jmpr(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(5)  // IP.L
    })

    test("jmpr with high byte: B=(1,5) → IP=(1,5)", () => {
      let bfCode = [
        move(B->getRegOffset),
        "+",
        move(1),
        String.repeat("+", 5),
        move(-(B->getRegOffset + 1)),
        jmpr(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(1)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(5)  // IP.L
      expect(mem->Array.getUnsafe(B->getRegOffset))->Expect.toBe(1)  // B.H (preserved)
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(5)  // B.L (preserved)
    })

    test("jmpr zero value: B=0 → IP=0", () => {
      let bfCode = [
        move(IP->getRegOffset + 1),
        String.repeat("+", 25),
        move(-(IP->getRegOffset + 1)),
        jmpr(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(0)  // IP.L
    })

    test("jmpr max value: B=255 → IP=255", () => {
      let bfCode = [
        move(B->getRegOffset + 1),
        String.repeat("+", 255),
        move(-(B->getRegOffset + 1)),
        jmpr(B),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(255)  // IP.L
      expect(mem->Array.getUnsafe(B->getRegOffset + 1))->Expect.toBe(255)  // B.L (preserved)
    })

    test("jmpr D to IP: D=200 → IP=200", () => {
      let bfCode = [
        move(D->getRegOffset + 1),
        String.repeat("+", 200),
        move(-(D->getRegOffset + 1)),
        jmpr(D),
      ]->Array.join("")
      let output = bfCode->run

      expect(output->Result.isOk)->Expect.toBeTrue
      let mem = output->Result.getOr([])
      expect(mem->Array.getUnsafe(IP->getRegOffset))->Expect.toBe(0)  // IP.H
      expect(mem->Array.getUnsafe(IP->getRegOffset + 1))->Expect.toBe(200)  // IP.L
      expect(mem->Array.getUnsafe(D->getRegOffset + 1))->Expect.toBe(200)  // D.L (preserved)
    })
  })
})
