open Test
open VM2

let run = (src: string) =>
  switch Assembler.assemble(src) {
  | Error(msg) => Error(msg)
  | Ok(bf) =>
    MicroInterpreter.run(bf)->Result.mapError(_ => "runtime error")
  }

let regBase = 4

let memReg = (mem: array<int>, reg: reg) =>
  mem->Array.getUnsafe(regBase + reg->getRegOffset) * 256 +
  mem->Array.getUnsafe(regBase + reg->getRegOffset + 1)

let memA  = (mem: array<int>) => memReg(mem, A)
let memB  = (mem: array<int>) => memReg(mem, B)
let memC  = (mem: array<int>) => memReg(mem, C)
let memD  = (mem: array<int>) => memReg(mem, D)
let memSP = (mem: array<int>) => memReg(mem, SP)

describe("Assembler errors", () => {
  test("unknown mnemonic returns error", () => {
    let result = run("FOOBAR A")
    expect(result->Result.isError)->Expect.toBeTrue
  })

  test("unknown register returns error", () => {
    let result = run("ADD Z")
    expect(result->Result.isError)->Expect.toBeTrue
  })

  test("missing operand returns error", () => {
    let result = run("ADD")
    expect(result->Result.isError)->Expect.toBeTrue
  })

  test("invalid immediate returns error", () => {
    let result = run("LDI notanumber")
    expect(result->Result.isError)->Expect.toBeTrue
  })

  test("LDO missing second operand returns error", () => {
    let result = run("LDO B")
    expect(result->Result.isError)->Expect.toBeTrue
  })
})

describe("LDI / STO / MOV", () => {
  test("LDI decimal: A = 42", () => {
    let result = run("LDI 42")
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(42)
  })

  test("LDI hex: A = 0xFF = 255", () => {
    let result = run("LDI 0xFF")
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(255)
  })

  test("LDI zero: A = 0", () => {
    let result = run("LDI 0")
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(0)
  })

  test("LDI large value: A = 0x0102 = 258", () => {
    let result = run("LDI 258")
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(258)
  })

  test("STO B: A=10, B=10", () => {
    let result = run(`
      LDI 10
      STO B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    let mem = result->Result.getOr([])
    expect(mem->memA)->Expect.toBe(10)
    expect(mem->memB)->Expect.toBe(10)
  })

  test("STO R1 (alias for B)", () => {
    let result = run(`
      LDI 7
      STO R1
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memB)->Expect.toBe(7)
  })

  test("MOV copies register into A", () => {
    let result = run(`
      LDI 55
      STO B
      LDI 0
      MOV B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    let mem = result->Result.getOr([])
    expect(mem->memA)->Expect.toBe(55)
    expect(mem->memB)->Expect.toBe(55)
  })

  test("R0 alias works as operand", () => {
    let result = run(`
      LDI 3
      STO B
      MOV R0
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(3)
  })
})

describe("Arithmetic", () => {
  test("ADD: A=10 + B=5 → A=15", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 10
      ADD B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(15)
  })

  test("SUB: A=10 - B=3 → A=7", () => {
    let result = run(`
      LDI 3
      STO B
      LDI 10
      SUB B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(7)
  })

  test("MUL: A=6 * B=7 → A=42", () => {
    let result = run(`
      LDI 7
      STO B
      LDI 6
      MUL B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(42)
  })

  test("DIV: A=20 / B=4 → A=5", () => {
    let result = run(`
      LDI 4
      STO B
      LDI 20
      DIV B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(5)
  })

  test("MOD: A=17 % B=5 → A=2", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 17
      MOD B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(2)
  })

  test("INC: B=4 → B=5", () => {
    let result = run(`
      LDI 4
      STO B
      INC B
      MOV B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(5)
  })

  test("DEC: B=9 → B=8", () => {
    let result = run(`
      LDI 9
      STO B
      DEC B
      MOV B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(8)
  })

  test("ADD overflow: A=250 + B=10 → A=260", () => {
    let result = run(`
      LDI 10
      STO B
      LDI 250
      ADD B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(260)
  })
})

describe("Bitwise (boolean)", () => {
  test("AND both non-zero: A=5, B=3 → A=1", () => {
    let result = run(`
      LDI 3
      STO B
      LDI 5
      AND B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(1)
  })

  test("AND with zero: A=5, B=0 → A=0", () => {
    let result = run(`
      LDI 0
      STO B
      LDI 5
      AND B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(0)
  })

  test("OR both zero: A=0, B=0 → A=0", () => {
    let result = run(`
      LDI 0
      STO B
      LDI 0
      OR  B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(0)
  })

  test("OR one non-zero: A=0, B=5 → A=1", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 0
      OR  B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(1)
  })

  test("XOR both non-zero: A=5, B=3 → A=0", () => {
    let result = run(`
      LDI 3
      STO B
      LDI 5
      XOR B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(0)
  })

  test("XOR one zero: A=0, B=5 → A=1", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 0
      XOR B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(1)
  })
})

describe("PUSH / POP", () => {
  test("PUSH then POP: B=42, push B, pop C → C=42", () => {
    let result = run(`
      LDI 42
      STO B
      PUSH B
      POP  C
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    let mem = result->Result.getOr([])
    expect(mem->memC)->Expect.toBe(42)
    expect(mem->memSP)->Expect.toBe(0)
  })

  test("PUSH increments SP", () => {
    let result = run(`
      LDI 1
      STO B
      PUSH B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memSP)->Expect.toBe(1)
  })

  test("PUSH twice, POP twice: LIFO order", () => {
    let result = run(`
      LDI 10
      STO B
      PUSH B
      LDI 20
      STO B
      PUSH B
      POP  C
      POP  D
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    let mem = result->Result.getOr([])
    expect(mem->memC)->Expect.toBe(20)
    expect(mem->memD)->Expect.toBe(10)
    expect(mem->memSP)->Expect.toBe(0)
  })
})

describe("CMP and conditional jumps", () => {
  test("JEQ taken: A=5, CMP B=5 → jumps to end, A stays 5", () => {
    // If JEQ taken, we skip the LDI 99; result stays 5
    let result = run(`
      LDI 5
      STO B
      LDI 5
      CMP B
      JEQ end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(5)
  })

  test("JEQ not taken: A=5, CMP B=6 → does not jump, A=99", () => {
    let result = run(`
      LDI 6
      STO B
      LDI 5
      CMP B
      JEQ end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(99)
  })

  test("JNE taken: A=5, CMP B=6 → jumps, A stays 5", () => {
    let result = run(`
      LDI 6
      STO B
      LDI 5
      CMP B
      JNE end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(5)
  })

  test("JLT taken: A=3, CMP B=5 → jumps (3 < 5)", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 3
      CMP B
      JLT end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(3)
  })

  test("JGT taken: A=7, CMP B=3 → jumps (7 > 3)", () => {
    let result = run(`
      LDI 3
      STO B
      LDI 7
      CMP B
      JGT end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(7)
  })

  test("JLE taken when equal: A=5, CMP B=5 → jumps", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 5
      CMP B
      JLE end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(5)
  })

  test("JGE taken when equal: A=5, CMP B=5 → jumps", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 5
      CMP B
      JGE end
      LDI 99
end:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(5)
  })
})

describe("Labels", () => {
  test("standalone label occupies a NOP slot", () => {
    // label at slot 1 → JMP 1 loops back to NOP then slot 2 (LDI 5)
    // We check the program can at least assemble and run without error
    let result = run(`
      LDI 42
skip:
      NOP
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(42)
  })

  test("label resolved in forward jump", () => {
    let result = run(`
      LDI 0
      JMP done
      LDI 99
done:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(0)
  })

  test("label resolved in backward jump (single iteration loop)", () => {
    // B=7; loop sets A=7, CMP A==B → JEQ exits on first iteration
    let result = run(`
      LDI 7
      STO B
loop:
      LDI 7
      CMP B
      JEQ done
      JMP loop
done:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(7)
  })

  test("multiple labels in one program", () => {
    let result = run(`
      LDI 1
      STO B
      CMP B
      JEQ trueBranch
      LDI 0
      JMP done
trueBranch:
      LDI 1
done:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(1)
  })
})

describe("NOP", () => {
  test("NOP does not change A", () => {
    let result = run(`
      LDI 7
      NOP
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(7)
  })

  test("multiple NOPs do not change state", () => {
    let result = run(`
      LDI 3
      STO B
      NOP
      NOP
      NOP
      MOV B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(3)
  })
})

describe("Comments", () => {
  test("inline comments are ignored", () => {
    let result = run(`
      LDI 10  ; load ten
      STO B   ; store into B
      LDI 5   ; load five
      ADD B   ; A = 5 + 10
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(15)
  })

  test("full-line comments are ignored", () => {
    let result = run(`
      ; this is a comment
      LDI 99
      ; another comment
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(99)
  })
})

// ── OUT ───────────────────────────────────────────────────────────────────────

describe("OUT", () => {
  test("OUT assembles and runs without error, A unchanged", () => {
    let result = run(`
      LDI 65
      OUT R0
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(65)
  })

  test("OUT with stored value: STO then OUT leaves B unchanged", () => {
    let result = run(`
      LDI 72
      STO B
      OUT B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memB)->Expect.toBe(72)
  })
})

// ── Integration ───────────────────────────────────────────────────────────────
// Note: programs with many loop iterations are slow through the VM dispatch
// and are covered by Scratch.res / manual runs instead.

describe("Integration", () => {
  test("multi-instruction sequence: (3 + 4) * 2 = 14", () => {
    let result = run(`
      LDI 3
      STO B
      LDI 4
      ADD B
      STO C
      LDI 2
      STO B
      MOV C
      MUL B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(14)
  })

  test("push/pop roundtrip preserves value across computation", () => {
    let result = run(`
      LDI 99
      PUSH R0
      LDI 1
      STO B
      LDI 2
      ADD B
      POP  B
      MOV B
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(99)
  })

  test("conditional skips: A ends as 7 when path taken", () => {
    let result = run(`
      LDI 5
      STO B
      LDI 5
      CMP B
      JNE skip
      LDI 7
skip:
    `)
    expect(result->Result.isOk)->Expect.toBeTrue
    expect(result->Result.getOr([])->memA)->Expect.toBe(7)
  })
})
