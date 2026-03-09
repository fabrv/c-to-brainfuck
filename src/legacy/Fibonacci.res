open Bootstraper

// Fibonacci(10) = 55
// Encodes examples/fibonacci.asm into VM bytecode
//
// Byte layout:
//  0: STO R1     (B = 0)
//  1: LDI 0x000A (load 10)
//  4: STO R3     (D = 10, the limit)
//  5: LDI 0x0001 (load 1)
//  8: STO R2     (C = 1, counter)
//  9: LDI 0x0001 (load 1, A = fib(1))
// loop = 0x0C (12):
// 12: PUSH R0
// 13: ADD R1
// 14: POP R1
// 15: INC R2
// 16: PUSH R0
// 17: MOV R2
// 18: CMP R3
// 19: POP R0
// 20: JLT 0x000C
// 23: EOF

let pushByte = value => [
  load(A, value),
  Stack.push(Reg(A, Low)),
]->Array.join("")

let code = [
  // addr 00: STO R1 — B = 0
  pushByte(73),
  // addr 01: LDI 0x000A
  pushByte(96),
  pushByte(0),
  pushByte(10),
  // addr 04: STO R3
  pushByte(75),
  // addr 05: LDI 0x0001
  pushByte(96),
  pushByte(0),
  pushByte(1),
  // addr 08: STO R2
  pushByte(74),
  // addr 09: LDI 0x0001
  pushByte(96),
  pushByte(0),
  pushByte(1),
  // loop (addr 0x0C):
  // PUSH R0
  pushByte(224),
  // ADD R1
  // pushByte(1),
  // // POP R1
  // pushByte(233),
  // // INC R2
  // pushByte(242),
  // // PUSH R0
  // pushByte(224),
  // // MOV R2
  // pushByte(66),
  // // CMP R3
  // pushByte(131),
  // // POP R0
  // pushByte(232),
  // // JLT loop (0x000C)
  // pushByte(168),
  // pushByte(0),
  // pushByte(12),
  // EOF
  pushByte(255),
  runLoop()
]->Array.join("\n")

await Bindings.write("fibonacci.brainfuck", code->Optimizer.run)
