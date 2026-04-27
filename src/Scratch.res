open VM2
// open Compiler
// open Operations

let listen = e => {
  Console.log(e)
  e
}

let _fibonacci = [
   // Fibonacci(n): computes the nth Fibonacci number
   // Result ends up in register A

   // Initialize: n = 10
    run([
      ldi(10),      // 0: A = 10
      sto(B),       // 1: B = n (counter)
      ldi(0),       // 2: A = 0
      sto(C),       // 3: C = fib_prev = 0
      ldi(1),       // 4: A = 1
      sto(D),       // 5: D = fib_curr = 1
      "",           // 6: loop: (no-op label slot)
      ldi(0),       // 7: A = 0
      cmp(B),       // 8: compare 0 with B
      jeq(22),      // 9: if B == 0, jump to end
      mov(D),       // 10: A = fib_curr
      sto(E),       // 11: E = temp = fib_curr
      add(C),       // 12: A = fib_curr + fib_prev
      sto(D),       // 13: D = new fib_curr
      mov(E),       // 14: A = temp
      sto(C),       // 15: C = fib_prev = old fib_curr
      ldi(1),       // 16: A = 1
      sto(E),       // 17: E = 1
      mov(B),       // 18: A = B
      sub(E),       // 19: A = B - 1
      sto(B),       // 20: B = B - 1
      jmp(6),       // 21: jump back to loop
      "",           // 22: end: (no-op label slot)
      mov(C),       // 23: A = fib(n) (result in C after n iterations)
      jmp(100),     // 24: halt
    ]),
  ]->Array.join("")

let asmFib = `
        LDI   10        ; 0:  A = 10
        STO   B         ; 1:  B = n (counter)
        LDI   0         ; 2:  A = 0
        STO   C         ; 3:  C = fib_prev = 0
        LDI   1         ; 4:  A = 1
        STO   D         ; 5:  D = fib_curr = 1
loop:                   ; 6:  (no-op label slot)
        LDI   0         ; 7:  A = 0
        CMP   B         ; 8:  compare 0 with B
        JEQ   end       ; 9:  if B == 0, jump to end
        MOV   D         ; 10: A = fib_curr
        STO   E         ; 11: E = temp = fib_curr
        ADD   C         ; 12: A = fib_curr + fib_prev
        STO   D         ; 13: D = new fib_curr
        MOV   E         ; 14: A = temp
        STO   C         ; 15: C = fib_prev = old fib_curr
        LDI   1         ; 16: A = 1
        STO   E         ; 17: E = 1
        MOV   B         ; 18: A = B
        SUB   E         ; 19: A = B - 1
        STO   B         ; 20: B = B - 1
        JMP   loop      ; 21: jump back to loop
end:                    ; 22: (no-op label slot)
        MOV   C         ; 23: A = fib(n) (result in C after n iterations)
        JMP   100       ; 24: halt
`

let compareOutputs = () => {
  let direct = _fibonacci
  let assembled = switch Assembler.assemble(asmFib) {
  | Error(msg) => {
      Console.log2("Assemble error:", msg)
      ""
    }
  | Ok(code) => code
  }

  if direct == assembled {
    Console.log("MATCH: outputs are identical")
  } else {
    Console.log2("MISMATCH - direct length:", direct->String.length)
    Console.log2("MISMATCH - assembled length:", assembled->String.length)
    // Find first differing character
    let len = min(direct->String.length, assembled->String.length)
    let firstDiff = ref(-1)
    let i = ref(0)
    while i.contents < len && firstDiff.contents == -1 {
      if direct->String.charAt(i.contents) != assembled->String.charAt(i.contents) {
        firstDiff := i.contents
      }
      i := i.contents + 1
    }
    switch firstDiff.contents {
    | -1 => Console.log("Strings share a common prefix but differ in length")
    | n  =>
      Console.log2("First diff at char:", n)
      Console.log2("Direct[n-10..n+10]:", direct->String.substring(~start=max(0,n-10), ~end=n+10))
      Console.log2("Assembled[n-10..n+10]:", assembled->String.substring(~start=max(0,n-10), ~end=n+10))
    }
  }
}

let main = () => {
  switch Assembler.assemble(asmFib) {
  | Error(msg) => Console.log2("Assemble error:", msg)
  | Ok(code) =>
    switch MicroInterpreter.run(code) {
    | Error(_) => Console.log("Runtime error")
    | Ok(mem) => MicroInterpreter.memdump(mem, 0)
    }
  }
}

main()
