open VM2
open Compiler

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
      "loop:",
      ldi(0),       // 6: A = 0
      cmp(B),       // 7: compare 0 with B
      jeq(22),      // 8: if B == 0, jump to end
      mov(D),       // 9: A = fib_curr
      sto(E),       // 10: E = temp = fib_curr
      add(C),       // 11: A = fib_curr + fib_prev
      sto(D),       // 12: D = new fib_curr
      mov(E),       // 13: A = temp
      sto(C),       // 14: C = fib_prev = old fib_curr
      ldi(1),       // 15: A = 1
      sto(E),       // 16: E = 1
      mov(B),       // 17: A = B
      sub(E),       // 18: A = B - 1
      sto(B),       // 19: B = B - 1
      jmp(6),       // 20: jump back to loop
      "end:",
      mov(C),       // 21: A = fib(n) (result in C after n iterations)
      jmp(100),     // 22: halt
    ]),
    "#"
  ]

let opToName = operation => switch (operation: operation) {
| Output => "Output"
| Input => "Input"
| Debug => "Debug"
}

let rec printTree = tree => switch tree {
| list{} => ""
| list{OpNode(op), ...tail} => `OpNode(${op->opToName},\n` ++ printTree(tail)
| list{MoveNode(n), ...tail} => `MoveNode(${n->Int.toString}),\n` ++ printTree(tail)
| list{ModifyNode(n), ...tail} => `ModifyNode(${n->Int.toString}),\n` ++ printTree(tail) 
| list{ClearCell, ...tail} => `ClearCell,\n` ++ printTree(tail)
| list{Copy(a, b), ...tail} => `Copy(${a->Int.toString}, ${b->Int.toString})\n` ++ printTree(tail)
| list{Translate(a), ...tail} => `Translate(${a->Int.toString}),\n` ++ printTree(tail)
| list{LoopNode(children), ...tail} =>
  `LoopNode(list{\n${printTree(children)}})\n` ++ printTree(tail)
}

let main = () => {
  Patterns.if_(2, ["TRUE"], ["FALSE"])
  ->listen
  ->tokenize
  ->parse
  ->Result.map(foldCellIdioms)
  ->Result.map(printTree)
  ->Result.map(listen)
}
Console.log(main())
