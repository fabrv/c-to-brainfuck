open VM2
open Operations

let listen = e => {
  Console.log(e)
  e
}

let main = () => {
  [
    // Set C = (1, 5)
    move(C->getRegOffset),
    "+",
    move(1),
    String.repeat("+", 5),
    move(-(C->getRegOffset + 1)),
    push(C),
    // Load from mem[0] into A
    ld(B),
    "#"
  ]
  ->Array.join("")
  ->Optimizer.run
  ->listen
  ->MicroInterpreter.run
}

Console.log(main())
