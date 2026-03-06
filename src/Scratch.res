open VM2
open Operations

let listen = e => {
  Console.log(e)
  e
}

let main = () => {
  [
    move(A->getRegOffset + 1),
    String.repeat("+", 20),
    move(-(A->getRegOffset + 1)),
    move(B->getRegOffset + 1),
    "+++",
    move(-(B->getRegOffset + 1)),
    shiftRight(B),
    "#"
  ]
  ->Array.join("")
  ->Optimizer.run
  ->listen
  ->MicroInterpreter.run
}

Console.log(main())
