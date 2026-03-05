open VM2
open Operations

let listen = e => {
  Console.log(e)
  e
}

let main = () => {
  [
    ldi(4),
    sto(B),
    ldi(3),
    sto(C),
    ldi(2),
    sto(D),
    push(B),
    push(C),
    push(D),
    ldi(0),
    ldo(A, 0),
    "#"
  ]
  ->Array.join("")
  ->Optimizer.run
  ->listen
  ->MicroInterpreter.run
}

Console.log(main())
