open VM2

let listen = e => {
  Console.log(e)
  e
}

let main = () => {
  ["++>>>>>+++>>>++>++++++<<<<<<<<<", add(B), "#"]
  ->Array.join("")
  ->Optimizer.run
  ->listen
  ->MicroInterpreter.run
}

Console.log(main())
