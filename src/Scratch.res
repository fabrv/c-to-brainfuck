open VM2
open Operations

let listen = e => {
  Console.log(e)
  e
}

let main = () => {
  [`+  RUN LOOP VARIABLE
    >+< INSTRUCTION POINTER
    [
      // IF IP == 1
      >[>+>+<<-]>>[<<+>>-]
      <-${Patterns.if_(1, [], [
        ">>",
        Patterns.wordDec(2),
        "<<",
        "<+>",
      ])}
      [-]
      // IF IP == 2
      <[>+>+<<-]>>[<<+>>-]
      <--${Patterns.if_(1, [], [
        ">>",
        move(B->getRegOffset),
        "+++",
        move(-(B->getRegOffset)),
        "<<",
        "<+>"
      ])}
      // IF IP == 3
      <[>+>+<<-]>>[<<+>>-]
      <---${Patterns.if_(1, [], [
        "<<-", // SET RUN VAR TO 0 (EOP)
        ">>"
      ])}
      <<
    ]#`]
  ->Array.join("")
  ->Optimizer.run
  ->listen
  ->MicroInterpreter.run
}

Console.log(main())
