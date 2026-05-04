open Compiler

type state = {
  memory: array<int>,
  dp: int,
}

let makeState = () => {memory: Array.make(~length=256, 0), dp: 0}

let get = (s: state, ~offset: int=0) => s.memory->Array.get(s.dp + offset)->Option.getOr(0)

let set = (s: state, v: int, ~offset: int=0) => {
  let mem = s.memory->Array.copy
  mem->Array.setUnsafe(s.dp+offset, v)
  {...s, memory: mem}
}

let mod = (n: int, m: int) => ((n % m) + m) % m

external prompt: (string) => unit = "prompt"

@val @scope(("process", "stdout"))
external write: string => unit = "write"

let memdump = (mem: array<int>, dp: int) => {
  let registerName = [
    "IO", "A ", "B ", "C ", "D ", "E ", "IP", "FP", "SP",
    "T0", "T1", "T2", "T3", "T4", "T5", "T6",
    "FL", "T7",
  ]

  let red = (str) => `\x1b[31m${str}\x1b[0m`;
  // let green = (str) => `\x1b[32m${str}\x1b[0m`;
  let registers = mem
    ->Array.slice(~end=(18*4))
    ->Array.mapWithIndex((e, i) => {
      if (i->mod(4) == 0) {
        let regName = registerName->Array.getUnsafe(i / 4)
        let next = mem->Array.getUnsafe(i+1)
        let val = next + (e * 256)
        `${(i->mod(32) == 0) ? "\n" : ""}${regName}: ${val->Int.toString} | `
      } else {
        ""
      }
    })->Array.join("")

  let ram = mem
    ->Array.mapWithIndex((e, i) => {
      let val = i == dp ? red(e->Int.toString) : e->Int.toString
      if (i->mod(4) == 0) {
        `${i->mod(32) == 0 ? "\n" : ""}| ${val} `
      } else {
        `${val} `
      }
    })->Array.join("")

  let str = `
dp: ${dp->Int.toString}
${ram}
`
  Console.log(str)
  // prompt("")
}

let wordDec = (s: state): state => {
  let newLow = mod(get(s, ~offset=-1) - 1, 256)
  let newHigh = newLow === 255 ? mod(get(s, ~offset=-2) -1, 256) : get(s, ~offset=-2)

  let newState = s
  ->set(newLow, ~offset=-1)
  ->set(newHigh, ~offset=-2)

  {...newState, dp: s.dp - 1}
}

let rec exec = (s: state, ast: list<tree>): state => {
  switch ast {
  | list{} => s
  | list{
    LoopNode(list{
      ModifyNode(-1),
    }),
    MoveNode(1),
    LoopNode(list{
      ModifyNode(-1),
    }),
    MoveNode(-2),
    LoopNode(list{
      MoveNode(1),
      ModifyNode(1),
      MoveNode(1),
      ModifyNode(1),
      MoveNode(-2),
      ModifyNode(-1),
    }),
    MoveNode(1),
    LoopNode(list{
      MoveNode(-1),
      ModifyNode(1),
      MoveNode(1),
      ModifyNode(-1),
    }),
    ModifyNode(1),
    MoveNode(1),
    LoopNode(list{
      MoveNode(-1),
      LoopNode(list{
        ModifyNode(-1),
      }),
      MoveNode(1),
      LoopNode(list{
        ModifyNode(-1),
      }),
    }),
    MoveNode(-1),
    LoopNode(list{
      MoveNode(-2),
      ModifyNode(-1),
      MoveNode(2),
      LoopNode(list{
        ModifyNode(-1),
      }),
    }),
    MoveNode(-1),
    ModifyNode(-1),
    ...rest
    } =>
      exec(wordDec(s), rest)
  | list{MoveNode(n), ...rest} => exec({...s, dp: s.dp + n}, rest)
  | list{ModifyNode(n), ...rest} => exec(set(s, mod(get(s) + n, 256)), rest)
  | list{LoopNode(body), ...rest} =>
    if get(s) == 0 {
      exec(s, rest)
    } else {
      let s2 = exec(s, body)
      exec(s2, ast)
    }
  | list{OpNode(Debug), ...rest} =>
    memdump(s.memory, s.dp) 
    exec(s, rest)
  | list{OpNode(Output), ...rest} =>
    write(String.fromCodePoint(get(s)))
    exec(s, rest)
  | list{OpNode(_), ...rest} => exec(s, rest)
  }
}

let run = (code: string) => {
  code
  ->tokenize
  ->parse
  ->Result.map(ast => exec(makeState(), ast).memory)
}

