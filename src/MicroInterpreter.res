open Compiler

type state = {
  memory: array<int>,
  dp: int,
}

let makeState = () => {memory: Array.make(~length=256, 0), dp: 0}

let get = (s: state) => s.memory->Array.get(s.dp)->Option.getOr(0)

let set = (s: state, v: int) => {
  let mem = s.memory->Array.copy
  mem->Array.setUnsafe(s.dp, v)
  {...s, memory: mem}
}

let mod = (n: int, m: int) => ((n % m) + m) % m

let memdump: (array<int>, int) => unit = %raw(`
  function memdump(mem, index) {
    let output = '';

    let green = (str) => "\x1b[32m"+str+"\x1b[0m";

    console.log("Pointer at index: "+index);
    for (let i = 0; i < mem.length; i++) {
      if (i % 16 === 0) {
        output += '\n';
      }
      if (i === index) {
        let str = "["+(mem[i] ?? 0)+"]"
        if (i % 4 === 0) {str = "|"+str}
        let val = i < 32 ? green(str) : str;
        output += val;
      } else {
        let str = " "+(mem[i] ?? 0)+" ";
        if (i % 4 === 0) {str = "|"+str}
        let val = i < 32 ? green(str) : str;
        output += val;
      }
    }
    console.log(output);
    prompt('')
  }
`)

let rec exec = (s: state, ast: list<tree>): state => {
  switch ast {
  | list{} => s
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
  | list{OpNode(_), ...rest} => exec(s, rest)
  }
}

let run = (code: string) => {
  code
  ->tokenize
  ->parse
  ->Result.map(ast => exec(makeState(), ast).memory)
}

