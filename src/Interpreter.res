open Compiler
open VM2

type state = {
  memory: array<int>,
  dp: int,
}

let opToName = operation => switch (operation: operation) {
| Output => "Output"
| Input => "Input"
| Debug => "Debug"
}

let rec printTree = tree => switch tree {
| list{} => ""
| list{OpNode(op), ...tail} => `OpNode(${op->opToName}),\n` ++ printTree(tail)
| list{MoveNode(n), ...tail} => `MoveNode(${n->Int.toString}),\n` ++ printTree(tail)
| list{ModifyNode(n), ...tail} => `ModifyNode(${n->Int.toString}),\n` ++ printTree(tail) 
| list{ClearCell, ...tail} => `ClearCell,\n` ++ printTree(tail)
| list{Split(a, b), ...tail} => `Split(${a->Int.toString}, ${b->Int.toString})\n` ++ printTree(tail)
| list{Translate(a), ...tail} => `Translate(${a->Int.toString}),\n` ++ printTree(tail)
| list{LoopNode(children), ...tail} =>
  `LoopNode(list{\n${printTree(children)}}),\n` ++ printTree(tail)
| list{Copy(a, b, c), ...tail} =>
  `Copy(${a->Int.toString}, ${b->Int.toString}, ${c->Int.toString}),\n` ++ printTree(tail)
| list{If(a, b, then, else_), ...tail} =>
  `If(${a->Int.toString}, ${b->Int.toString},\n\nlist{${printTree(then)}},\n\nlist{${printTree(else_)}}),\n`
  ++ printTree(tail)
| list{WordDec(a, b), ...tail} => `WordDec(${a->Int.toString}, ${b->Int.toString}),\n`
  ++ printTree(tail)

| list{WordInc(a, b), ...tail} => `WordInc(${a->Int.toString}, ${b->Int.toString}),\n`
  ++ printTree(tail)
| list{WordIf(a, b, then, else_), ...tail} =>
  `WordIf(${a->Int.toString}, ${b->Int.toString},\n\nlist{${printTree(then)}},\n\nlist{${printTree(else_)}}),\n`
  ++ printTree(tail)
| list{Crawler, ...tail} => `Crawler,\n` ++ printTree(tail)
}

let makeState = () => {memory: Array.make(~length=256, 0), dp: 0}

let get = (s: state, ~offset: int=0) => s.memory->Array.get(s.dp + offset)->Option.getOr(0)

let mod = (n: int, m: int) => ((n % m) + m) % m

let set = (s: state, v: int, ~offset: int=0) => {
  let memory = s.memory
  memory->Array.setUnsafe(s.dp + offset, v->mod(256))
  {...s, memory}
}

external prompt: (string) => string = "prompt"

let operation = (s, operation: operation, ~ast: list<idiomTree>=list{}) => {
  let {memory, dp} = s
  switch operation {
  | Debug =>
    // MicroInterpreter.memdump(memory, dp)
    Console.log2(`dp: ${dp->Int.toString}`, printTree(ast))
  | Output => Console.log(get(s))
  | Input => memory->Array.set(dp, prompt("Input:")->Int.fromString->Option.getOr(0)->mod(256))
  }
  s
}

let move = ({memory, dp}, n) => { memory, dp: dp + n }
let modify = (s, n) => s->set(get(s) + n)
let clearCell = s => s->set(0)
let clearWord = s => s->set(0)->move(1)->set(0)

let split = (s, offset1, offset2) => {
  let val = s->get
  s->set(0)
  ->set(val + s->get(~offset=offset1), ~offset=offset1)
  ->set(val + s->get(~offset=offset2), ~offset=offset2)
}

let translate = (s, offset) => {
  let val = s->get
  s->set(0)
  ->set(val + s->get(~offset=offset), ~offset=offset)
}

let copy = (s, offset1, offset2, offset3) => {
  let val = s->get 
  let val1 = s->get(~offset=offset1)
  let val2 = s->get(~offset=offset2)

  let moveTo1 = offset3 == offset1
  let toAdd = moveTo1 ? val1 : val2

  s->set(val + toAdd)
  ->set(val + val1, ~offset=offset1)
  ->set(val + val2, ~offset=offset2)
  ->set(0, ~offset=offset3)
}

let wordDec = (s, offset1, offset2) => {
  let high = s->get*256
  let low = s->get(~offset=1)
  let val = (high + low - 1)->mod(65536)
  
  let (newHigh, newLow) = getHighLow(val)
  s->set(newHigh)
  ->set(newLow, ~offset=1)
  ->set(0, ~offset=offset1)
  ->set(0, ~offset=offset2)
}


let wordInc = (s, offset1, offset2) => {
  let high = s->get*256
  let low = s->get(~offset=1)
  let val = (high + low + 1)->mod(65536)
  
  let (newHigh, newLow) = getHighLow(val)
  s->set(newHigh)
  ->set(newLow, ~offset=1)
  ->set(0, ~offset=offset1)
  ->set(0, ~offset=offset2)
}

let if_ = (s, offset1, offset2) => {
  s->set(0, ~offset=offset1)
  ->set(0, ~offset=offset2)
}

let wordIf_ = (s, tempOffset, flagOffset) => {
  let isTrue = s->get + s->get(~offset=1) > 0

  s->set(0, ~offset=tempOffset)
  ->set(0, ~offset=tempOffset+1)
  ->set(0, ~offset=flagOffset)
  ->set(isTrue ? 1 : 0, ~offset=flagOffset + 1)
}

let crawler = (s) => {
  let high = s->get * 256
  let low = s->get(~offset=1)
  let val = (high + low)->mod(65536)

  let rec loop = (s, i) => {
    if i >= val {
      s
    } else {
      let offset = i * 8
      s
      ->set(1, ~offset)
      ->set(0, ~offset=offset + 1)
      ->set(0, ~offset=offset + 2)
      ->set(0, ~offset=offset + 3)
      ->set(0, ~offset=offset + 6)
      ->set(0, ~offset=offset + 7)
      ->loop(i + 1)
    }
  }

  loop(s, 0)->move((val * 8) + 4)
}

let rec exec = (s: state, ast: list<idiomTree>) => {
  switch ast {
  | list{} => s
  | list{OpNode(op), ...tail} => exec(operation(s, op, ~ast=ast), tail)
  | list{MoveNode(offset), ...tail} => exec(move(s, offset), tail)
  | list{ModifyNode(n), ...tail} => exec(modify(s, n), tail)
  | list{LoopNode(children), ...tail} =>
    if get(s) == 0 {
      exec(s, tail)
    } else {
      let s2 = exec(s, children)
      exec(s2, ast)
    }
  | list{ClearCell, ...tail} => exec(clearCell(s), tail)
  | list{Split(offset1, offset2), ...tail} => exec(split(s, offset1, offset2), tail)
  | list{Translate(offset), ...tail} => exec(translate(s, offset), tail)
  | list{Copy(offset1, offset2, offset3), ...tail} => exec(copy(s, offset1, offset2, offset3), tail)
  | list{If(offset1, offset2, then_, else_), ...tail} =>
    let fn = (get(s) > 0) ? then_ : else_

    exec(exec(if_(s, offset1, offset2), fn), tail)
  | list{WordDec(offset1, offset2), ...tail} => exec(wordDec(s, offset1, offset2), tail)
  | list{WordInc(offset1, offset2), ...tail} => exec(wordInc(s, offset1, offset2), tail)
  | list{WordIf(offset1, offset2, then_, else_), ...tail} =>
    let isTrue = s->get + s->get(~offset=1) > 0
    let state = wordIf_(s, offset1, offset2)
    let fn = isTrue ? then_ : else_

    exec(
      exec(state, fn)->set(0, ~offset=offset2+1),
      tail
    )
  | list{Crawler, ...tail} => exec(crawler(s), tail)
  }
}

let run = (code: string) => {
  code
  ->tokenize
  ->parse
  ->Result.map(foldCellIdioms)
  ->Result.map(foldComplexIdioms)
  //->Result.map(foldIf)
  ->Result.map(foldWordIdioms)
  ->Result.map(foldCrawler)
  ->Result.map(joinAdjacentMoves)
  ->Result.map(ast => {
    Console.log(printTree(ast))
    ast
  })
  // ->Result.map(listen)
  ->Result.map(ast => exec(makeState(), ast).memory)
}

let harness = (name, fn, code) => {
  Console.log(`===${name}===`)
  let start = Bun.nanoseconds()
  Console.log(fn(code))
  let end = Bun.nanoseconds() 
  Console.log2("Ran in:", (end - start)/1000000000.0)
}

let test = () => {
  let code = [
        //ldi(10),
        //sto(B),
        //ldi(15),
        //">++>>>>+<<<<",
        //cmp(B),
        "#",
        jne(5),
      ]->Array.join("")

  harness("MICRO", MicroInterpreter.run, code)
  harness("COMPLETE", run, code)
}

// test()->ignore
