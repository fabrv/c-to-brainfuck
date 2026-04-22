open Prelude
open Bindings
let ops = [">", "<", "+", "-", "[", "]", ".", ","]

type operation =
| Output
| Input
| Debug

type token =
| ...operation
| Left
| Right
| Inc
| Dec
| LBracket(int)
| RBracket(int)
| NoOp

external tokenToOperation: token => operation = "%identity"

let charToToken = (char, index) => {
  switch char {
  | ">" => Right
  | "<" => Left
  | "+" => Inc
  | "-" => Dec
  | "[" => LBracket(index)
  | "]" => RBracket(index)
  | "." => Output
  | "," => Input
  | "#" => Debug
  | _ => NoOp
  }
}

let tokenize = string =>
  string
  ->String.split("")
  ->Array.mapWithIndex(charToToken)
  ->List.fromArray

type rec tree =
| OpNode(operation)
| MoveNode(int)
| ModifyNode(int)
| LoopNode(list<tree>)

type syntaxError =
| MissingClosingBracket(int)
| MissingOpeningBracket(int)

let errorMessage = error => switch error {
| MissingClosingBracket(_) => "Missing closing bracket"
| MissingOpeningBracket(_) => "Missing opening bracket"
}

let rec analyze = (tokens: list<token>, opened: int) => switch tokens {
| list{} => opened > 0 ? Error(MissingClosingBracket(tokens->List.size - 1)) : Ok(true) 
| list{LBracket(index)} => Error(MissingClosingBracket(index))
| list{RBracket(index)} => opened == 0 ? Error(MissingOpeningBracket(index)) : analyze(list{}, opened - 1)
| list{LBracket(_), ...tail} => analyze(tail, opened + 1)
| list{RBracket(index), ...tail} => opened > 0 ? analyze(tail, opened - 1) : Error(MissingOpeningBracket(index))
| list{_, ...tail} => analyze(tail, opened)
}

let isMove = token => token == Left || token == Right 
let isModify = token => token == Inc || token == Dec

let countChar = (value, toFind) =>
  value
  ->List.filter(token => token == toFind)
  ->List.length

let calcMoves = value => {
  let left = value->countChar(Left)
  let right = value->countChar(Right)

  right - left
}

let calcModifies = value => {
  let inc = value->countChar(Inc)
  let dec = value->countChar(Dec)

  inc - dec
}

let buildTree = (tokens: list<token>) => {
  let current = ref(tokens)
  let nodes = ref(list{})
  let stack = ref(list{})
  let running = ref(true)

  while running.contents {
    switch current.contents {
    | list{} =>
      switch stack.contents {
      | list{} => running := false
      | list{parent, ...rest} =>
        let loopNode = LoopNode(nodes.contents->List.reverse)
        nodes := list{loopNode, ...parent}
        stack := rest
      }
    | list{RBracket(_), ...tail} =>
      current := tail
      switch stack.contents {
      | list{} => running := false
      | list{parent, ...rest} =>
        let loopNode = LoopNode(nodes.contents->List.reverse)
        nodes := list{loopNode, ...parent}
        stack := rest
      }
    | list{LBracket(_), ...tail} =>
      stack := list{nodes.contents, ...stack.contents}
      nodes := list{}
      current := tail
    | list{NoOp, ...tail} =>
      current := tail
    | list{head, ...tail} if (head == Left || head == Right) =>
      let (moves, remaining) = tail->ListExt.span(isMove)
      let token = MoveNode(list{head, ...moves}->calcMoves)
      nodes := list{token, ...nodes.contents}
      current := remaining
    | list{head, ...tail} if (head == Inc || head == Dec) =>
      let (moves, remaining) = tail->ListExt.span(isModify)
      let token = ModifyNode(list{head, ...moves}->calcModifies)
      nodes := list{token, ...nodes.contents}
      current := remaining
    | list{operation, ...tail} =>
      nodes := list{OpNode(operation->tokenToOperation), ...nodes.contents}
      current := tail
    }
  }

  (nodes.contents->List.reverse, list{})
}

let parse = (tokens: list<token>) => {
  let analysis = analyze(tokens, 0)
  analysis->Result.map(_ => buildTree(tokens)->Tuple.fst)
}

let bootstrap = (code: string, input: string) => `import * as l from './lib.js'
const mem = [];
let mp = 0;
function mod(n, m) {
  return ((n % m) + m) % m;
}
let input = \`${input}\`

function read() {
  let res = input[0] ?? String.fromCharCode(0)
  input = input.substring(1)
  return res.charCodeAt(0)
}

let start = performance.now()

${code}

let end = performance.now()

console.log("Ran in ", end - start, "ms")

l.memdump(mem, mp)`

type position = (int, int)

let indexToPosition = (source, index) => {
  let rec calc = (source, index, currLine, currCol) =>
    switch (source, index, currLine, currCol) {
    | ("", _, line, col) => (line, col)
    | (_, 0, line, col) => (line, col)
    | (source, index, line, col) =>
      let newStr = source->String.substring(~start=1)
      switch source->String.charAt(0) {
      | "\n" => calc(newStr, index - 1, line + 1, 1)
      | _ => calc(newStr, index - 1, line, col + 1)
      }
    }

  switch (index) {
  | i if (i < 0 || i > source->String.length) => None
  | _ => Some(calc(source, index, 1, 1))
  }  
}

type rec idiomTree =
| OpNode(operation)
| MoveNode(int)
| ModifyNode(int)
| LoopNode(list<idiomTree>)
| ClearCell
| Split(int, int)
| Translate(int)
| Copy(int, int, int)
| If(int, int, list<idiomTree>, list<idiomTree>)
| WordDec(int, int)
| WordInc(int, int)
| WordIf(int, int, list<idiomTree>, list<idiomTree>)
| Crawler

external toPreprocessed: tree => idiomTree = "%identity"

let rec foldCellIdioms = (tree: list<tree>) => {
  switch tree {
  | list{} => list{}
  | list{LoopNode(list{ModifyNode(-1)}), ...tail} => list{ClearCell, ...foldCellIdioms(tail)}
  | list{
      LoopNode(list{
        MoveNode(directionA),
        ModifyNode(1),
        MoveNode(directionB),
        ModifyNode(1),
        MoveNode(directionC),
        ModifyNode(-1),
      }),
      ...tail
    } if ((directionA + directionB) == (-directionC)) => 
    list{Split(directionA, -directionC), ...foldCellIdioms(tail)}
  | list{
      LoopNode(list{
        MoveNode(a),
        ModifyNode(1),
        MoveNode(b),
        ModifyNode(-1),
      }),
      ...tail
    } if (a + b) == 0 => list{Translate(a), ...foldCellIdioms(tail)}
  | list{LoopNode(children), ...tail} =>
    list{LoopNode(foldCellIdioms(children)), ...foldCellIdioms(tail)}
  | list{head, ...tail} => list{head->toPreprocessed, ...foldCellIdioms(tail)}
  }
}

let rec foldComplexIdioms = (tree: list<idiomTree>) => {
  switch tree {
  | list{} => list{}
  | list{
      Split(split1, split2),
      MoveNode(offset),
      Translate(negOffset),
      MoveNode(j),
      ...tail
    } if (split1 == offset || split2 == offset) && (offset == -negOffset) =>
      list{
        Copy(split1, split2, offset),
        MoveNode(offset),
        ...foldComplexIdioms(list{MoveNode(j), ...tail})
      }
  | list{
      Split(split1, split2),
      MoveNode(offset),
      Translate(negOffset),
      ...tail
    } if (split1 == offset || split2 == offset) && (offset == -negOffset) =>
      list{
        Copy(split1, split2, offset),
        ...foldComplexIdioms(tail)
      }
  | list{LoopNode(children), ...tail} =>
    list{LoopNode(foldComplexIdioms(children)), ...foldComplexIdioms(tail)}
  | list{head, ...tail} => list{head, ...foldComplexIdioms(tail)}
  }
}

let rec foldIf = (tree: list<idiomTree>) => {
  let getTrueBlock = (block: list<idiomTree>, offset) => {
    switch block {
    | list{MoveNode(a), ...tail} =>
      let reversed = tail->List.reverse

      switch reversed {
      | list{
          ClearCell,
          MoveNode(1),
          ClearCell,
          MoveNode(b),
          ...tail
        } => Some(list{
          MoveNode(a+(offset+1)),
          ...tail->List.reverse,
          MoveNode(b-offset) 
        })
      | list{ClearCell, MoveNode(1),ClearCell,} if (a == -1) => Some(list{})
      | _ => None
      }
    | _ => None
    }
  }

  let getFalseBlock = (block: list<idiomTree>, offset) => {
    switch block {
    | list{MoveNode(a), ...tail} =>
      let reversed = tail->List.reverse
      
      switch reversed {
      | list{
          ClearCell,
          MoveNode(b),
          ...tail
        } => Some(list{
          MoveNode(a+offset),
          ...tail,
          MoveNode(b-offset)
        })
      | list{ClearCell} if (a == 0) => Some(list{})
      | _ => None
      }
    | _ => None
    }
  }


  switch tree {
  | list{} => list{}
  | list{
      MoveNode(i),
      ClearCell,
      MoveNode(1),
      ClearCell,
      MoveNode(a),
      Copy(b, c, d),
      ModifyNode(1),
      MoveNode(1),
      LoopNode(thenBlock),
      MoveNode(-1),
      LoopNode(elseBlock),
      MoveNode(j),
      ...tail
    } if a == -c =>
      let trueBlock = getTrueBlock(thenBlock, b)
      let falseBlock = getFalseBlock(elseBlock, b)

     switch (trueBlock, falseBlock) {
      | (Some(then), Some(else_)) =>  list{
        MoveNode(i-b),
        If(b, c, foldIf(then), foldIf(else_)),
        MoveNode(b),
        ...foldIf(list{MoveNode(j), ...tail})
      }
      | _ => list{
          MoveNode(i),
          ClearCell,
          MoveNode(1),
          ClearCell,
          MoveNode(a),
          Copy(b, c, d),
          ModifyNode(1),
          MoveNode(1),
          LoopNode(thenBlock),
          MoveNode(-1),
          LoopNode(elseBlock),
          MoveNode(j),
          ...foldIf(tail)
        }
      }
  | list{LoopNode(children), ...tail} =>
    list{LoopNode(foldIf(children)), ...foldIf(tail)}
  | list{head, ...tail} => list{head, ...foldIf(tail)}
  }
}

let rec foldWordIdioms = (tree: list<idiomTree>) => {
  let getTrueBlock = (block: list<idiomTree>, offset) => {
    switch block {
    | list{
      ClearCell,
      MoveNode(1),
      ClearCell,
      MoveNode(_)
    } => Some(list{})
    | list{ClearCell, MoveNode(a), ...tail} =>
      let reversed = tail->List.reverse

      switch reversed {
      | list{
          MoveNode(-1),
          ClearCell,
          MoveNode(b),
          ...tail
        } if (a + b == 1) => Some(list{
          MoveNode(a+offset),
          ...tail->List.reverse,
          MoveNode(b-(offset + 1)) 
        })
      | _ => None
      }
    | _ => None
    }
  }

  let getFalseBlock = (block: list<idiomTree>, offset) => {
    switch block {
    | list{ClearCell, MoveNode(_)} => Some(list{})
    | list{ClearCell, MoveNode(a), ...tail} =>
      let reversed = tail->List.reverse

      switch reversed {
      | list{
          MoveNode(b),
          ...tail
        } if (a == -b) => Some(list{
          MoveNode(a+(offset+1)),
          ...tail->List.reverse,
          MoveNode(b-(offset + 1)) 
        })
      | _ => None
      }
    | _ => None
    }
  }

  switch tree {
  | list{} => list{}
  | list{
      MoveNode(i),
      If(a, b, list{}, list{MoveNode(-1), ModifyNode(-1), MoveNode(1)}),
      MoveNode(c),
      MoveNode(d),
      ModifyNode(-1),
      MoveNode(j),
      ...tail
    } if c == -d && c == a => list{
      MoveNode(i-1),
      WordDec(a+1, b+1),
      MoveNode(j),
      ...foldWordIdioms(list{MoveNode(1), ...tail})
    }
  | list{
      MoveNode(i),
      ModifyNode(1),
      MoveNode(0),
      If(a, b, list{}, list{MoveNode(-1), ModifyNode(1), MoveNode(1)}),
      MoveNode(j),
      ...tail
    } => list{
      MoveNode(i-1),
      WordInc(a+1, b+1),
      MoveNode(j),
      ...foldWordIdioms(list{MoveNode(1), ...tail})
    }
  | list{
      MoveNode(y),
      ClearCell,
      MoveNode(1),
      ClearCell,
      MoveNode(a),
      If(
        b,
        c,
        list{MoveNode(d), ModifyNode(1), MoveNode(e)},
        list{MoveNode(f), ModifyNode(1), MoveNode(g)}
      ),
      MoveNode(2),
      MoveNode(-1),
      If(
        h,
        i,
        list{MoveNode(j), ModifyNode(1), MoveNode(k)},
        list{MoveNode(l), ModifyNode(1), MoveNode(m)}
      ),
      MoveNode(n),
      MoveNode(o),
      LoopNode(thenBlock),
      MoveNode(1),
      LoopNode(elseBlock),
      MoveNode(z),
      ...tail
    } => 
      let trueBlock = thenBlock->getTrueBlock(d)
      let falseBlock = elseBlock->getFalseBlock(d)

      switch (trueBlock, falseBlock) {
      | (Some(then), Some(else_)) => 
        list{
          MoveNode(y-d),
          WordIf(b, d, foldWordIdioms(then), foldWordIdioms(else_)),
          MoveNode(z),
          ...foldWordIdioms(list{MoveNode(d+1), ...tail})
        }
      | _ => list{
          MoveNode(y),
          ClearCell,
          MoveNode(1),
          ClearCell,
          MoveNode(a),
          If(
            b,
            c,
            list{MoveNode(d), ModifyNode(1), MoveNode(e)},
            list{MoveNode(f), ModifyNode(1), MoveNode(g)}
          ),
          MoveNode(2),
          MoveNode(-1),
          If(
            h,
            i,
            list{MoveNode(j), ModifyNode(1), MoveNode(k)},
            list{MoveNode(l), ModifyNode(1), MoveNode(m)}
          ),
          MoveNode(n),
          MoveNode(o),
          LoopNode(thenBlock),
          MoveNode(1),
          LoopNode(elseBlock),
          MoveNode(z),
          ...foldWordIdioms(tail)
        }
      }

  | list{If(a, b, then, else_), ...tail} => list{If(a, b, foldWordIdioms(then), foldWordIdioms(else_)), ...tail}
  | list{LoopNode(children), ...tail} =>
    list{LoopNode(foldWordIdioms(children)), ...foldWordIdioms(tail)}
  | list{head, ...tail} => list{head, ...foldWordIdioms(tail)}
  }
}

let rec foldCrawler = tree => {
  switch tree {
  | list{} => list{}
  | list{
      WordIf(2, 6, list{MoveNode(10), ModifyNode(1), MoveNode(-10)}, list{}),
      MoveNode(3),
      MoveNode(7),
      LoopNode(list{
        ClearCell,
        MoveNode(-10),
        Translate(8),
        ModifyNode(1),
        MoveNode(1),
        Translate(8),
        MoveNode(7),
        WordDec(6, 7),
        MoveNode(5),
        MoveNode(-5),
        WordIf(2, 6, list{MoveNode(10), ModifyNode(1), MoveNode(-10)}, list{}),
        MoveNode(3),
        MoveNode(7),
      }),
      MoveNode(j),
      ...tail
    } => list{
      Crawler,
      MoveNode(j+6),
      ...foldCrawler(tail)
    }
  | list{head, ...tail} => list{head, ...foldCrawler(tail)}
  }
}

let isMoveNode = node => switch node {
  | MoveNode(_) => true
  | _ => false
}

let rec joinAdjacentMoves = (tree: list<idiomTree>) => {
  switch tree {
  | list{} => list{}
  | list{MoveNode(a), ...tail} =>
    let (moves, remaining) = tail->ListExt.span(isMoveNode)
    let total = moves->List.reduce(a, (acc, node) => switch node {
      | MoveNode(n) => acc + n
      | _ => acc
    })
    if total == 0 {
      joinAdjacentMoves(remaining)
    } else {
      list{MoveNode(total), ...joinAdjacentMoves(remaining)}
    }
  | list{LoopNode(children), ...tail} =>
    list{LoopNode(joinAdjacentMoves(children)), ...joinAdjacentMoves(tail)}
  | list{If(a, b, then, else_), ...tail} =>
    list{If(a, b, joinAdjacentMoves(then), joinAdjacentMoves(else_)), ...joinAdjacentMoves(tail)}
  | list{WordIf(a, b, then, else_), ...tail} =>
    list{WordIf(a, b, joinAdjacentMoves(then), joinAdjacentMoves(else_)), ...joinAdjacentMoves(tail)}
  | list{head, ...tail} => list{head, ...joinAdjacentMoves(tail)}
  }
}

// let rec generateCode = (tree: list<tree>) => {
//   let generateLoop = (tree: list<tree>) => {
//     switch tree {
//     | list{ModifyNode(-1)} => "mem[mp] = 0;\n"
//     | list{
//       MoveNode(directionA),
//       ModifyNode(amount),
//       MoveNode(directionB),
//       ModifyNode(-1),
//       } if (Math.abs(directionA->Int.toFloat) == Math.abs(directionB->Int.toFloat)) =>
//       `mem[mp + ${directionA->Int.toString}] = mod((mem[mp + ${directionA->Int.toString}] ?? 0) + ((mem[mp] ?? 0) * ${amount->Int.toString}), 256);
// mem[mp]=0;\n`
//     | list{
//       MoveNode(directionA),
//       ModifyNode(1),
//       MoveNode(directionB),
//       ModifyNode(1),
//       MoveNode(directionC),
//       ModifyNode(-1)
//     } if ((directionA + directionB) == (-directionC)) =>
//       `mem[mp + ${directionA->Int.toString}] = mem[mp] ?? 0;
// mem[mp + ${(directionA + directionB)->Int.toString}] = mem[mp] ?? 0;
// mem[mp] = 0;\n`
//     | children => `while (mem[mp] > 0) {\n${generateCode(children)}}\n`
//     }
//   }
// 
//   let result = ref("")
//   let current = ref(tree)
//   let running = ref(true)
// 
//   while running.contents {
//     switch current.contents {
//     | list{} => running := false
//     | list{
//       LoopNode(list{
//         MoveNode(3),
//         ModifyNode(1),
//         MoveNode(-3),
//         ModifyNode(-1),
//       }),
//       MoveNode(3),
//       LoopNode(list{
//         MoveNode(3),
//         LoopNode(_),
//         MoveNode(-3),
//         LoopNode(list{
//           MoveNode(3),
//           ModifyNode(1),
//           MoveNode(-3),
//           ModifyNode(-1)
//         }),
//         ModifyNode(1),
//         MoveNode(3),
//         ModifyNode(-1),
//       }),
//       ModifyNode(1),
//       ...tail
//     } =>
//       result := result.contents ++ `//8bit crawler\nmp += ((mem[mp] * 3) + 3);\n`
//       current := tail
//     | list{
//       MoveNode(-2),
//       LoopNode(list{
//         MoveNode(-3)
//       }),
//       ...tail
//     } =>
//       result := result.contents ++ `//8bit crawler return\nmp = ${23->Int.toString};\n`
//       current := tail
//     | list{MoveNode(val), ...tail} if (val > 0) =>
//       result := result.contents ++ `mp = mp + ${val->Int.toString};\n`
//       current := tail
//     | list{MoveNode(val), ...tail} if (val < 0) =>
//       result := result.contents ++ `mp = Math.max(0, mp + ${val->Int.toString});\n`
//       current := tail
//     | list{MoveNode(_), ...tail} =>
//       current := tail
//     | list{ModifyNode(val), ...tail} if (val == 0) =>
//       current := tail
//     | list{ModifyNode(val), ...tail} =>
//       result := result.contents ++ `mem[mp] = mod((mem[mp] ?? 0) + ${val->Int.toString}, 256);\n`
//       current := tail
//     | list{OpNode(Output), ...tail} =>
//       result := result.contents ++ "process.stdout.write(String.fromCharCode(mem[mp] ?? 0));\n"
//       current := tail
//     | list{OpNode(Input), ...tail} =>
//       result := result.contents ++ "mem[mp] = read();\n"
//       current := tail
//     | list{OpNode(Debug), ...tail} =>
//       result := result.contents ++ "l.debug(mem, mp);\n"
//       current := tail
//     | list{LoopNode(children), ...tail} =>
//       result := result.contents ++ generateLoop(children)
//       current := tail
//     }
//   }
// 
//   result.contents
// }

// let handleError = (error, sourceCode) => {
//   let errorString = switch error {
//   | MissingClosingBracket(index) | MissingOpeningBracket(index) =>
//     let left = sourceCode->String.substring(~start=index - 20, ~end=index)
//     let right = sourceCode->String.substring(~start=index + 1, ~end=index + 20)
//     let char = sourceCode->String.charAt(index)
// 
//     let (line, col) = indexToPosition(sourceCode, index)->Option.getOr((-1, -1))
// 
//     `\x1b[31mBug at\x1b[0m ${line->Int.toString}:${col->Int.toString}
// 
// ${left}\x1b[31m${char}\x1b[0m${right}
// 
// ${errorMessage(error)}`
//   }
// 
//   Console.error(errorString)
// }
// 
// let getSourceAndInput = async (args: array<string>) => {
//   let sourceFile = args->Array.at(2)
//   let inputFile = args->Array.at(3)
// 
//   switch (sourceFile, inputFile) {
//   | (Some(sourceDir), Some(inputDir)) =>
//     let source = await file(sourceDir)->File.text
//     let input = await file(inputDir)->File.text
// 
//     Ok((source, input))
//   | (Some(sourceDir), None) =>
//     let source = await file(sourceDir)->File.text
//     Ok((source, ""))
//   | _ => Error(#MissingParemeter)
//   }
// }

// let listen = (a: result<list<tree>, syntaxError>) => {
//   Console.log(a->Result.map(v => {
//     Console.log(v->List.toArray)
//   }))
//   a
// }

// let run = async () => switch (await getSourceAndInput(argv)) {
// | Ok((source, input)) => 
//   let startTime = nanoseconds()
//   
//   let res = switch (
//   source
//   ->tokenize
//   ->parse
//   // ->listen
//   ->Result.map(generateCode)
//   ->Result.map(code => bootstrap(code, input))
//   ) {
//   | Error(e) => handleError(e, source)
//   | Ok(output) => await write("output.js", output)
//   }
// 
//   let endTime = nanoseconds()
// 
//   Console.log3("Compiled in", (endTime - startTime) / 1000000.0, "ms")
//   res
// | Error(#MissingParemeter) => Console.log("Missing source code file")
// }
