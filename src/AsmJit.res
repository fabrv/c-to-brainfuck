// Translates an assembly program into JavaScript for fast execution, with
// exactly the semantics of AsmInterpreter (and therefore of the BF VM).
//
// The program is split into chunks; each chunk becomes a JS function whose
// body is a `switch` over its entry points (instructions that can be reached
// by a jump: label slots + 1 and return addresses), with registers held in
// local variables. Transfers to other chunks go through a trampoline. If
// control ever reaches an instruction that is not an entry point (e.g. a
// computed jump), the reference interpreter runs until the next entry.
open AsmInterpreter

let chunkSize = 2000

let regName = i =>
  switch i {
  | 0 => "A"
  | 1 => "B"
  | 2 => "C"
  | 3 => "D"
  | 4 => "E"
  | 5 => "IP"
  | 6 => "FP"
  | _ => "SP"
  }

let i2s = Int.toString

// JS statements for instruction `pc`. `jump(target)` produces the code for
// "IP = target" (execution resumes at target + 1).
let compileInstr = (prog: program, pc: int, ~jump: string => string): string => {
  let op = prog.ops->Array.getUnsafe(pc)
  let x = prog.regs->Array.getUnsafe(pc)
  let imm = prog.imms->Array.getUnsafe(pc)
  // reading IP yields the address of the current instruction
  let rx = x == rIP ? pc->i2s : regName(x)
  let setX = v => x == rIP ? jump(`((${v}) & 65535)`) : `${regName(x)} = (${v}) & 65535;`
  let cond = (c, target) => `if (${c}) { ${jump(target->i2s)} }`
  switch op {
  | 0 => ""
  | 1 => `A = (A + ${rx}) & 65535;`
  | 2 => `A = (A - ${rx}) & 65535;`
  | 3 => `A = Math.imul(A, ${rx}) & 65535;`
  | 4 =>
    x == rA
      ? "A = 1;"
      : `if (${rx} === 0) throw new Error("division by zero at instruction ${pc->i2s}"); A = (A / ${rx}) | 0;`
  | 5 => `A = (A !== 0 && ${rx} !== 0) ? 1 : 0;`
  | 6 => `A = (A !== 0 || ${rx} !== 0) ? 1 : 0;`
  | 7 => `A = ((A !== 0) !== (${rx} !== 0)) ? 1 : 0;`
  | 8 => "A = A ^ 65535;"
  | 9 => `A = ${rx};`
  | 10 => setX("A")
  | 11 => `A = mem[${rx}];`
  | 12 => `mem[${rx}] = A;`
  | 13 => `A = ${imm->Int.bitwiseAnd(0xFFFF)->i2s};`
  | 14 => `A = mem[(${rx} + ${imm->i2s}) & 65535];`
  | 15 => `{ const c = ${rx} & 255; A = c >= 16 ? 0 : (A << c) & 65535; }`
  | 16 => `{ const c = ${rx}; A = c >= 16 ? 0 : A >>> c; }`
  | 17 => `EQ = A === ${rx} ? 1 : 0; GT = A > ${rx} ? 1 : 0;`
  | 18 => "EQ = A === 0 ? 1 : 0; GT = A !== 0 ? 1 : 0;"
  | 19 => jump(imm->i2s)
  | 20 => cond("EQ !== 0", imm)
  | 21 => cond("EQ === 0", imm)
  | 22 => cond("EQ === 0 && GT === 0", imm)
  | 23 => cond("GT !== 0", imm)
  | 24 => cond("GT === 0", imm)
  | 25 => cond("EQ !== 0 || GT !== 0", imm)
  | 26 => jump(rx)
  | 27 => `FP = SP; mem[SP] = mem[SP] + ${pc->i2s}; SP = (SP + 1) & 65535; ${jump(imm->i2s)}`
  | 28 => `SP = (SP - 1) & 65535; { const t = mem[SP]; mem[SP] = 0; ${jump("t")} }`
  | 29 => `mem[SP] = mem[SP] + ${rx}; SP = (SP + 1) & 65535;`
  | 30 => `SP = (SP - 1) & 65535; { const t = mem[SP]; mem[SP] = 0; ${setX("t")} }`
  | 31 => setX(`${rx} + 1`)
  | 32 => setX(`${rx} - 1`)
  | 33 => `out.push(${rx} & 255);`
  | 34 => setX("(readByte() << 8) | readByte()")
  | 35 => setX(`${rx} !== 0 ? 65535 : 0`)
  | _ => ""
  }
}

// Instructions control can arrive at other than by falling through.
let entryPoints = (prog: program) => {
  let n = prog.ops->Array.length
  let entries = Array.make(~length=n + 1, false)
  let mark = i =>
    if i >= 0 && i < n {
      entries->Array.setUnsafe(i, true)
    }
  mark(0)
  prog.ops->Array.forEachWithIndex((op, pc) => {
    // static jump and call targets resume at target + 1
    if op >= 19 && op <= 25 || op == 27 {
      mark(prog.imms->Array.getUnsafe(pc) + 1)
    }
    // return address of a call
    if op == 27 {
      mark(pc + 1)
    }
  })
  entries
}

let saveRegs = "m.r[0]=A;m.r[1]=B;m.r[2]=C;m.r[3]=D;m.r[4]=E;m.r[6]=FP;m.r[7]=SP;m.eq=EQ;m.gt=GT;"
let loadRegs = "let A=m.r[0],B=m.r[1],C=m.r[2],D=m.r[3],E=m.r[4],FP=m.r[6],SP=m.r[7],EQ=m.eq,GT=m.gt;"

let compileChunk = (prog: program, entries: array<bool>, start: int, end_: int) => {
  let body = []
  for pc in start to end_ - 1 {
    if entries->Array.getUnsafe(pc) {
      body->Array.push(`case ${pc->i2s}:`)
    }
    // Jumps within the chunk loop back into the switch; others leave it.
    let jump = target =>
      switch Int.fromString(target) {
      | Some(t) if t + 1 >= start && t + 1 < end_ =>
        `pc = ${(t + 1)->i2s}; continue loop;`
      | Some(t) => `pc = ${((t + 1)->Int.bitwiseAnd(0xFFFF))->i2s}; break loop;`
      | None => `pc = (${target} + 1) & 65535; break loop;`
      }
    body->Array.push(compileInstr(prog, pc, ~jump))
  }
  `(function(m, pc, mem, out, readByte) {
  ${loadRegs}
  loop: for (;;) {
    switch (pc) {
    default: break loop;
    ${body->Array.join("\n")}
    pc = ${end_->i2s}; break loop;
    }
  }
  ${saveRegs}
  return pc;
})`
}

let evalJs: string => 'a = %raw(`src => (0, eval)(src)`)

type chunkFn = (machine, int, array<int>, array<int>, unit => int) => int

let compile = (prog: program): array<chunkFn> => {
  let n = prog.ops->Array.length
  let entries = entryPoints(prog)
  let chunks = []
  let start = ref(0)
  while start.contents < n {
    // end chunks on an entry point so blocks are not split
    let end_ = ref(Math.Int.min(n, start.contents + chunkSize))
    while end_.contents < n && !(entries->Array.getUnsafe(end_.contents)) {
      end_ := end_.contents + 1
    }
    chunks->Array.push(evalJs(compileChunk(prog, entries, start.contents, end_.contents)))
    start := end_.contents
  }
  chunks
}

let run = (prog: program, ~input: array<int>=[]): machine => {
  let m = makeMachine(~input)
  let n = prog.ops->Array.length
  let entries = entryPoints(prog)
  let chunks = compile(prog)
  // chunk index of every instruction
  let chunkOf = Array.make(~length=n, 0)
  let k = ref(0)
  let start = ref(0)
  while start.contents < n {
    let end_ = ref(Math.Int.min(n, start.contents + chunkSize))
    while end_.contents < n && !(entries->Array.getUnsafe(end_.contents)) {
      end_ := end_.contents + 1
    }
    for i in start.contents to end_.contents - 1 {
      chunkOf->Array.setUnsafe(i, k.contents)
    }
    k := k.contents + 1
    start := end_.contents
  }
  let readByte = () => {
    let p = m.inputPos
    m.inputPos = p + 1
    m.input->Array.get(p)->Option.getOr(0)
  }
  let pc = ref(0)
  while pc.contents >= 0 && pc.contents < n {
    let p = pc.contents
    if entries->Array.getUnsafe(p) {
      let f = chunks->Array.getUnsafe(chunkOf->Array.getUnsafe(p))
      pc := f(m, p, m.mem, m.output, readByte)
    } else {
      pc := runFrom(prog, m, ~startPc=p, ~stopAt=entries)
    }
  }
  // like the VM, IP ends one past the last executed instruction
  m.r->Array.setUnsafe(rIP, pc.contents >= 0 ? pc.contents : m.r->Array.getUnsafe(rIP))
  m
}
