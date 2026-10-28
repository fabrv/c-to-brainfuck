// Fast reference interpreter for the custom assembly.
//
// It mirrors the semantics of the Brainfuck VM in VM2.res exactly (16-bit
// registers and memory words, unsigned flags, logical AND/OR/XOR, additive PUSH,
// zeroing POP, ...) but runs orders of magnitude faster, which makes it
// suitable for running compiled C test programs.
//
// Instructions the VM implements incorrectly (MOD) or with surprising side
// effects (CMP A, POP SP) are rejected, so code that runs here also runs on
// the VM.

open Assembler

// Opcodes
let opNop = 0
let opAdd = 1
let opSub = 2
let opMul = 3
let opDiv = 4
let opAnd = 5
let opOr = 6
let opXor = 7
let opNot = 8
let opMov = 9
let opSto = 10
let opLd = 11
let opSt = 12
let opLdi = 13
let opLdo = 14
let opShl = 15
let opShr = 16
let opCmp = 17
let opTst = 18
let opJmp = 19
let opJeq = 20
let opJne = 21
let opJlt = 22
let opJgt = 23
let opJle = 24
let opJge = 25
let opJmpr = 26
let opCall = 27
let opRet = 28
let opPush = 29
let opPop = 30
let opInc = 31
let opDec = 32
let opOut = 33
let opInp = 34
let opBool = 35

// Register indices
let rA = 0
let rIP = 5
let rFP = 6
let rSP = 7

let regIndex = (r: VM2.reg) =>
  switch r {
  | A => 0
  | B => 1
  | C => 2
  | D => 3
  | E => 4
  | IP => 5
  | FP => 6
  | SP => 7
  | _ => -1
  }

type program = {
  ops: array<int>,
  regs: array<int>,
  imms: array<int>,
}

let decode = (source: string): result<program, string> => {
  let lines = source->String.split("\n")
  let labels = buildLabelMap(lines)
  let ops = []
  let regs = []
  let imms = []
  let error = ref(None)

  lines->Array.forEachWithIndex((raw, i) => {
    let lineNo = i + 1
    if error.contents->Option.isNone {
      let emit = (op, reg, imm) => {
        ops->Array.push(op)
        regs->Array.push(reg)
        imms->Array.push(imm)
      }
      let fail = msg => error := Some(`Line ${lineNo->Int.toString}: ${msg}`)

      switch classifyLine(raw) {
      | Blank => ()
      | LabelDef(_) => emit(opNop, 0, 0)
      | Instruction(mnemonic, operands) =>
        let reg0 = () =>
          switch operands->Array.get(0) {
          | None => Error(`'${mnemonic}' requires an operand`)
          | Some(s) =>
            switch parseReg(s, lineNo) {
            | Ok(r) => Ok(regIndex(r))
            | Error(_) => Error(`unknown register '${s}'`)
            }
          }
        let imm0 = () =>
          switch operands->Array.get(0) {
          | None => Error(`'${mnemonic}' requires an operand`)
          | Some(s) =>
            switch resolveImmediate(s, labels, lineNo) {
            | Ok(v) => Ok(v)
            | Error(_) => Error(`invalid immediate or unresolved label '${s}'`)
            }
          }
        let withReg = op =>
          switch reg0() {
          | Ok(r) => emit(op, r, 0)
          | Error(e) => fail(e)
          }
        let withImm = op =>
          switch imm0() {
          | Ok(v) => emit(op, 0, v)
          | Error(e) => fail(e)
          }

        switch mnemonic {
        | "ADD" => withReg(opAdd)
        | "SUB" => withReg(opSub)
        | "MUL" => withReg(opMul)
        | "DIV" => withReg(opDiv)
        | "MOD" => fail("MOD is not supported (the VM's implementation is incorrect)")
        | "AND" => withReg(opAnd)
        | "OR" => withReg(opOr)
        | "XOR" => withReg(opXor)
        | "NOT" => emit(opNot, 0, 0)
        | "MOV" => withReg(opMov)
        | "STO" => withReg(opSto)
        | "LD" => withReg(opLd)
        | "ST" => withReg(opSt)
        | "LDI" => withImm(opLdi)
        | "LDO" =>
          switch (operands->Array.get(0), operands->Array.get(1)) {
          | (Some(r), Some(imm)) =>
            switch (parseReg(r, lineNo), resolveImmediate(imm, labels, lineNo)) {
            | (Ok(r), Ok(v)) => emit(opLdo, regIndex(r), v)
            | _ => fail(`bad operands for 'LDO'`)
            }
          | _ => fail(`bad operands for 'LDO'`)
          }
        | "SHL" => withReg(opShl)
        | "SHR" => withReg(opShr)
        | "CMP" =>
          switch reg0() {
          | Ok(0) => fail("CMP A is not supported (the VM does not clear flags for it)")
          | Ok(r) => emit(opCmp, r, 0)
          | Error(e) => fail(e)
          }
        | "TST" => emit(opTst, 0, 0)
        | "JMP" => withImm(opJmp)
        | "JEQ" => withImm(opJeq)
        | "JNE" => withImm(opJne)
        | "JLT" => withImm(opJlt)
        | "JGT" => withImm(opJgt)
        | "JLE" => withImm(opJle)
        | "JGE" => withImm(opJge)
        | "JMPR" => withReg(opJmpr)
        | "CALL" => withImm(opCall)
        | "RET" => emit(opRet, 0, 0)
        | "PUSH" => withReg(opPush)
        | "POP" =>
          switch reg0() {
          | Ok(7) => fail("POP SP is not supported")
          | Ok(r) => emit(opPop, r, 0)
          | Error(e) => fail(e)
          }
        | "INC" => withReg(opInc)
        | "DEC" => withReg(opDec)
        | "NOP" | "DEBUG" => emit(opNop, 0, 0)
        | "OUT" => withReg(opOut)
        | "INP" => withReg(opInp)
        | "BOOL" => withReg(opBool)
        | other => fail(`unknown mnemonic '${other}'`)
        }
      }
    }
  })

  switch error.contents {
  | Some(e) => Error(e)
  | None => Ok({ops, regs, imms})
  }
}

type machine = {
  r: array<int>, // A B C D E IP FP SP
  mem: array<int>,
  mutable eq: int,
  mutable gt: int,
  output: array<int>,
  input: array<int>,
  mutable inputPos: int,
}

let makeMemory: unit => array<int> = %raw(`() => new Uint16Array(65536)`)

let makeMachine = (~input: array<int>=[]) => {
  r: Array.make(~length=8, 0),
  mem: makeMemory(),
  eq: 0,
  gt: 0,
  output: [],
  input,
  inputPos: 0,
}

exception RuntimeError(string)

// Executes from `startPc` until the machine halts, or (when `stopAt` is given)
// until it reaches an instruction marked in `stopAt`. Returns the next pc.
let runFrom = (
  prog: program,
  m: machine,
  ~startPc: int,
  ~stopAt: option<array<bool>>=?,
  ~profile: option<array<int>>=?,
): int => {
  let {ops, regs, imms} = prog
  let n = ops->Array.length
  let {r, mem} = m
  let readByte = () => {
    let p = m.inputPos
    m.inputPos = p + 1
    m.input->Array.get(p)->Option.getOr(0)
  }

  let get = i => r->Array.getUnsafe(i)
  let set = (i, v) => r->Array.setUnsafe(i, v->Int.bitwiseAnd(0xFFFF))
  let getA = () => r->Array.getUnsafe(0)
  let setA = v => r->Array.setUnsafe(0, v->Int.bitwiseAnd(0xFFFF))
  let load = addr => mem->Array.getUnsafe(addr->Int.bitwiseAnd(0xFFFF))
  let store = (addr, v) => mem->Array.setUnsafe(addr->Int.bitwiseAnd(0xFFFF), v->Int.bitwiseAnd(0xFFFF))

  let ip = ref(startPc)
  let running = ref(true)
  while running.contents && ip.contents >= 0 && ip.contents < n {
    let pc = ip.contents
    switch profile {
    | Some(counts) => counts->Array.setUnsafe(pc, counts->Array.getUnsafe(pc) + 1)
    | None => ()
    }
    r->Array.setUnsafe(rIP, pc)
    let op = ops->Array.getUnsafe(pc)
    let x = regs->Array.getUnsafe(pc)
    let imm = imms->Array.getUnsafe(pc)
    // Like the VM, every instruction ends with IP += 1, so jumps (and any
    // write to IP) resume at target + 1; targets are label slots (no-ops).

    switch op {
    | 0 => {
      ()
      }
    | 1 => {
      setA(getA() + get(x))
      }
    | 2 => {
      setA(getA() - get(x))
      }
    | 3 => {
      // Split to keep the product within float precision.
      let a = getA()
      let b = get(x)
      setA((a * b->Int.bitwiseAnd(0xFF) + (a * b->Int.shiftRightUnsigned(8))->Int.bitwiseAnd(0xFF)->Int.shiftLeft(8))->Int.bitwiseAnd(0xFFFF))
      }
    | 4 => {
      if x == rA {
        setA(1)
      } else {
        let b = get(x)
        if b == 0 {
          throw(RuntimeError(`division by zero at instruction ${pc->Int.toString}`))
        }
        setA(getA() / b)
      }
      }
    | 5 => {
      setA(getA() != 0 && get(x) != 0 ? 1 : 0)
      }
    | 6 => {
      setA(getA() != 0 || get(x) != 0 ? 1 : 0)
      }
    | 7 => {
      setA((getA() != 0) != (get(x) != 0) ? 1 : 0)
      }
    | 8 => {
      setA(getA()->Int.bitwiseXor(0xFFFF))
      }
    | 9 => {
      setA(get(x))
      }
    | 10 => {
      set(x, getA())
      }
    | 11 => {
      setA(load(get(x)))
      }
    | 12 => {
      store(get(x), getA())
      }
    | 13 => {
      setA(imm)
      }
    | 14 => {
      setA(load(get(x) + imm))
      }
    | 15 => {
      let count = get(x)->Int.bitwiseAnd(0xFF)
      setA(count >= 16 ? 0 : getA()->Int.shiftLeft(count))
      }
    | 16 => {
      let count = get(x)
      setA(count >= 16 ? 0 : getA()->Int.shiftRightUnsigned(count))
      }
    | 17 => {
      let a = getA()
      let b = get(x)
      m.eq = a == b ? 1 : 0
      m.gt = a > b ? 1 : 0
      }
    | 18 => {
      let a = getA()
      m.eq = a == 0 ? 1 : 0
      m.gt = a != 0 ? 1 : 0
      }
    | 19 => {
      set(rIP, imm)
      }
    | 20 => {
      if m.eq != 0 {
        set(rIP, imm)
      }
      }
    | 21 => {
      if m.eq == 0 {
        set(rIP, imm)
      }
      }
    | 22 => {
      if m.eq == 0 && m.gt == 0 {
        set(rIP, imm)
      }
      }
    | 23 => {
      if m.gt != 0 {
        set(rIP, imm)
      }
      }
    | 24 => {
      if m.gt == 0 {
        set(rIP, imm)
      }
      }
    | 25 => {
      if m.eq != 0 || m.gt != 0 {
        set(rIP, imm)
      }
      }
    | 26 => {
      set(rIP, get(x))
      }
    | 27 => {
      let sp = get(rSP)
      set(rFP, sp)
      // The VM's push adds to the memory word rather than overwriting it.
      store(sp, load(sp) + pc)
      set(rSP, sp + 1)
      set(rIP, imm)
      }
    | 28 => {
      let sp = (get(rSP) - 1)->Int.bitwiseAnd(0xFFFF)
      let target = load(sp)
      store(sp, 0)
      set(rSP, sp)
      set(rIP, target)
      }
    | 29 => {
      let v = get(x)
      let sp = get(rSP)
      store(sp, load(sp) + v)
      set(rSP, sp + 1)
      }
    | 30 => {
      let sp = (get(rSP) - 1)->Int.bitwiseAnd(0xFFFF)
      let v = load(sp)
      store(sp, 0)
      set(rSP, sp)
      set(x, v)
      }
    | 31 => {
      set(x, get(x) + 1)
      }
    | 32 => {
      set(x, get(x) - 1)
      }
    | 33 => {
      m.output->Array.push(get(x)->Int.bitwiseAnd(0xFF))
      }
    | 34 => {
      let h = readByte()
      let l = readByte()
      set(x, h->Int.shiftLeft(8)->Int.bitwiseOr(l))
      }
    | 35 => {
      set(x, get(x) != 0 ? 0xFFFF : 0)
      }
    | _ => ()
    }

    let nextPc = (r->Array.getUnsafe(rIP) + 1)->Int.bitwiseAnd(0xFFFF)
    ip := nextPc
    switch stopAt {
    | Some(entries) if nextPc < n && entries->Array.getUnsafe(nextPc) => running := false
    | _ => ()
    }
  }
  if !running.contents {
    ip.contents
  } else {
    r->Array.setUnsafe(rIP, ip.contents->Int.bitwiseAnd(0xFFFF))
    -1
  }
}

let run = (prog: program, ~input: array<int>=[], ~profile: option<array<int>>=?): machine => {
  let m = makeMachine(~input)
  runFrom(prog, m, ~startPc=0, ~profile?)->ignore
  m
}

let dump = (m: machine) => {
  let names = ["A", "B", "C", "D", "E", "IP", "FP", "SP"]
  let regs =
    names
    ->Array.mapWithIndex((name, i) => `${name}=${m.r->Array.getUnsafe(i)->Int.toString} `)
    ->Array.join("")
  let lines = [`${regs}EQ=${m.eq->Int.toString} GT=${m.gt->Int.toString}`]
  m.mem->Array.forEachWithIndex((w, k) => {
    if w != 0 {
      lines->Array.push(`m[${k->Int.toString}]=${w->Int.toString}`)
    }
  })
  lines->Array.join("\n")
}
