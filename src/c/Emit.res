// TACKY -> custom assembly.
//
// Memory model: every VM memory word holds one C byte (0..255), so C objects
// are laid out exactly as on x86-64 (int = 4 bytes, long/pointers = 8 bytes,
// only the low 16 bits of a pointer are meaningful).
//
// Registers: A accumulator, B/C/E temporaries, D destination pointer,
// FP frame pointer, SP stack pointer.
//
// Frame layout (the stack grows upwards):
//   FP - argBytes - 1         caller's saved FP
//   FP - argBytes .. FP - 1   arguments
//   FP                        return address (written by CALL)
//   FP + 1 .. FP + F          locals and temporaries
//   SP = FP + F + 1
//
// The VM's CALL/PUSH *add* the return address to mem[SP], so mem[SP] is
// cleared before every CALL.
open Ast
open Tacky
module T = TypeCheck

// ---------- static memory layout ----------

// Alignment of a variable (x86-64 rules: arrays of 16+ bytes are 16-aligned).
let varAlign = t =>
  switch t {
  | Array(_) if T.size(t) >= 16 => 16
  | t => T.alignment(t)
  }
let alignUp = (n, a) => (n + a - 1) / a * a

// Offsets of arguments within the argument area, and its padded size. Every
// frame pointer is 16-byte aligned, and the argument area ends at the
// callee's FP, so aligned offsets give aligned addresses.
let argLayout = (types: array<Ast.ctype>) => {
  let offsets = []
  let pos = ref(0)
  types->Array.forEach(t => {
    pos := alignUp(pos.contents, varAlign(t))
    offsets->Array.push(pos.contents)
    pos := pos.contents + T.size(t)
  })
  (offsets, alignUp(pos.contents, 16))
}

let scratchX = 16
let scratchY = 24
let scratchZ = 32
let scratchR = 40 // division remainder
let scratchCount = 48
let scratchSign = 49
let scratchSign2 = 50
let retBuf = 64
let retBufSize = 512
let staticBase = retBuf + retBufSize

type loc = Frame(int) | Abs(int) | Imm(array<int>)

let shift = (l, k) =>
  switch l {
  | Frame(o) => Frame(o + k)
  | Abs(a) => Abs(a + k)
  | Imm(bs) => Imm(bs->Array.sliceToEnd(~start=k))
  }

let bigToBytes = (v: bigint, n) => {
  let v = BigInt.asUintN(~width=n * 8, v)
  Array.fromInitializer(~length=n, i =>
    v->BigInt.shiftRight(BigInt.fromInt(i * 8))->BigInt.bitwiseAnd(255n)->BigInt.toInt
  )
}

let doubleBits: float => bigint = %raw(`f => {
  const b = new DataView(new ArrayBuffer(8)); b.setFloat64(0, f, true); return b.getBigUint64(0, true);
}`)

let constBytes = c =>
  switch c {
  | CInt(v) | CUInt(v) => bigToBytes(v, 4)
  | CLong(v) | CULong(v) => bigToBytes(v, 8)
  | CChar(v) | CUChar(v) => bigToBytes(v, 1)
  | CDouble(f) => bigToBytes(doubleBits(f), 8)
  }

let staticInitBytes = (inits: array<T.staticInit>, addressOf: string => int) =>
  inits->Array.flatMap(i =>
    switch i {
    | IntInit(n, v) => bigToBytes(v, n)
    | DoubleInit(f) => bigToBytes(doubleBits(f), 8)
    | ZeroInit(n) => Array.make(~length=n, 0)
    | StringInit(bytes, nul) => nul ? bytes->Array.concat([0]) : bytes
    | PointerInit(name) => bigToBytes(BigInt.fromInt(addressOf(name)), 8)
    }
  )

// ---------- emission state ----------

type state = {
  out: array<string>,
  mutable frameSize: int,
  mutable locals: Dict.t<int>,
  statics: Dict.t<int>,
  usedRoutines: Dict.t<bool>,
  mutable labelCount: int,
}

let st = {
  out: [],
  frameSize: 0,
  locals: Dict.make(),
  statics: Dict.make(),
  usedRoutines: Dict.make(),
  labelCount: 0,
}

let ins = s => st.out->Array.push("  " ++ s)
let lbl = l => st.out->Array.push(l ++ ":")
let i2s = Int.toString
let newLabel = () => {
  st.labelCount = st.labelCount + 1
  `.L${st.labelCount->i2s}`
}

let sizeOfValue = v => T.size(typeOfValue(v))

let locOf = v =>
  switch v {
  | Const(c) => Imm(constBytes(c))
  | Var(name) =>
    switch st.locals->Dict.get(name) {
    | Some(o) => Frame(o)
    | None =>
      switch st.statics->Dict.get(name) {
      | Some(a) => Abs(a)
      | None => fail(`no storage for ${name}`)
      }
    }
  }

let locOfName = name => locOf(Var(name))

// A = byte i of loc
let loadByte = (l, i) =>
  switch l {
  | Frame(o) => ins(`LDO FP, ${(o + i)->i2s}`)
  | Abs(a) =>
    ins(`LDI ${(a + i)->i2s}`)
    ins("LD A")
  | Imm(bs) => ins(`LDI ${bs->Array.get(i)->Option.getOr(0)->i2s}`)
  }

// reg = address of loc (clobbers A)
let addrTo = (l, reg) =>
  switch l {
  | Frame(o) =>
    ins(`LDI ${o->i2s}`)
    ins("ADD FP")
    ins(`STO ${reg}`)
  | Abs(a) =>
    ins(`LDI ${a->i2s}`)
    ins(`STO ${reg}`)
  | Imm(_) => fail("address of immediate")
  }

let setDst = l => addrTo(l, "D")
let storeNext = () => {
  ins("ST D")
  ins("INC D")
}

// Copies C bytes from address B to address D (advancing both).
let copyLoop = () => {
  let top = newLabel()
  let end = newLabel()
  lbl(top)
  ins("MOV C")
  ins("TST")
  ins(`JEQ ${end}`)
  ins("LD B")
  ins("ST D")
  ins("INC B")
  ins("INC D")
  ins("DEC C")
  ins(`JMP ${top}`)
  lbl(end)
}

// Copies n bytes from src to the address in D (advancing D).
let copyToD = (src, n) =>
  switch src {
  | Imm(_) =>
    for i in 0 to n - 1 {
      loadByte(src, i)
      storeNext()
    }
  | _ if n <= 16 =>
    for i in 0 to n - 1 {
      loadByte(src, i)
      storeNext()
    }
  | _ =>
    addrTo(src, "B")
    ins(`LDI ${n->i2s}`)
    ins("STO C")
    copyLoop()
  }

let copyBytes = (src, dst, n) => {
  setDst(dst)
  copyToD(src, n)
}

// A = low 16 bits of the value at loc (clobbers C, E)
let load16 = l => {
  loadByte(l, 1)
  ins("STO C")
  ins("LDI 8")
  ins("STO E")
  ins("MOV C")
  ins("SHL E")
  ins("STO C")
  loadByte(l, 0)
  ins("ADD C")
}

// stores A as an 8-byte value at loc (clobbers C, D, E)
let store16 = l => {
  ins("STO C")
  setDst(l)
  ins("LDI 8")
  ins("STO E")
  ins("MOV C")
  ins("SHL E")
  ins("SHR E")
  storeNext()
  ins("MOV C")
  ins("SHR E")
  storeNext()
  ins("LDI 0")
  for _ in 1 to 6 {
    storeNext()
  }
}

let fillD = (value, n) =>
  if n > 0 {
    ins(`LDI ${value->i2s}`)
    for _ in 1 to n {
      storeNext()
    }
  }

// ---------- arithmetic helpers ----------

// D = dst; computes a + b (or a - b) over n bytes, byte by byte with carry.
let addSub = (a, b, dst, n, ~sub) => {
  ins("LDI 8")
  ins("STO E")
  ins(sub ? "LDI 1" : "LDI 0")
  ins("STO C")
  setDst(dst)
  for i in 0 to n - 1 {
    switch (b, sub) {
    | (Imm(bs), true) =>
      ins(`LDI ${(255 - bs->Array.get(i)->Option.getOr(0))->i2s}`)
      ins("STO B")
    | (_, true) =>
      loadByte(b, i)
      ins("STO B")
      ins("LDI 255")
      ins("SUB B")
      ins("STO B")
    | (_, false) =>
      loadByte(b, i)
      ins("STO B")
    }
    loadByte(a, i)
    ins("ADD B")
    ins("ADD C")
    if i < n - 1 {
      ins("STO B")
      ins("SHR E")
      ins("STO C")
      ins("MOV B")
    }
    ins("SHL E")
    ins("SHR E")
    storeNext()
  }
}

// Compares a and b (n bytes) from the most significant byte down. Jumps to
// `decided` with the flags of the first differing byte, or falls through when
// all bytes are equal. Requires E = 8 when signed.
let compareBytes = (a, b, n, ~signed, decided) =>
  for i in n - 1 downto 0 {
    loadByte(b, i)
    ins("STO B")
    if signed && i == n - 1 {
      // flip the sign bit: (x + 128) mod 256
      ins("LDI 128")
      ins("ADD B")
      ins("SHL E")
      ins("SHR E")
      ins("STO B")
    }
    loadByte(a, i)
    if signed && i == n - 1 {
      ins("STO C")
      ins("LDI 128")
      ins("ADD C")
      ins("SHL E")
      ins("SHR E")
    }
    ins("CMP B")
    ins(`JNE ${decided}`)
  }

// Branches to `target` when v is (non)zero. Doubles ignore the sign bit.
let testValue = (v, ~ifZero, target) => {
  let n = sizeOfValue(v)
  let l = locOf(v)
  let isDouble = typeOfValue(v) == Double
  let skip = newLabel()
  for i in 0 to n - 1 {
    loadByte(l, i)
    if isDouble && i == n - 1 {
      ins("STO B")
      ins("LDI 9")
      ins("STO E")
      ins("MOV B")
      ins("SHL E")
    }
    ins("TST")
    ins(`JNE ${ifZero ? skip : target}`)
  }
  if ifZero {
    ins(`JMP ${target}`)
    lbl(skip)
  }
}

let restoreFpAfterRoutine = () => {
  ins(`LDI ${(st.frameSize + 1)->i2s}`)
  ins("STO B")
  ins("MOV SP")
  ins("SUB B")
  ins("STO FP")
}

let callRoutine = name => {
  st.usedRoutines->Dict.set(name, true)
  ins("LDI 0")
  ins("ST SP")
  ins(`CALL ${name}`)
  restoreFpAfterRoutine()
}

// ---------- shifts and bitwise operations with constants ----------

// Saves the sign fill byte of the n-byte value at src (0 or 255) in scratchSign.
let saveSignFill = (src, n) => {
  let pos = newLabel()
  loadByte(src, n - 1)
  ins("STO B")
  ins("LDI 127")
  ins("CMP B")
  ins("LDI 0")
  ins(`JGE ${pos}`)
  ins("LDI 255")
  lbl(pos)
  ins("STO B")
  ins(`LDI ${scratchSign->i2s}`)
  ins("STO D")
  ins("MOV B")
  ins("ST D")
}

// dst = src shifted by q bytes and r bits (n bytes). r is a constant, or
// None when it is already in register C. A left shift writes from the top
// byte down and a right shift from the bottom up, so dst may alias src.
// Each output byte comes from the 16-bit window hi:lo of two input bytes;
// the 16-bit wraparound discards the bits that are shifted out.
// For arithmetic right shifts the fill byte must be in scratchSign.
let bitShift = (src, dst, n, q, r: option<int>, ~left, ~arith) => {
  let byteAt = j =>
    if j >= 0 && j < n {
      loadByte(src, j)
    } else if j >= n && arith && !left {
      loadByte(Abs(scratchSign), 0)
    } else {
      ins("LDI 0")
    }
  ins("LDI 8")
  ins("STO E")
  switch r {
  | Some(r) if r != 0 =>
    ins(`LDI ${r->i2s}`)
    ins("STO C")
  | _ => ()
  }
  let wholeBytes = r == Some(0)
  if left {
    setDst(shift(dst, n - 1))
    for i in n - 1 downto 0 {
      if wholeBytes {
        byteAt(i - q)
      } else {
        // ((src[i-q] * 256 + src[i-q-1]) << r) >> 8
        byteAt(i - q)
        ins("SHL E")
        ins("STO B")
        byteAt(i - q - 1)
        ins("ADD B")
        ins("SHL C")
        ins("SHR E")
      }
      ins("ST D")
      ins("DEC D")
    }
  } else {
    setDst(dst)
    for i in 0 to n - 1 {
      if wholeBytes {
        byteAt(i + q)
      } else {
        // ((src[i+q+1] * 256 + src[i+q]) >> r) & 255
        byteAt(i + q + 1)
        ins("SHL E")
        ins("STO B")
        byteAt(i + q)
        ins("ADD B")
        ins("SHR C")
        ins("SHL E")
        ins("SHR E")
      }
      storeNext()
    }
  }
}

let shiftConst = (src, dst, n, k, ~left, ~arith) => {
  if arith && !left {
    saveSignFill(src, n)
  }
  bitShift(src, dst, n, k / 8, Some(mod(k, 8)), ~left, ~arith)
}

let lowMasks = [1, 3, 7, 15, 31, 63, 127]
let highMasks = [128, 192, 224, 240, 248, 252, 254]

// For x & c, x | c, x ^ c with a constant c whose bytes are all simple
// (0 or 255; for AND also a low mask 2^m - 1 or a high mask 256 - 2^m; for
// XOR also 128), returns (x, bytes of c).
let bitwiseConstInline = (op, a, b) => {
  let simple = bytes =>
    bytes->Array.every(v =>
      v == 0 ||
      v == 255 ||
      op == TBitAnd && (lowMasks->Array.includes(v) || highMasks->Array.includes(v)) ||
      op == TBitXor && v == 128
    )
  switch (a, b) {
  | (x, Const(c)) | (Const(c), x) if simple(constBytes(c)) => Some((x, constBytes(c)))
  | _ => None
  }
}

let bitwiseConst = (op, x, bytes: array<int>, dst) => {
  setDst(dst)
  bytes->Array.forEachWithIndex((c, i) => {
    switch (op, c) {
    | (TBitAnd, 0) => ins("LDI 0")
    | (TBitOr, 255) => ins("LDI 255")
    | (TBitAnd, 255) | (TBitOr, 0) | (TBitXor, 0) => loadByte(x, i)
    | (TBitXor, 128) =>
      // flipping the top bit is adding 128 modulo 256
      ins("LDI 8")
      ins("STO E")
      loadByte(x, i)
      ins("STO B")
      ins("LDI 128")
      ins("ADD B")
      ins("SHL E")
      ins("SHR E")
    | (TBitXor, _) =>
      loadByte(x, i)
      ins("STO B")
      ins("LDI 255")
      ins("SUB B")
    | (TBitAnd, c) if highMasks->Array.includes(c) =>
      // AND with 256 - 2^m clears the low m bits
      let m = Math.Int.floor(Math.log2(Int.toFloat(256 - c)))
      ins(`LDI ${m->i2s}`)
      ins("STO E")
      loadByte(x, i)
      ins("SHR E")
      ins("SHL E")
    | _ =>
      // AND with 2^m - 1 keeps the low m bits
      let m = Math.Int.floor(Math.log2(Int.toFloat(c + 1)))
      ins(`LDI ${(16 - m)->i2s}`)
      ins("STO E")
      loadByte(x, i)
      ins("SHL E")
      ins("SHR E")
    }
    storeNext()
  })
}

// ---------- instructions ----------

let emitInstr = (i: instr) =>
  switch i {
  | Return(v) =>
    switch v {
    | Some(v) =>
      let n = sizeOfValue(v)
      if n > retBufSize {
        fail("return value too large")
      }
      copyBytes(locOf(v), Abs(retBuf), n)
    | None => ()
    }
    ins("MOV FP")
    ins("INC A")
    ins("STO SP")
    ins("RET")
  | Copy(src, dst) => copyBytes(locOf(src), locOf(dst), sizeOfValue(dst))
  | Truncate(src, dst) => copyBytes(locOf(src), locOf(dst), sizeOfValue(dst))
  | ZeroExtend(src, dst) =>
    let m = sizeOfValue(src)
    copyBytes(locOf(src), locOf(dst), m)
    fillD(0, sizeOfValue(dst) - m)
  | SignExtend(src, dst) =>
    let m = sizeOfValue(src)
    let s = locOf(src)
    copyBytes(s, locOf(dst), m)
    let pos = newLabel()
    loadByte(s, m - 1)
    ins("STO B")
    ins("LDI 127")
    ins("CMP B")
    ins("LDI 0")
    ins(`JGE ${pos}`)
    ins("LDI 255")
    lbl(pos)
    for _ in 1 to sizeOfValue(dst) - m {
      storeNext()
    }
  | GetAddress(src, dst) =>
    switch locOf(src) {
    | Frame(o) =>
      ins(`LDI ${o->i2s}`)
      ins("ADD FP")
    | Abs(a) => ins(`LDI ${a->i2s}`)
    | Imm(_) => fail("address of constant")
    }
    store16(locOf(dst))
  | Load(ptr, dst) =>
    let n = sizeOfValue(dst)
    load16(locOf(ptr))
    ins("STO B")
    setDst(locOf(dst))
    if n <= 16 {
      for i in 0 to n - 1 {
        ins(`LDO B, ${i->i2s}`)
        storeNext()
      }
    } else {
      ins(`LDI ${n->i2s}`)
      ins("STO C")
      copyLoop()
    }
  | Store(src, ptr) =>
    load16(locOf(ptr))
    ins("STO D")
    copyToD(locOf(src), sizeOfValue(src))
  | AddPtr(ptr, index, scale, dst) =>
    switch index {
    | Const(c) =>
      let k = switch c {
      | CInt(v) | CLong(v) | CUInt(v) | CULong(v) | CChar(v) | CUChar(v) => v
      | CDouble(_) => 0n
      }
      let off = BigInt.asUintN(~width=16, k * BigInt.fromInt(scale))->BigInt.toInt
      load16(locOf(ptr))
      if off != 0 {
        ins("STO B")
        ins(`LDI ${off->i2s}`)
        ins("ADD B")
      }
    | _ =>
      load16(locOf(index))
      if scale != 1 {
        ins("STO B")
        ins(`LDI ${scale->i2s}`)
        ins("MUL B")
      }
      ins("STO B")
      load16(locOf(ptr))
      ins("ADD B")
    }
    store16(locOf(dst))
  | CopyToOffset(src, name, off) =>
    copyBytes(locOf(src), locOfName(name)->shift(off), sizeOfValue(src))
  | CopyFromOffset(name, off, dst) =>
    copyBytes(locOfName(name)->shift(off), locOf(dst), sizeOfValue(dst))
  | Jump(l) => ins(`JMP ${l}`)
  | Label(l) => lbl(l)
  | JumpIfZero(v, l) => testValue(v, ~ifZero=true, l)
  | JumpIfNotZero(v, l) => testValue(v, ~ifZero=false, l)
  | Unary(TNot, src, dst) =>
    setDst(locOf(dst))
    let nonzero = newLabel()
    let store = newLabel()
    testValue(src, ~ifZero=false, nonzero)
    ins("LDI 1")
    ins(`JMP ${store}`)
    lbl(nonzero)
    ins("LDI 0")
    lbl(store)
    storeNext()
    fillD(0, 3)
  | Unary(TComplement, src, dst) =>
    let s = locOf(src)
    setDst(locOf(dst))
    for i in 0 to sizeOfValue(dst) - 1 {
      loadByte(s, i)
      ins("STO B")
      ins("LDI 255")
      ins("SUB B")
      storeNext()
    }
  | Unary(TNegate, src, dst) =>
    let n = sizeOfValue(dst)
    addSub(Imm(Array.make(~length=n, 0)), locOf(src), locOf(dst), n, ~sub=true)
  | Binary((TAdd | TSub) as op, a, b, dst) =>
    addSub(locOf(a), locOf(b), locOf(dst), sizeOfValue(dst), ~sub=op == TSub)
  | Binary((TEq | TNe | TLt | TLe | TGt | TGe) as op, a, b, dst) =>
    let t = typeOfValue(a)
    let n = T.size(t)
    let signed = T.isSigned(t)
    let decided = newLabel()
    let isTrue = newLabel()
    let store = newLabel()
    setDst(locOf(dst))
    if signed {
      ins("LDI 8")
      ins("STO E")
    }
    compareBytes(locOf(a), locOf(b), n, ~signed, decided)
    let equalResult = op == TEq || op == TLe || op == TGe
    ins(`LDI ${equalResult ? "1" : "0"}`)
    ins(`JMP ${store}`)
    lbl(decided)
    switch op {
    | TEq => ()
    | TNe => ins(`JMP ${isTrue}`)
    | TLt => ins(`JLT ${isTrue}`)
    | TLe => ins(`JLE ${isTrue}`)
    | TGt => ins(`JGT ${isTrue}`)
    | _ => ins(`JGE ${isTrue}`)
    }
    ins("LDI 0")
    ins(`JMP ${store}`)
    lbl(isTrue)
    ins("LDI 1")
    lbl(store)
    storeNext()
    fillD(0, 3)
  | Binary((TShl | TShr) as op, a, Const(c), dst) =>
    let k = constBytes(c)->Array.getUnsafe(0)
    let t = typeOfValue(a)
    shiftConst(locOf(a), locOf(dst), T.size(t), k, ~left=op == TShl, ~arith=T.isSigned(t))
  | Binary((TBitAnd | TBitOr | TBitXor) as op, a, b, dst)
    if bitwiseConstInline(op, a, b)->Option.isSome =>
    let (x, bytes) = bitwiseConstInline(op, a, b)->Option.getOrThrow
    bitwiseConst(op, locOf(x), bytes, locOf(dst))
  | Binary(op, a, b, dst) =>
    let t = typeOfValue(a)
    let n = T.size(t)
    let signed = T.isSigned(t)
    let name = switch op {
    | TMul => "mul"
    | TDiv => signed ? "sdiv" : "udiv"
    | TMod => signed ? "smod" : "umod"
    | TBitAnd => "and"
    | TBitOr => "or"
    | TBitXor => "xor"
    | TShl => "shl"
    | TShr => signed ? "sar" : "shr"
    | _ => fail("unreachable")
    }
    copyBytes(locOf(a), Abs(scratchX), n)
    copyBytes(locOf(b), Abs(scratchY), sizeOfValue(b))
    callRoutine(`__rt_${name}${n->i2s}`)
    copyBytes(Abs(scratchZ), locOf(dst), n)
  | FunCall("__putc", [v], _) =>
    loadByte(locOf(v), 0)
    ins("OUT A")
  | FunCall("__halt", [v], _) =>
    loadByte(locOf(v), 0)
    ins("JMP _end")
  | FunCall(name, args, dst) =>
    let (offsets, argBytes) = argLayout(args->Array.map(typeOfValue))
    let f = st.frameSize
    // save our FP just above the frame, then lay out the arguments so that
    // they end at a 16-byte aligned address (the callee's FP)
    let pad = alignUp(f + 2 + argBytes, 16) - (f + 2 + argBytes)
    let base = f + 2 + pad
    ins(`LDI ${(base - 1)->i2s}`)
    ins("ADD FP")
    ins("STO D")
    ins("MOV FP")
    storeNext()
    let pos = ref(0)
    args->Array.forEachWithIndex((a, k) => {
      let off = offsets->Array.getUnsafe(k)
      for _ in 1 to off - pos.contents {
        ins("INC D")
      }
      copyToD(locOf(a), sizeOfValue(a))
      pos := off + sizeOfValue(a)
    })
    ins(`LDI ${(base + argBytes)->i2s}`)
    ins("ADD FP")
    ins("STO SP")
    ins("LDI 0")
    ins("ST SP")
    ins(`CALL ${name}`)
    // FP now points at the callee's frame; recover ours
    ins(`LDO FP, ${(-(argBytes + 1))->i2s}`)
    ins("STO FP")
    ins(`LDI ${(f + 1)->i2s}`)
    ins("ADD FP")
    ins("STO SP")
    switch dst {
    | Some(d) => copyBytes(Abs(retBuf), locOf(d), sizeOfValue(d))
    | None => ()
    }
  }

// Compare and branch on the result directly instead of materializing it.
let emitCompareBranch = (op, a, b, ~jumpIf, target) => {
  let t = typeOfValue(a)
  let signed = T.isSigned(t)
  let decided = newLabel()
  let skip = newLabel()
  if signed {
    ins("LDI 8")
    ins("STO E")
  }
  compareBytes(locOf(a), locOf(b), T.size(t), ~signed, decided)
  let equalResult = op == TEq || op == TLe || op == TGe
  ins(`JMP ${equalResult == jumpIf ? target : skip}`)
  lbl(decided)
  let cond = switch op {
  | TLt => Some("JLT")
  | TLe => Some("JLE")
  | TGt => Some("JGT")
  | TGe => Some("JGE")
  | _ => None
  }
  switch (op, jumpIf, cond) {
  | (TEq, true, _) | (TNe, false, _) => ()
  | (TEq, false, _) | (TNe, true, _) => ins(`JMP ${target}`)
  | (_, true, Some(j)) => ins(`${j} ${target}`)
  | (_, false, Some(j)) =>
    ins(`${j} ${skip}`)
    ins(`JMP ${target}`)
  | _ => ()
  }
  lbl(skip)
}

// ---------- runtime routines (generated) ----------
// They operate on the static scratch buffers X, Y -> Z, never touch FP-based
// memory and never CALL, so a plain CALL/RET is enough to invoke them.

let rLoad = addr => {
  ins(`LDI ${addr->i2s}`)
  ins("LD A")
}
let rStore = (addr, reg) => {
  // mem[addr] = reg (clobbers A, D)
  ins(`LDI ${addr->i2s}`)
  ins("STO D")
  ins(`MOV ${reg}`)
  ins("ST D")
}

// Shift the n-byte buffer at base left by one bit; carry in/out in C.
// Requires E = 8.
let shiftLeft1 = (base, n) =>
  for i in 0 to n - 1 {
    ins(`LDI ${(base + i)->i2s}`)
    ins("STO D")
    ins("LD D")
    ins("STO B")
    ins("ADD B")
    ins("ADD C")
    ins("STO B")
    ins("SHR E")
    ins("STO C")
    ins("MOV B")
    ins("SHL E")
    ins("SHR E")
    ins("ST D")
  }

// Shift the n-byte buffer at base right by one bit; C holds the incoming
// carry as 0 or 256. Clobbers E.
let shiftRight1 = (base, n) =>
  for i in n - 1 downto 0 {
    ins("LDI 1")
    ins("STO E")
    ins(`LDI ${(base + i)->i2s}`)
    ins("STO D")
    ins("LD D")
    ins("ADD C")
    ins("STO B")
    ins("SHR E")
    ins("ST D")
    ins("STO C")
    ins("MOV B")
    ins("SUB C")
    ins("SUB C")
    ins("STO C")
    ins("LDI 256")
    ins("MUL C")
    ins("STO C")
  }

// Two's complement negation of the n-byte buffer at base, in place.
let negateInPlace = (base, n) => {
  ins("LDI 8")
  ins("STO E")
  ins("LDI 1")
  ins("STO C")
  for i in 0 to n - 1 {
    ins(`LDI ${(base + i)->i2s}`)
    ins("STO D")
    ins("LD D")
    ins("STO B")
    ins("LDI 255")
    ins("SUB B")
    ins("ADD C")
    ins("STO B")
    ins("SHR E")
    ins("STO C")
    ins("MOV B")
    ins("SHL E")
    ins("SHR E")
    ins("ST D")
  }
}

let copyAbs = (src, dst, n) =>
  for i in 0 to n - 1 {
    rLoad(src + i)
    ins("STO B")
    rStore(dst + i, "B")
  }

// Sets mem[addr] = 1 if the n-byte value at base is negative, else 0.
let signOf = (base, n, addr) => {
  let neg = newLabel()
  let done = newLabel()
  rLoad(base + n - 1)
  ins("STO B")
  ins("LDI 127")
  ins("CMP B")
  ins(`JLT ${neg}`)
  ins("LDI 0")
  ins(`JMP ${done}`)
  lbl(neg)
  ins("LDI 1")
  lbl(done)
  ins("STO B")
  rStore(addr, "B")
}

// Unsigned division of X by Y: quotient left in X, remainder in R.
let udivCore = n => {
  for i in 0 to n - 1 {
    ins("LDI 0")
    ins("STO B")
    rStore(scratchR + i, "B")
  }
  ins(`LDI ${(n * 8)->i2s}`)
  ins("STO B")
  rStore(scratchCount, "B")
  let top = newLabel()
  let noSub = newLabel()
  let doSub = newLabel()
  let decided = newLabel()
  lbl(top)
  ins("LDI 8")
  ins("STO E")
  ins("LDI 0")
  ins("STO C")
  shiftLeft1(scratchX, n)
  shiftLeft1(scratchR, n)
  // R >= Y ?
  for i in n - 1 downto 0 {
    rLoad(scratchY + i)
    ins("STO B")
    rLoad(scratchR + i)
    ins("CMP B")
    ins(`JNE ${decided}`)
  }
  ins(`JMP ${doSub}`)
  lbl(decided)
  ins(`JLT ${noSub}`)
  lbl(doSub)
  // R -= Y
  ins("LDI 1")
  ins("STO C")
  for i in 0 to n - 1 {
    rLoad(scratchY + i)
    ins("STO B")
    ins("LDI 255")
    ins("SUB B")
    ins("STO B")
    ins(`LDI ${(scratchR + i)->i2s}`)
    ins("STO D")
    ins("LD D")
    ins("ADD B")
    ins("ADD C")
    ins("STO B")
    ins("SHR E")
    ins("STO C")
    ins("MOV B")
    ins("SHL E")
    ins("SHR E")
    ins("ST D")
  }
  ins(`LDI ${scratchX->i2s}`)
  ins("STO D")
  ins("LD D")
  ins("INC A")
  ins("ST D")
  lbl(noSub)
  ins(`LDI ${scratchCount->i2s}`)
  ins("STO D")
  ins("LD D")
  ins("STO B")
  ins("DEC B")
  ins("MOV B")
  ins("ST D")
  ins("TST")
  ins(`JNE ${top}`)
}

let negateIfFlag = (flagAddr, base, n) => {
  let skip = newLabel()
  rLoad(flagAddr)
  ins("TST")
  ins(`JEQ ${skip}`)
  negateInPlace(base, n)
  lbl(skip)
}

// AND of bytes: B = x, C = y -> D = x & y (clobbers A, B, C, E)
let andByte = () => {
  ins("LDI 0")
  ins("STO D")
  for k in 7 downto 0 {
    let w = 1->Int.shiftLeft(k)
    let noX = newLabel()
    let done = newLabel()
    ins(`LDI ${(w - 1)->i2s}`)
    ins("STO E")
    ins("MOV B")
    ins("CMP E")
    ins(`JLE ${noX}`)
    ins("SUB E")
    ins("DEC A")
    ins("STO B")
    ins("MOV C")
    ins("CMP E")
    ins(`JLE ${done}`)
    ins("SUB E")
    ins("DEC A")
    ins("STO C")
    ins("MOV D")
    ins("ADD E")
    ins("INC A")
    ins("STO D")
    ins(`JMP ${done}`)
    lbl(noX)
    ins("MOV C")
    ins("CMP E")
    ins(`JLE ${done}`)
    ins("SUB E")
    ins("DEC A")
    ins("STO C")
    lbl(done)
  }
}

let bitwise = (op, n) =>
  for i in 0 to n - 1 {
    rLoad(scratchX + i)
    ins("STO B")
    rLoad(scratchY + i)
    ins("STO C")
    andByte()
    // D = x & y; or = x + y - and, xor = x + y - 2 * and
    ins("MOV D")
    ins("STO E")
    switch op {
    | "and" => ()
    | _ =>
      rLoad(scratchX + i)
      ins("STO B")
      rLoad(scratchY + i)
      ins("ADD B")
      ins("SUB E")
      if op == "xor" {
        ins("SUB E")
      }
      ins("STO E")
    }
    rStore(scratchZ + i, "E")
  }

let mulRoutine = n => {
  ins("LDI 8")
  ins("STO E")
  ins("LDI 0")
  ins("STO C")
  for k in 0 to n - 1 {
    // low bytes of products x_i * y_j with i + j = k, high bytes with i + j = k - 1
    for i in 0 to k {
      rLoad(scratchX + i)
      ins("STO B")
      rLoad(scratchY + k - i)
      ins("MUL B")
      ins("SHL E")
      ins("SHR E")
      ins("ADD C")
      ins("STO C")
    }
    for i in 0 to k - 1 {
      rLoad(scratchX + i)
      ins("STO B")
      rLoad(scratchY + k - 1 - i)
      ins("MUL B")
      ins("SHR E")
      ins("ADD C")
      ins("STO C")
    }
    ins(`LDI ${(scratchZ + k)->i2s}`)
    ins("STO D")
    ins("MOV C")
    ins("SHL E")
    ins("SHR E")
    ins("ST D")
    ins("MOV C")
    ins("SHR E")
    ins("STO C")
  }
}

// Z = X shifted by the count in Y (low byte): whole bytes first, in place,
// then a single pass for the remaining 0..7 bits.
let shiftRoutine = (kind, n) => {
  let left = kind == "shl"
  let arith = kind == "sar"
  if arith {
    saveSignFill(Abs(scratchX), n)
  }
  // scratchCount = count / 8, scratchSign2 = count % 8
  ins("LDI 3")
  ins("STO E")
  rLoad(scratchY)
  ins("STO C")
  ins("SHR E")
  ins("STO B")
  rStore(scratchCount, "B")
  ins("LDI 8")
  ins("MUL B")
  ins("STO B")
  ins("MOV C")
  ins("SUB B")
  ins("STO B")
  rStore(scratchSign2, "B")
  let top = newLabel()
  let done = newLabel()
  lbl(top)
  rLoad(scratchCount)
  ins("TST")
  ins(`JEQ ${done}`)
  if left {
    for i in n - 1 downto 1 {
      rLoad(scratchX + i - 1)
      ins("STO B")
      rStore(scratchX + i, "B")
    }
    ins("LDI 0")
    ins("STO B")
    rStore(scratchX, "B")
  } else {
    for i in 0 to n - 2 {
      rLoad(scratchX + i + 1)
      ins("STO B")
      rStore(scratchX + i, "B")
    }
    if arith {
      rLoad(scratchSign)
    } else {
      ins("LDI 0")
    }
    ins("STO B")
    rStore(scratchX + n - 1, "B")
  }
  ins(`LDI ${scratchCount->i2s}`)
  ins("STO D")
  ins("LD D")
  ins("STO B")
  ins("DEC B")
  ins("MOV B")
  ins("ST D")
  ins(`JMP ${top}`)
  lbl(done)
  rLoad(scratchSign2)
  ins("STO C")
  bitShift(Abs(scratchX), Abs(scratchZ), n, 0, None, ~left, ~arith)
}

let emitRoutine = name => {
  let re = %re("/^__rt_([a-z]+)([0-9]+)$/")
  let (kind, n) = switch re->RegExp.exec(name) {
  | Some(m) =>
    let groups = m->RegExp.Result.matches
    (
      groups->Array.getUnsafe(0)->Option.getOr(""),
      groups->Array.getUnsafe(1)->Option.flatMap(Int.fromString(_))->Option.getOr(4),
    )
  | None => fail(`unknown routine ${name}`)
  }
  lbl(name)
  switch kind {
  | "mul" => mulRoutine(n)
  | "udiv" =>
    udivCore(n)
    copyAbs(scratchX, scratchZ, n)
  | "umod" =>
    udivCore(n)
    copyAbs(scratchR, scratchZ, n)
  | "sdiv" | "smod" =>
    signOf(scratchX, n, scratchSign)
    signOf(scratchY, n, scratchSign2)
    negateIfFlag(scratchSign, scratchX, n)
    negateIfFlag(scratchSign2, scratchY, n)
    udivCore(n)
    if kind == "sdiv" {
      // quotient is negative when the signs differ
      rLoad(scratchSign)
      ins("STO B")
      rLoad(scratchSign2)
      ins("XOR B")
      ins("STO B")
      rStore(scratchSign, "B")
      negateIfFlag(scratchSign, scratchX, n)
      copyAbs(scratchX, scratchZ, n)
    } else {
      negateIfFlag(scratchSign, scratchR, n)
      copyAbs(scratchR, scratchZ, n)
    }
  | "and" | "or" | "xor" => bitwise(kind, n)
  | "shl" | "shr" | "sar" => shiftRoutine(kind, n)
  | _ => fail(`unknown routine ${name}`)
  }
  ins("RET")
}

// ---------- functions and program ----------

let rec collectVars = (instrs: array<instr>) => {
  let names = []
  let add = v =>
    switch v {
    | Var(n) => names->Array.push(n)
    | Const(_) => ()
    }
  instrs->Array.forEach(i =>
    switch i {
    | Return(Some(v)) | JumpIfZero(v, _) | JumpIfNotZero(v, _) => add(v)
    | SignExtend(a, b)
    | ZeroExtend(a, b)
    | Truncate(a, b)
    | Unary(_, a, b)
    | Copy(a, b)
    | GetAddress(a, b)
    | Load(a, b)
    | Store(a, b) =>
      add(a)
      add(b)
    | Binary(_, a, b, c) | AddPtr(a, b, _, c) =>
      add(a)
      add(b)
      add(c)
    | CopyToOffset(a, n, _) | CopyFromOffset(n, _, a) =>
      add(a)
      names->Array.push(n)
    | FunCall(_, args, dst) =>
      args->Array.forEach(add)
      dst->Option.forEach(add)
    | Return(None) | Jump(_) | Label(_) => ()
    }
  )
  names
}

let isTemp = name => name->String.startsWith("tmp.")

let dstOf = i =>
  switch i {
  | SignExtend(_, d) | ZeroExtend(_, d) | Truncate(_, d) | Unary(_, _, d) | Binary(_, _, _, d)
  | Copy(_, d) | GetAddress(_, d) | Load(_, d) | AddPtr(_, _, _, d) | CopyFromOffset(_, _, d)
  | FunCall(_, _, Some(d)) =>
    Some(d)
  | _ => None
  }

let withDst = (i, d) =>
  switch i {
  | SignExtend(a, _) => SignExtend(a, d)
  | ZeroExtend(a, _) => ZeroExtend(a, d)
  | Truncate(a, _) => Truncate(a, d)
  | Unary(op, a, _) => Unary(op, a, d)
  | Binary(op, a, b, _) => Binary(op, a, b, d)
  | Copy(a, _) => Copy(a, d)
  | GetAddress(a, _) => GetAddress(a, d)
  | Load(a, _) => Load(a, d)
  | AddPtr(a, b, sc, _) => AddPtr(a, b, sc, d)
  | CopyFromOffset(n, o, _) => CopyFromOffset(n, o, d)
  | FunCall(f, args, Some(_)) => FunCall(f, args, Some(d))
  | i => i
  }

// Every instruction writes its destination only after reading the bytes of
// its operands at or above the same offset, so `t = op(...); x = t` can be
// rewritten to `x = op(...)` when t is a temporary that is used only there.
let forwardTemps = (body: array<instr>) => {
  let uses = Dict.make()
  collectVars(body)->Array.forEach(v => uses->Dict.set(v, uses->Dict.get(v)->Option.getOr(0) + 1))
  let out = []
  let i = ref(0)
  let n = body->Array.length
  while i.contents < n {
    let cur = body->Array.getUnsafe(i.contents)
    switch (dstOf(cur), body->Array.get(i.contents + 1)) {
    | (Some(Var(t)), Some(Copy(Var(t2), dst)))
      if t == t2 && isTemp(t) && uses->Dict.get(t) == Some(2) &&
        T.size(typeOfValue(Var(t))) == T.size(typeOfValue(dst)) =>
      out->Array.push(withDst(cur, dst))
      i := i.contents + 2
    | _ =>
      out->Array.push(cur)
      i := i.contents + 1
    }
  }
  out
}

let emitFunction = (name, params: array<string>, body: array<instr>) => {
  let body = forwardTemps(body)
  let locals = Dict.make()
  // parameters live in the caller-built argument area below FP
  let (offsets, argBytes) = argLayout(params->Array.map(p => typeOfValue(Var(p))))
  params->Array.forEachWithIndex((p, i) => locals->Dict.set(p, offsets->Array.getUnsafe(i) - argBytes))
  let next = ref(1)
  collectVars(body)->Array.forEach(v =>
    if locals->Dict.get(v)->Option.isNone {
      switch T.symbols->Dict.get(v) {
      | Some({attrs: LocalAttr, ty}) =>
        next := alignUp(next.contents, varAlign(ty))
        locals->Dict.set(v, next.contents)
        next := next.contents + T.size(ty)
      | _ => ()
      }
    }
  )
  st.locals = locals
  st.frameSize = next.contents - 1
  lbl(name)
  ins(`LDI ${(st.frameSize + 1)->i2s}`)
  ins("ADD FP")
  ins("STO SP")
  let uses = Dict.make()
  collectVars(body)->Array.forEach(v => uses->Dict.set(v, uses->Dict.get(v)->Option.getOr(0) + 1))
  let i = ref(0)
  let n = body->Array.length
  while i.contents < n {
    let cur = body->Array.getUnsafe(i.contents)
    switch (cur, body->Array.get(i.contents + 1)) {
    | (
        Binary((TEq | TNe | TLt | TLe | TGt | TGe) as op, a, b, Var(t)),
        Some((JumpIfZero(Var(t2), target) | JumpIfNotZero(Var(t2), target)) as jump),
      ) if t == t2 && isTemp(t) && uses->Dict.get(t) == Some(2) =>
      let jumpIf = switch jump {
      | JumpIfNotZero(_) => true
      | _ => false
      }
      emitCompareBranch(op, a, b, ~jumpIf, target)
      i := i.contents + 2
    | _ =>
      emitInstr(cur)
      i := i.contents + 1
    }
  }
}

// Functions reachable from main (calls are the only way to reference code).
let reachable = (tops: array<topLevel>) => {
  let bodies = Dict.make()
  tops->Array.forEach(t =>
    switch t {
    | Function(name, _, _, body) => bodies->Dict.set(name, body)
    | _ => ()
    }
  )
  let seen = Dict.make()
  let rec visit = name =>
    if seen->Dict.get(name)->Option.isNone {
      seen->Dict.set(name, true)
      switch bodies->Dict.get(name) {
      | Some(body) =>
        body->Array.forEach(i =>
          switch i {
          | FunCall(callee, _, _) => visit(callee)
          | _ => ()
          }
        )
      | None => ()
      }
    }
  visit("main")
  seen
}

let emitProgram = (tops: array<topLevel>): string => {
  // lay out static storage
  let next = ref(staticBase)
  let statics = []
  tops->Array.forEach(t =>
    switch t {
    | StaticVariable(name, _, ty, inits) | StaticConstant(name, ty, inits) =>
      next := alignUp(next.contents, varAlign(ty))
      st.statics->Dict.set(name, next.contents)
      statics->Array.push((next.contents, inits))
      next := next.contents + T.size(ty)
    | Function(_) => ()
    }
  )
  let stackBase = alignUp(next.contents, 16)
  if stackBase > 60000 {
    fail("static data does not fit in memory")
  }
  let addressOf = name => st.statics->Dict.get(name)->Option.getOr(0)

  lbl("_start")
  ins(`LDI ${stackBase->i2s}`)
  ins("STO SP")
  ins("STO FP")
  // static initializers (memory starts zeroed)
  statics->Array.forEach(((addr, inits)) => {
    let bytes = staticInitBytes(inits, addressOf)
    let pending = ref(None)
    bytes->Array.forEachWithIndex((b, i) =>
      if b != 0 {
        let a = addr + i
        switch pending.contents {
        | Some(p) if p <= a && a - p <= 3 =>
          for _ in 1 to a - p {
            ins("INC D")
          }
        | _ =>
          ins(`LDI ${a->i2s}`)
          ins("STO D")
        }
        ins(`LDI ${b->i2s}`)
        ins("ST D")
        pending := Some(a)
      }
    )
  })
  ins("LDI 0")
  ins("ST SP")
  ins("CALL main")
  rLoad(retBuf)
  ins("JMP _end")

  let live = reachable(tops)
  tops->Array.forEach(t =>
    switch t {
    | Function(name, _, params, body) if live->Dict.get(name)->Option.isSome =>
      emitFunction(name, params, body)
    | _ => ()
    }
  )
  st.locals = Dict.make()
  st.usedRoutines->Dict.keysToArray->Array.forEach(emitRoutine)
  lbl("_end")
  // code addresses are 16-bit (every line is one instruction slot)
  if st.out->Array.length > 65535 {
    fail(`program too large: ${st.out->Array.length->i2s} instructions (the VM addresses 65536)`)
  }
  st.out->Array.join("\n") ++ "\n"
}
