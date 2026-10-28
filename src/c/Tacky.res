// TACKY: three-address intermediate representation.
// Floating point operations are lowered to calls into the C runtime
// (runtime/libc.c), so the backend only needs integer and copy operations.
open Ast
module T = TypeCheck

type value = Const(const) | Var(string)

type tunop = TComplement | TNegate | TNot

type tbinop =
  | TAdd
  | TSub
  | TMul
  | TDiv
  | TMod
  | TBitAnd
  | TBitOr
  | TBitXor
  | TShl
  | TShr
  | TEq
  | TNe
  | TLt
  | TLe
  | TGt
  | TGe

type instr =
  | Return(option<value>)
  | SignExtend(value, value)
  | ZeroExtend(value, value)
  | Truncate(value, value)
  | Unary(tunop, value, value)
  | Binary(tbinop, value, value, value)
  | Copy(value, value)
  | GetAddress(value, value)
  | Load(value, value) // ptr, dst
  | Store(value, value) // src, ptr
  | AddPtr(value, value, int, value) // ptr, index, scale, dst
  | CopyToOffset(value, string, int)
  | CopyFromOffset(string, int, value)
  | Jump(string)
  | JumpIfZero(value, string)
  | JumpIfNotZero(value, string)
  | Label(string)
  | FunCall(string, array<value>, option<value>)

type topLevel =
  | Function(string, bool, array<string>, array<instr>) // name, global, params, body
  | StaticVariable(string, bool, ctype, array<T.staticInit>)
  | StaticConstant(string, ctype, array<T.staticInit>)

// ---------- helpers ----------

let tmpCounter = ref(0)
let labelCounter = ref(0)

let makeTemp = (ty): value => {
  tmpCounter := tmpCounter.contents + 1
  let name = `tmp.${tmpCounter.contents->Int.toString}`
  T.symbols->Dict.set(name, {ty, attrs: LocalAttr})
  Var(name)
}

let makeLabel = prefix => {
  labelCounter := labelCounter.contents + 1
  `${prefix}.${labelCounter.contents->Int.toString}`
}

let typeOfValue = v =>
  switch v {
  | Const(c) => T.constType(c)
  | Var(name) =>
    switch T.symbols->Dict.get(name) {
    | Some({ty}) => ty
    | None => fail(`unknown TACKY variable ${name}`)
    }
  }

// Runtime support functions (implemented in runtime/libc.c).
let runtimeFunctions = Dict.make()
let declareRuntime = (name, params, ret) => {
  if T.symbols->Dict.get(name)->Option.isNone {
    T.symbols->Dict.set(name, {ty: FunType(params, ret), attrs: FunAttr(false, true)})
  }
  runtimeFunctions->Dict.set(name, true)
}

type expResult =
  | PlainOperand(value)
  | DereferencedPointer(value)
  | SubObject(string, int)

type gen = {instrs: array<instr>}

let emit = (g, i) => g.instrs->Array.push(i)

let callRuntime = (g, name, params, ret, args) => {
  declareRuntime(name, params, ret)
  let dst = makeTemp(ret)
  emit(g, FunCall(name, args, Some(dst)))
  dst
}

// ---------- conversions ----------

let constOf = (v: T.cval, t) =>
  switch (v, t) {
  | (DV(f), _) => CDouble(f)
  | (IV(i), Int) => CInt(i)
  | (IV(i), Long) => CLong(i)
  | (IV(i), UInt) => CUInt(i)
  | (IV(i), Char | SChar) => CChar(i)
  | (IV(i), UChar) => CUChar(i)
  | (IV(i), _) => CULong(i)
  }

let rec convert = (g, v: value, from: ctype, to_: ctype): value =>
  switch v {
  // conversions of constants are folded at compile time (pointer targets
  // keep the variable form so the value has a pointer type)
  | Const(c) if T.isArith(to_) => Const(constOf(T.convertConst(T.constValue(c), to_), to_))
  | _ => convertValue(g, v, from, to_)
  }

and convertValue = (g, v: value, from: ctype, to_: ctype): value => {
  let norm = t =>
    switch t {
    | Pointer(_) => ULong
    | t => t
    }
  let from' = norm(from)
  let to' = norm(to_)
  if from' == to' {
    if from == to_ {
      v
    } else {
      let dst = makeTemp(to_)
      emit(g, Copy(v, dst))
      dst
    }
  } else if to' == Double {
    if T.isSigned(from') {
      let l = convert(g, v, from', Long)
      callRuntime(g, "__l2d", [Long], Double, [l])
    } else {
      let l = convert(g, v, from', ULong)
      callRuntime(g, "__ul2d", [ULong], Double, [l])
    }
  } else if from' == Double {
    if T.isSigned(to') || to' == UChar || to' == UInt {
      // values in range of the target fit in a long
      let l = callRuntime(g, "__d2l", [Double], Long, [v])
      convert(g, l, Long, to_)
    } else {
      callRuntime(g, "__d2ul", [Double], ULong, [v])
    }
  } else {
    let dst = makeTemp(to_)
    let fs = T.size(from')
    let ts = T.size(to')
    if fs == ts {
      emit(g, Copy(v, dst))
    } else if ts < fs {
      emit(g, Truncate(v, dst))
    } else if T.isSigned(from') {
      emit(g, SignExtend(v, dst))
    } else {
      emit(g, ZeroExtend(v, dst))
    }
    dst
  }
}

let doubleBinary = (g, op, a, b) =>
  switch op {
  | TAdd => callRuntime(g, "__dadd", [Double, Double], Double, [a, b])
  | TSub => callRuntime(g, "__dsub", [Double, Double], Double, [a, b])
  | TMul => callRuntime(g, "__dmul", [Double, Double], Double, [a, b])
  | TDiv => callRuntime(g, "__ddiv", [Double, Double], Double, [a, b])
  | TEq => callRuntime(g, "__deq", [Double, Double], Int, [a, b])
  | TNe => callRuntime(g, "__dne", [Double, Double], Int, [a, b])
  | TLt => callRuntime(g, "__dlt", [Double, Double], Int, [a, b])
  | TLe => callRuntime(g, "__dle", [Double, Double], Int, [a, b])
  | TGt => callRuntime(g, "__dlt", [Double, Double], Int, [b, a])
  | TGe => callRuntime(g, "__dle", [Double, Double], Int, [b, a])
  | _ => fail("invalid double operation")
  }

// Emits `dst = a op b` where operands have type `ty` (result type `rty`).
let binary = (g, op, a, b, ty, rty) =>
  if ty == Double {
    doubleBinary(g, op, a, b)
  } else {
    let dst = makeTemp(rty)
    emit(g, Binary(op, a, b, dst))
    dst
  }

let tbinop = op =>
  switch op {
  | Add => TAdd
  | Sub => TSub
  | Mul => TMul
  | Div => TDiv
  | Mod => TMod
  | BitAnd => TBitAnd
  | BitOr => TBitOr
  | BitXor => TBitXor
  | Shl => TShl
  | Shr => TShr
  | Eq => TEq
  | Ne => TNe
  | Lt => TLt
  | Le => TLe
  | Gt => TGt
  | Ge => TGe
  | And | Or => fail("unreachable")
  }

let oneOf = t =>
  switch t {
  | Double => Const(CDouble(1.))
  | Char | SChar => Const(CChar(1n))
  | UChar => Const(CUChar(1n))
  | Int => Const(CInt(1n))
  | UInt => Const(CUInt(1n))
  | Long => Const(CLong(1n))
  | _ => Const(CULong(1n))
  }

let pointee = t =>
  switch t {
  | Pointer(p) => p
  | _ => fail("expected pointer type")
  }

let memberOffset = (t, m) => T.findMember(t, m).offset

let stringConstant = bytes => Var(T.addStringConstant(bytes))

// ---------- expressions ----------

let rec emitExp = (g, e: exp): expResult =>
  switch e.e {
  | Constant(c) => PlainOperand(Const(c))
  | StringLit(bytes) => PlainOperand(stringConstant(bytes))
  | Var(name) => PlainOperand(Var(name))
  | Cast(Void, x) =>
    emitExp(g, x)->ignore
    PlainOperand(Const(CInt(0n)))
  | Cast(t, x) =>
    let v = emitConvert(g, x)
    PlainOperand(convert(g, v, x.ty, t))
  | Unary(Negate, x) =>
    let v = emitConvert(g, x)
    if e.ty == Double {
      PlainOperand(callRuntime(g, "__dneg", [Double], Double, [v]))
    } else {
      let dst = makeTemp(e.ty)
      emit(g, Unary(TNegate, v, dst))
      PlainOperand(dst)
    }
  | Unary(Complement, x) =>
    let v = emitConvert(g, x)
    let dst = makeTemp(e.ty)
    emit(g, Unary(TComplement, v, dst))
    PlainOperand(dst)
  | Unary(Not, x) =>
    let v = emitConvert(g, x)
    let dst = makeTemp(Int)
    emit(g, Unary(TNot, v, dst))
    PlainOperand(dst)
  | Unary(op, x) =>
    let lv = emitExp(g, x)
    let cur = lvalueToValue(g, lv, x.ty)
    let isPost = op == PostInc || op == PostDec
    let isInc = op == PreInc || op == PostInc
    let old = if isPost {
      let t = makeTemp(x.ty)
      emit(g, Copy(cur, t))
      t
    } else {
      cur
    }
    let updated = switch x.ty {
    | Pointer(p) =>
      let dst = makeTemp(x.ty)
      emit(g, AddPtr(cur, Const(CLong(isInc ? 1n : -1n)), T.size(p), dst))
      dst
    | t => binary(g, isInc ? TAdd : TSub, cur, oneOf(t), t, t)
    }
    assignTo(g, lv, updated)
    PlainOperand(isPost ? old : updated)
  | Binary(And, a, b) =>
    let falseL = makeLabel("and_false")
    let endL = makeLabel("and_end")
    let dst = makeTemp(Int)
    let va = emitConvert(g, a)
    emit(g, JumpIfZero(va, falseL))
    let vb = emitConvert(g, b)
    emit(g, JumpIfZero(vb, falseL))
    emit(g, Copy(Const(CInt(1n)), dst))
    emit(g, Jump(endL))
    emit(g, Label(falseL))
    emit(g, Copy(Const(CInt(0n)), dst))
    emit(g, Label(endL))
    PlainOperand(dst)
  | Binary(Or, a, b) =>
    let trueL = makeLabel("or_true")
    let endL = makeLabel("or_end")
    let dst = makeTemp(Int)
    let va = emitConvert(g, a)
    emit(g, JumpIfNotZero(va, trueL))
    let vb = emitConvert(g, b)
    emit(g, JumpIfNotZero(vb, trueL))
    emit(g, Copy(Const(CInt(0n)), dst))
    emit(g, Jump(endL))
    emit(g, Label(trueL))
    emit(g, Copy(Const(CInt(1n)), dst))
    emit(g, Label(endL))
    PlainOperand(dst)
  | Binary((Add | Sub) as op, a, b) if T.isPointer(a.ty) || T.isPointer(b.ty) =>
    let va = emitConvert(g, a)
    let vb = emitConvert(g, b)
    switch (op, T.isPointer(a.ty), T.isPointer(b.ty)) {
    | (Add, true, _) =>
      let dst = makeTemp(e.ty)
      emit(g, AddPtr(va, vb, T.size(pointee(a.ty)), dst))
      PlainOperand(dst)
    | (Add, _, true) =>
      let dst = makeTemp(e.ty)
      emit(g, AddPtr(vb, va, T.size(pointee(b.ty)), dst))
      PlainOperand(dst)
    | (Sub, true, false) =>
      let neg = makeTemp(Long)
      emit(g, Unary(TNegate, vb, neg))
      let dst = makeTemp(e.ty)
      emit(g, AddPtr(va, neg, T.size(pointee(a.ty)), dst))
      PlainOperand(dst)
    | _ =>
      // pointer difference
      let diff = makeTemp(Long)
      emit(g, Binary(TSub, va, vb, diff))
      let dst = makeTemp(Long)
      emit(g, Binary(TDiv, diff, Const(CLong(BigInt.fromInt(T.size(pointee(a.ty))))), dst))
      PlainOperand(dst)
    }
  | Binary(op, a, b) =>
    let va = emitConvert(g, a)
    let vb = emitConvert(g, b)
    PlainOperand(binary(g, tbinop(op), va, vb, a.ty, e.ty))
  | Assign(l, r) =>
    let lv = emitExp(g, l)
    let v = emitConvert(g, r)
    assignTo(g, lv, v)
    switch lv {
    | PlainOperand(_) => lv
    | _ => PlainOperand(v)
    }
  | CompoundAssign(op, l, r, common) =>
    let lv = emitExp(g, l)
    let vr = emitConvert(g, r)
    let cur = lvalueToValue(g, lv, l.ty)
    let result = switch l.ty {
    | Pointer(p) =>
      let index = if op == Sub {
        let neg = makeTemp(Long)
        emit(g, Unary(TNegate, vr, neg))
        neg
      } else {
        vr
      }
      let dst = makeTemp(l.ty)
      emit(g, AddPtr(cur, index, T.size(p), dst))
      dst
    | _ =>
      let c = convert(g, cur, l.ty, common)
      let res = binary(g, tbinop(op), c, vr, common, common)
      convert(g, res, common, l.ty)
    }
    assignTo(g, lv, result)
    switch lv {
    | PlainOperand(_) => lv
    | _ => PlainOperand(result)
    }
  | Conditional(c, a, b) =>
    let elseL = makeLabel("cond_else")
    let endL = makeLabel("cond_end")
    let vc = emitConvert(g, c)
    emit(g, JumpIfZero(vc, elseL))
    if e.ty == Void {
      emitExp(g, a)->ignore
      emit(g, Jump(endL))
      emit(g, Label(elseL))
      emitExp(g, b)->ignore
      emit(g, Label(endL))
      PlainOperand(Const(CInt(0n)))
    } else {
      let dst = makeTemp(e.ty)
      let va = emitConvert(g, a)
      emit(g, Copy(va, dst))
      emit(g, Jump(endL))
      emit(g, Label(elseL))
      let vb = emitConvert(g, b)
      emit(g, Copy(vb, dst))
      emit(g, Label(endL))
      PlainOperand(dst)
    }
  | FunCall(name, args) =>
    let vs = args->Array.map(a => emitConvert(g, a))
    if e.ty == Void {
      emit(g, FunCall(name, vs, None))
      PlainOperand(Const(CInt(0n)))
    } else {
      let dst = makeTemp(e.ty)
      emit(g, FunCall(name, vs, Some(dst)))
      PlainOperand(dst)
    }
  | Deref(x) => DereferencedPointer(emitConvert(g, x))
  | AddrOf(x) =>
    switch emitExp(g, x) {
    | PlainOperand(v) =>
      let dst = makeTemp(e.ty)
      emit(g, GetAddress(v, dst))
      PlainOperand(dst)
    | DereferencedPointer(p) => PlainOperand(p)
    | SubObject(base, off) =>
      let dst = makeTemp(e.ty)
      emit(g, GetAddress(Var(base), dst))
      if off == 0 {
        PlainOperand(dst)
      } else {
        let dst2 = makeTemp(e.ty)
        emit(g, AddPtr(dst, Const(CLong(BigInt.fromInt(off))), 1, dst2))
        PlainOperand(dst2)
      }
    }
  | Subscript(a, b) =>
    let va = emitConvert(g, a)
    let vb = emitConvert(g, b)
    let (ptr, idx, pty) = T.isPointer(a.ty) ? (va, vb, a.ty) : (vb, va, b.ty)
    let dst = makeTemp(pty)
    emit(g, AddPtr(ptr, idx, T.size(pointee(pty)), dst))
    DereferencedPointer(dst)
  | SizeOf(x) => PlainOperand(Const(CULong(T.sizeBig(x.ty))))
  | SizeOfT(t) => PlainOperand(Const(CULong(T.sizeBig(t))))
  | Dot(x, m) =>
    let off = memberOffset(x.ty, m)
    switch emitExp(g, x) {
    | PlainOperand(Var(v)) => SubObject(v, off)
    | PlainOperand(Const(_)) => fail("member access on constant")
    | SubObject(base, o) => SubObject(base, o + off)
    | DereferencedPointer(p) =>
      if off == 0 {
        DereferencedPointer(p)
      } else {
        let dst = makeTemp(Pointer(e.ty))
        emit(g, AddPtr(p, Const(CLong(BigInt.fromInt(off))), 1, dst))
        DereferencedPointer(dst)
      }
    }
  | Arrow(x, m) =>
    let off = memberOffset(pointee(x.ty), m)
    let p = emitConvert(g, x)
    if off == 0 {
      DereferencedPointer(p)
    } else {
      let dst = makeTemp(Pointer(e.ty))
      emit(g, AddPtr(p, Const(CLong(BigInt.fromInt(off))), 1, dst))
      DereferencedPointer(dst)
    }
  }

and lvalueToValue = (g, r, ty) =>
  switch r {
  | PlainOperand(v) => v
  | DereferencedPointer(p) =>
    let dst = makeTemp(ty)
    emit(g, Load(p, dst))
    dst
  | SubObject(base, off) =>
    let dst = makeTemp(ty)
    emit(g, CopyFromOffset(base, off, dst))
    dst
  }

and emitConvert = (g, e: exp) => lvalueToValue(g, emitExp(g, e), e.ty)

and assignTo = (g, lv, v) =>
  switch lv {
  | PlainOperand(dst) => emit(g, Copy(v, dst))
  | DereferencedPointer(p) => emit(g, Store(v, p))
  | SubObject(base, off) => emit(g, CopyToOffset(v, base, off))
  }

// ---------- initializers ----------

let rec zeroFill = (g, name, offset, n) =>
  if n >= 8 {
    emit(g, CopyToOffset(Const(CULong(0n)), name, offset))
    zeroFill(g, name, offset + 8, n - 8)
  } else if n >= 4 {
    emit(g, CopyToOffset(Const(CUInt(0n)), name, offset))
    zeroFill(g, name, offset + 4, n - 4)
  } else if n >= 1 {
    emit(g, CopyToOffset(Const(CUChar(0n)), name, offset))
    zeroFill(g, name, offset + 1, n - 1)
  }

let rec emitInit = (g, name, offset, ty, init) =>
  switch (ty, init) {
  | (Array(_, n), SingleInit({e: StringLit(bytes)})) =>
    let n = n->BigInt.toInt
    bytes->Array.forEachWithIndex((b, i) =>
      emit(g, CopyToOffset(Const(CUChar(BigInt.fromInt(b))), name, offset + i))
    )
    zeroFill(g, name, offset + bytes->Array.length, n - bytes->Array.length)
  | (Array(elem, n), CompoundInit(items, _)) =>
    let n = n->BigInt.toInt
    let es = T.size(elem)
    items->Array.forEachWithIndex((item, i) => emitInit(g, name, offset + i * es, elem, item))
    zeroFill(g, name, offset + items->Array.length * es, (n - items->Array.length) * es)
  | (Struct(tag) | Union(tag), CompoundInit(items, _)) =>
    let def = T.structs->Dict.get(tag)->Option.getOrThrow
    let pos = ref(offset)
    items->Array.forEachWithIndex((item, k) => {
      let m = def.members->Array.getUnsafe(k)
      zeroFill(g, name, pos.contents, offset + m.offset - pos.contents)
      emitInit(g, name, offset + m.offset, m.mty, item)
      pos := offset + m.offset + T.size(m.mty)
    })
    zeroFill(g, name, pos.contents, offset + def.size - pos.contents)
  | (_, SingleInit(e)) =>
    let v = emitConvert(g, e)
    if offset == 0 && T.size(ty) == T.size(typeOfValue(Var(name))) {
      emit(g, Copy(v, Var(name)))
    } else {
      emit(g, CopyToOffset(v, name, offset))
    }
  | (_, CompoundInit(_)) => fail("unreachable")
  }

// ---------- statements ----------

let rec emitStatement = (g, st) =>
  switch st {
  | Ast.Return(e) => emit(g, Return(e->Option.map(e => emitConvert(g, e))))
  | Expression(e) => emitExp(g, e)->ignore
  | If(c, t, None) =>
    let endL = makeLabel("if_end")
    emit(g, JumpIfZero(emitConvert(g, c), endL))
    emitStatement(g, t)
    emit(g, Label(endL))
  | If(c, t, Some(e)) =>
    let elseL = makeLabel("if_else")
    let endL = makeLabel("if_end")
    emit(g, JumpIfZero(emitConvert(g, c), elseL))
    emitStatement(g, t)
    emit(g, Jump(endL))
    emit(g, Label(elseL))
    emitStatement(g, e)
    emit(g, Label(endL))
  | Compound(items) => emitBlock(g, items)
  | Break(l) => emit(g, Jump(`${l}.break`))
  | Continue(l) => emit(g, Jump(`${l}.continue`))
  | While(c, body, l) =>
    emit(g, Label(`${l}.continue`))
    emit(g, JumpIfZero(emitConvert(g, c), `${l}.break`))
    emitStatement(g, body)
    emit(g, Jump(`${l}.continue`))
    emit(g, Label(`${l}.break`))
  | DoWhile(body, c, l) =>
    let start = `${l}.start`
    emit(g, Label(start))
    emitStatement(g, body)
    emit(g, Label(`${l}.continue`))
    emit(g, JumpIfNotZero(emitConvert(g, c), start))
    emit(g, Label(`${l}.break`))
  | For(init, c, post, body, l) =>
    switch init {
    | InitDecl(v) => emitLocalVar(g, v)
    | InitExp(Some(e)) => emitExp(g, e)->ignore
    | InitExp(None) => ()
    }
    let start = `${l}.start`
    emit(g, Label(start))
    c->Option.forEach(c => emit(g, JumpIfZero(emitConvert(g, c), `${l}.break`)))
    emitStatement(g, body)
    emit(g, Label(`${l}.continue`))
    post->Option.forEach(p => emitExp(g, p)->ignore)
    emit(g, Jump(start))
    emit(g, Label(`${l}.break`))
  | Null => ()
  | Goto(l) => emit(g, Jump(l))
  | Labeled(l, s) =>
    emit(g, Label(l))
    emitStatement(g, s)
  | Switch(c, body, l, cases) =>
    let v = emitConvert(g, c)
    let default = ref(None)
    cases->Array.forEach(((value, label)) =>
      switch value {
      | Some(k) =>
        let t = makeTemp(Int)
        emit(g, Binary(TEq, v, Const(k), t))
        emit(g, JumpIfNotZero(t, label))
      | None => default := Some(label)
      }
    )
    emit(g, Jump(default.contents->Option.getOr(`${l}.break`)))
    emitStatement(g, body)
    emit(g, Label(`${l}.break`))
  | Case(_, s, label) | Default(s, label) =>
    emit(g, Label(label))
    emitStatement(g, s)
  }

and emitBlock = (g, items) =>
  items->Array.forEach(item =>
    switch item {
    | S(s) => emitStatement(g, s)
    | D(VarDecl(v)) => emitLocalVar(g, v)
    | D(_) => ()
    }
  )

and emitLocalVar = (g, v: varDecl) =>
  switch (v.storage, v.init) {
  | (NoStorage, Some(init)) => emitInit(g, v.name, 0, v.vty, init)
  | _ => ()
  }

// ---------- program ----------

let generate = (prog: program): array<topLevel> => {
  let out = []
  prog->Array.forEach(d =>
    switch d {
    | FunDecl({fname, params, body: Some(body), fty}) =>
      let g = {instrs: []}
      emitBlock(g, body)
      switch fty {
      | FunType(_, Void) => emit(g, Return(None))
      | FunType(_, ret) if T.isScalar(ret) =>
        // falling off the end of main returns 0; elsewhere it is undefined
        emit(g, Return(Some(Const(CInt(0n)))))
      | _ => emit(g, Return(None))
      }
      let global = switch T.symbols->Dict.get(fname) {
      | Some({attrs: FunAttr(_, global)}) => global
      | _ => true
      }
      out->Array.push(Function(fname, global, params, g.instrs))
    | _ => ()
    }
  )
  T.symbols
  ->Dict.toArray
  ->Array.forEach(((name, sym)) =>
    switch sym.attrs {
    | StaticAttr(Initial(inits), global) => out->Array.push(StaticVariable(name, global, sym.ty, inits))
    | StaticAttr(Tentative, global) =>
      out->Array.push(StaticVariable(name, global, sym.ty, [ZeroInit(T.size(sym.ty))]))
    | ConstAttr(inits) => out->Array.push(StaticConstant(name, sym.ty, inits))
    | _ => ()
    }
  )
  out
}
