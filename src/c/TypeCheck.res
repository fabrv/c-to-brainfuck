// Type checking. Annotates every expression with its type, inserts explicit
// casts for implicit conversions, builds the symbol table, lays out structs,
// computes static initializers and collects switch cases.
open Ast

type staticInit =
  | IntInit(int, bigint) // size in bytes, value
  | DoubleInit(float)
  | ZeroInit(int)
  | StringInit(array<int>, bool) // bytes, null terminated
  | PointerInit(string) // address of a static object

type initialValue = Tentative | Initial(array<staticInit>) | NoInitializer

type identAttrs =
  | FunAttr(bool, bool) // defined, global
  | StaticAttr(initialValue, bool) // init, global
  | ConstAttr(array<staticInit>) // string literal constants
  | LocalAttr

type symbol = {ty: ctype, attrs: identAttrs}
let symbols: Dict.t<symbol> = Dict.make()

type member = {mname: string, mty: ctype, offset: int}
type structDef = {align: int, size: int, members: array<member>}
let structs: Dict.t<structDef> = Dict.make()

let stringCounter = ref(0)
let addStringConstant = (bytes: array<int>) => {
  stringCounter := stringCounter.contents + 1
  let name = `string.${stringCounter.contents->Int.toString}`
  symbols->Dict.set(
    name,
    {ty: Array(Char, BigInt.fromInt(bytes->Array.length + 1)), attrs: ConstAttr([StringInit(bytes, true)])},
  )
  name
}

// ---------- type helpers ----------

let rec size = t =>
  switch t {
  | Char | SChar | UChar => 1
  | Int | UInt => 4
  | Long | ULong | Double | Pointer(_) => 8
  | Array(e, n) => size(e) * n->BigInt.toInt
  | Struct(tag) | Union(tag) =>
    switch structs->Dict.get(tag) {
    | Some(d) => d.size
    | None => fail("incomplete type")
    }
  | Void | FunType(_) => fail("type has no size")
  }

let rec sizeBig = t =>
  switch t {
  | Array(e, n) => sizeBig(e) * n
  | t => BigInt.fromInt(size(t))
  }

let rec alignment = t =>
  switch t {
  | Array(e, _) => alignment(e)
  | Struct(tag) | Union(tag) =>
    switch structs->Dict.get(tag) {
    | Some(d) => d.align
    | None => fail("incomplete type")
    }
  | t => size(t)
  }

let isSigned = t =>
  switch t {
  | Char | SChar | Int | Long => true
  | _ => false
  }
let isCharacter = t =>
  switch t {
  | Char | SChar | UChar => true
  | _ => false
  }
let isInteger = t =>
  switch t {
  | Char | SChar | UChar | Int | UInt | Long | ULong => true
  | _ => false
  }
let isArith = t => isInteger(t) || t == Double
let isPointer = t =>
  switch t {
  | Pointer(_) => true
  | _ => false
  }
let isScalar = t => isArith(t) || isPointer(t)
let isComplete = t =>
  switch t {
  | Void => false
  | Struct(tag) | Union(tag) => structs->Dict.get(tag)->Option.isSome
  | _ => true
  }
let isPointerToComplete = t =>
  switch t {
  | Pointer(p) => isComplete(p)
  | _ => false
  }

let rec validateType = t =>
  switch t {
  | Array(e, _) =>
    if !isComplete(e) {
      fail("array of incomplete type")
    }
    validateType(e)
  | Pointer(p) => validateType(p)
  | FunType(ps, r) =>
    ps->Array.forEach(validateType)
    validateType(r)
  | _ => ()
  }

let promote = t => isCharacter(t) ? Int : t

let commonType = (t1, t2) => {
  let t1 = promote(t1)
  let t2 = promote(t2)
  if t1 == t2 {
    t1
  } else if t1 == Double || t2 == Double {
    Double
  } else if size(t1) == size(t2) {
    isSigned(t1) ? t2 : t1
  } else if size(t1) > size(t2) {
    t1
  } else {
    t2
  }
}

let typed = (e, ty) => {e, ty}
let convertTo = (e: exp, t) => e.ty == t ? e : typed(Cast(t, e), t)

let isNullPointerConstant = (e: exp) =>
  switch e.e {
  | Constant(CInt(0n) | CLong(0n) | CUInt(0n) | CULong(0n)) => true
  | _ => false
  }

let convertByAssignment = (e: exp, target) =>
  if e.ty == target {
    e
  } else if isArith(e.ty) && isArith(target) {
    convertTo(e, target)
  } else if isNullPointerConstant(e) && isPointer(target) {
    convertTo(e, target)
  } else if target == Pointer(Void) && isPointer(e.ty) {
    convertTo(e, target)
  } else if e.ty == Pointer(Void) && isPointer(target) {
    convertTo(e, target)
  } else {
    fail("cannot convert type for assignment")
  }

let commonPointerType = (e1: exp, e2: exp) =>
  if e1.ty == e2.ty {
    e1.ty
  } else if isNullPointerConstant(e1) {
    e2.ty
  } else if isNullPointerConstant(e2) {
    e1.ty
  } else if e1.ty == Pointer(Void) && isPointer(e2.ty) || e2.ty == Pointer(Void) && isPointer(e1.ty) {
    Pointer(Void)
  } else {
    fail("incompatible pointer types")
  }

let rec isLvalue = (e: exp) =>
  switch e.e {
  | Var(_) | Deref(_) | Subscript(_) | Arrow(_) | StringLit(_) => true
  | Dot(x, _) => isLvalue(x)
  | _ => false
  }

let findMember = (t, m) =>
  switch t {
  | Struct(tag) | Union(tag) =>
    switch structs->Dict.get(tag) {
    | Some(d) =>
      switch d.members->Array.find(x => x.mname == m) {
      | Some(mem) => mem
      | None => fail(`no member named '${m}'`)
      }
    | None => fail("member access on incomplete type")
    }
  | _ => fail("member access on non-structure")
  }

// ---------- constant folding ----------

type cval = IV(bigint) | DV(float)

let wrap = (v: bigint, t) =>
  switch t {
  | Pointer(_) => BigInt.asUintN(~width=64, v)
  | t if isSigned(t) => BigInt.asIntN(~width=size(t) * 8, v)
  | t => BigInt.asUintN(~width=size(t) * 8, v)
  }

let truncFloat: float => bigint = %raw(`f => BigInt(Math.trunc(f))`)
let bigToFloat: bigint => float = %raw(`b => Number(b)`)

let convertConst = (v, target) =>
  switch (v, target) {
  | (IV(i), Double) => DV(bigToFloat(i))
  | (DV(f), Double) => DV(f)
  | (IV(i), t) => IV(wrap(i, t))
  | (DV(f), t) =>
    if Float.isFinite(f) {
      IV(wrap(truncFloat(f), t))
    } else {
      IV(0n)
    }
  }

let constValue = c =>
  switch c {
  | CInt(v) | CLong(v) | CUInt(v) | CULong(v) | CChar(v) | CUChar(v) => IV(v)
  | CDouble(f) => DV(f)
  }

let rec fold = (e: exp): option<cval> =>
  switch e.e {
  | Constant(c) => Some(constValue(c))
  | Cast(t, x) =>
    switch t {
    | Void => None
    | t => fold(x)->Option.map(v => convertConst(v, t))
    }
  | Unary(op, x) =>
    switch (op, fold(x)) {
    | (Negate, Some(IV(v))) => Some(IV(wrap(-v, e.ty)))
    | (Negate, Some(DV(f))) => Some(DV(-.f))
    | (Complement, Some(IV(v))) => Some(IV(wrap(-v - 1n, e.ty)))
    | (Not, Some(IV(v))) => Some(IV(v == 0n ? 1n : 0n))
    | (Not, Some(DV(f))) => Some(IV(f == 0. ? 1n : 0n))
    | _ => None
    }
  | Binary(And, a, b) =>
    switch fold(a) {
    | Some(IV(0n)) => Some(IV(0n))
    | Some(DV(0.)) => Some(IV(0n))
    | Some(_) =>
      switch fold(b) {
      | Some(IV(0n)) | Some(DV(0.)) => Some(IV(0n))
      | Some(_) => Some(IV(1n))
      | None => None
      }
    | None => None
    }
  | Binary(Or, a, b) =>
    switch fold(a) {
    | Some(IV(0n)) | Some(DV(0.)) =>
      switch fold(b) {
      | Some(IV(0n)) | Some(DV(0.)) => Some(IV(0n))
      | Some(_) => Some(IV(1n))
      | None => None
      }
    | Some(_) => Some(IV(1n))
    | None => None
    }
  | Binary(op, a, b) =>
    switch (fold(a), fold(b)) {
    | (Some(IV(x)), Some(IV(y))) =>
      let bool = c => Some(IV(c ? 1n : 0n))
      let w = v => Some(IV(wrap(v, e.ty)))
      switch op {
      | Add => w(x + y)
      | Sub => w(x - y)
      | Mul => w(x * y)
      | Div => y == 0n ? None : w(x / y)
      | Mod => y == 0n ? None : w(BigInt.mod(x, y))
      | BitAnd => w(x->BigInt.bitwiseAnd(y))
      | BitOr => w(x->BigInt.bitwiseOr(y))
      | BitXor => w(x->BigInt.bitwiseXor(y))
      | Shl => w(x->BigInt.shiftLeft(y))
      | Shr => w(x->BigInt.shiftRight(y))
      | Eq => bool(x == y)
      | Ne => bool(x != y)
      | Lt => bool(x < y)
      | Le => bool(x <= y)
      | Gt => bool(x > y)
      | Ge => bool(x >= y)
      | And | Or => None
      }
    | (Some(DV(x)), Some(DV(y))) =>
      let bool = c => Some(IV(c ? 1n : 0n))
      switch op {
      | Add => Some(DV(x +. y))
      | Sub => Some(DV(x -. y))
      | Mul => Some(DV(x *. y))
      | Div => Some(DV(x /. y))
      | Eq => bool(x == y)
      | Ne => bool(x != y)
      | Lt => bool(x < y)
      | Le => bool(x <= y)
      | Gt => bool(x > y)
      | Ge => bool(x >= y)
      | _ => None
      }
    | _ => None
    }
  | SizeOf(x) => Some(IV(sizeBig(x.ty)))
  | SizeOfT(t) => Some(IV(sizeBig(t)))
  | Conditional(c, a, b) =>
    switch fold(c) {
    | Some(IV(0n)) | Some(DV(0.)) => fold(b)
    | Some(_) => fold(a)
    | None => None
    }
  | _ => None
  }

// ---------- expressions ----------

let constType = c =>
  switch c {
  | CInt(_) => Int
  | CLong(_) => Long
  | CUInt(_) => UInt
  | CULong(_) => ULong
  | CDouble(_) => Double
  | CChar(_) => Char
  | CUChar(_) => UChar
  }

let rec tcExp = (e: exp): exp =>
  switch e.e {
  | Constant(c) => typed(e.e, constType(c))
  | StringLit(bytes) => typed(e.e, Array(Char, BigInt.fromInt(bytes->Array.length + 1)))
  | Var(name) =>
    switch symbols->Dict.get(name) {
    | Some({ty: FunType(_)}) => fail(`function '${name}' used as a variable`)
    | Some({ty}) => typed(e.e, ty)
    | None => fail(`undeclared '${name}'`)
    }
  | Cast(t, x) =>
    validateType(t)
    let x = tcConvert(x)
    if t != Void {
      if !isScalar(t) {
        fail("cast to non-scalar type")
      }
      if !isScalar(x.ty) {
        fail("cast from non-scalar type")
      }
      if t == Double && isPointer(x.ty) || isPointer(t) && x.ty == Double {
        fail("cast between pointer and double")
      }
    }
    typed(Cast(t, x), t)
  | Unary(Not, x) =>
    let x = tcConvert(x)
    if !isScalar(x.ty) {
      fail("'!' requires a scalar operand")
    }
    typed(Unary(Not, x), Int)
  | Unary(Complement, x) =>
    let x = tcConvert(x)
    if !isInteger(x.ty) {
      fail("'~' requires an integer operand")
    }
    let t = promote(x.ty)
    typed(Unary(Complement, convertTo(x, t)), t)
  | Unary(Negate, x) =>
    let x = tcConvert(x)
    if !isArith(x.ty) {
      fail("'-' requires an arithmetic operand")
    }
    let t = promote(x.ty)
    typed(Unary(Negate, convertTo(x, t)), t)
  | Unary(op, x) =>
    // ++ / --
    let x = tcConvert(x)
    if !isLvalue(x) {
      fail("increment/decrement requires an lvalue")
    }
    if !(isArith(x.ty) || isPointerToComplete(x.ty)) {
      fail("invalid operand to increment/decrement")
    }
    typed(Unary(op, x), x.ty)
  | Binary((And | Or) as op, a, b) =>
    let a = tcConvert(a)
    let b = tcConvert(b)
    if !isScalar(a.ty) || !isScalar(b.ty) {
      fail("logical operator requires scalar operands")
    }
    typed(Binary(op, a, b), Int)
  | Binary((Shl | Shr) as op, a, b) =>
    let a = tcConvert(a)
    let b = tcConvert(b)
    if !isInteger(a.ty) || !isInteger(b.ty) {
      fail("shift requires integer operands")
    }
    let t = promote(a.ty)
    typed(Binary(op, convertTo(a, t), convertTo(b, Int)), t)
  | Binary(op, a, b) =>
    let a = tcConvert(a)
    let b = tcConvert(b)
    tcBinary(op, a, b)
  | Assign(l, r) =>
    let l = tcConvert(l)
    if !isLvalue(l) {
      fail("assignment to non-lvalue")
    }
    let r = convertByAssignment(tcConvert(r), l.ty)
    typed(Assign(l, r), l.ty)
  | CompoundAssign(op, l, r, _) =>
    let l = tcConvert(l)
    if !isLvalue(l) {
      fail("compound assignment to non-lvalue")
    }
    let r = tcConvert(r)
    if isPointer(l.ty) {
      if !((op == Add || op == Sub) && isInteger(r.ty) && isPointerToComplete(l.ty)) {
        fail("invalid compound assignment on pointer")
      }
      typed(CompoundAssign(op, l, convertTo(r, Long), l.ty), l.ty)
    } else {
      if !isArith(l.ty) || !isArith(r.ty) {
        fail("invalid operands to compound assignment")
      }
      switch op {
      | Mod | BitAnd | BitOr | BitXor | Shl | Shr =>
        if !isInteger(l.ty) || !isInteger(r.ty) {
          fail("operator requires integer operands")
        }
      | _ => ()
      }
      switch op {
      | Shl | Shr =>
        let common = promote(l.ty)
        typed(CompoundAssign(op, l, convertTo(r, Int), common), l.ty)
      | _ =>
        let common = commonType(l.ty, r.ty)
        typed(CompoundAssign(op, l, convertTo(r, common), common), l.ty)
      }
    }
  | Conditional(c, a, b) =>
    let c = tcConvert(c)
    if !isScalar(c.ty) {
      fail("condition must be scalar")
    }
    let a = tcConvert(a)
    let b = tcConvert(b)
    let t = if a.ty == Void && b.ty == Void {
      Void
    } else if isArith(a.ty) && isArith(b.ty) {
      commonType(a.ty, b.ty)
    } else if isPointer(a.ty) || isPointer(b.ty) {
      commonPointerType(a, b)
    } else if a.ty == b.ty && (switch a.ty {
      | Struct(_) | Union(_) => true
      | _ => false
      }) {
      a.ty
    } else {
      fail("incompatible types in conditional expression")
    }
    typed(Conditional(c, convertTo(a, t), convertTo(b, t)), t)
  | FunCall(name, args) =>
    switch symbols->Dict.get(name) {
    | Some({ty: FunType(params, ret)}) =>
      if params->Array.length != args->Array.length {
        fail(`wrong number of arguments to '${name}'`)
      }
      let args = args->Array.mapWithIndex((a, i) =>
        convertByAssignment(tcConvert(a), params->Array.getUnsafe(i))
      )
      typed(FunCall(name, args), ret)
    | Some(_) => fail(`'${name}' is not a function`)
    | None => fail(`undeclared function '${name}'`)
    }
  | Deref(x) =>
    let x = tcConvert(x)
    switch x.ty {
    | Pointer(Void) => fail("dereferencing void pointer")
    | Pointer(t) => typed(Deref(x), t)
    | _ => fail("dereferencing non-pointer")
    }
  | AddrOf(x) =>
    let x = tcExp(x)
    if !isLvalue(x) {
      fail("can't take address of non-lvalue")
    }
    typed(AddrOf(x), Pointer(x.ty))
  | Subscript(a, b) =>
    let a = tcConvert(a)
    let b = tcConvert(b)
    if isPointerToComplete(a.ty) && isInteger(b.ty) {
      switch a.ty {
      | Pointer(t) => typed(Subscript(a, convertTo(b, Long)), t)
      | _ => fail("unreachable")
      }
    } else if isPointerToComplete(b.ty) && isInteger(a.ty) {
      switch b.ty {
      | Pointer(t) => typed(Subscript(convertTo(a, Long), b), t)
      | _ => fail("unreachable")
      }
    } else {
      fail("invalid subscript")
    }
  | SizeOf(x) =>
    let x = tcExp(x)
    if !isComplete(x.ty) {
      fail("sizeof incomplete type")
    }
    typed(SizeOf(x), ULong)
  | SizeOfT(t) =>
    validateType(t)
    if !isComplete(t) {
      fail("sizeof incomplete type")
    }
    typed(SizeOfT(t), ULong)
  | Dot(x, m) =>
    let x = tcConvert(x)
    let mem = findMember(x.ty, m)
    typed(Dot(x, m), mem.mty)
  | Arrow(x, m) =>
    let x = tcConvert(x)
    switch x.ty {
    | Pointer(t) =>
      let mem = findMember(t, m)
      typed(Arrow(x, m), mem.mty)
    | _ => fail("'->' on non-pointer")
    }
  }

and tcBinary = (op, a: exp, b: exp) =>
  switch op {
  | Add | Sub if isArith(a.ty) && isArith(b.ty) =>
    let t = commonType(a.ty, b.ty)
    typed(Binary(op, convertTo(a, t), convertTo(b, t)), t)
  | Add if isPointerToComplete(a.ty) && isInteger(b.ty) =>
    typed(Binary(Add, a, convertTo(b, Long)), a.ty)
  | Add if isPointerToComplete(b.ty) && isInteger(a.ty) =>
    typed(Binary(Add, convertTo(a, Long), b), b.ty)
  | Sub if isPointerToComplete(a.ty) && isInteger(b.ty) =>
    typed(Binary(Sub, a, convertTo(b, Long)), a.ty)
  | Sub if isPointerToComplete(a.ty) && a.ty == b.ty => typed(Binary(Sub, a, b), Long)
  | Add | Sub => fail("invalid operands to + or -")
  | Mul | Div | Mod | BitAnd | BitOr | BitXor =>
    if !isArith(a.ty) || !isArith(b.ty) {
      fail("invalid operands to arithmetic operator")
    }
    if op != Mul && op != Div && (!isInteger(a.ty) || !isInteger(b.ty)) {
      fail("operator requires integer operands")
    }
    let t = commonType(a.ty, b.ty)
    typed(Binary(op, convertTo(a, t), convertTo(b, t)), t)
  | Eq | Ne =>
    let t = if isArith(a.ty) && isArith(b.ty) {
      commonType(a.ty, b.ty)
    } else if isPointer(a.ty) || isPointer(b.ty) {
      commonPointerType(a, b)
    } else {
      fail("invalid operands to equality operator")
    }
    typed(Binary(op, convertTo(a, t), convertTo(b, t)), Int)
  | Lt | Le | Gt | Ge =>
    if isArith(a.ty) && isArith(b.ty) {
      let t = commonType(a.ty, b.ty)
      typed(Binary(op, convertTo(a, t), convertTo(b, t)), Int)
    } else if isPointer(a.ty) && a.ty == b.ty {
      typed(Binary(op, a, b), Int)
    } else {
      fail("invalid operands to relational operator")
    }
  | And | Or | Shl | Shr => fail("unreachable")
  }

and tcConvert = (e: exp): exp => {
  let e = tcExp(e)
  switch e.ty {
  | Array(elem, _) => typed(AddrOf(e), Pointer(elem))
  | Struct(tag) | Union(tag) if structs->Dict.get(tag)->Option.isNone =>
    fail("incomplete structure type")
  | _ => e
  }
}

// ---------- initializers ----------

let rec zeroPadded = (inits: array<staticInit>, n) => n > 0 ? inits->Array.concat([ZeroInit(n)]) : inits

and staticInitFor = (t, init): array<staticInit> =>
  switch (t, init) {
  | (Array(elem, n), SingleInit({e: StringLit(bytes)})) if isCharacter(elem) =>
    let len = bytes->Array.length
    let n = n->BigInt.toInt
    if len > n {
      fail("string literal too long for array")
    }
    zeroPadded([StringInit(bytes, len < n)], n - len - 1)
  | (Array(elem, n), CompoundInit(items, _)) =>
    let n = n->BigInt.toInt
    if items->Array.length > n {
      fail("too many initializers")
    }
    let parts = items->Array.flatMap(i => staticInitFor(elem, i))
    zeroPadded(parts, (n - items->Array.length) * size(elem))
  | (Struct(tag), CompoundInit(items, _)) =>
    let def = structs->Dict.get(tag)->Option.getOrThrow
    if items->Array.length > def.members->Array.length {
      fail("too many initializers")
    }
    let out = []
    let pos = ref(0)
    items->Array.forEachWithIndex((i, k) => {
      let m = def.members->Array.getUnsafe(k)
      if m.offset > pos.contents {
        out->Array.push(ZeroInit(m.offset - pos.contents))
      }
      out->Array.pushMany(staticInitFor(m.mty, i))
      pos := m.offset + size(m.mty)
    })
    zeroPadded(out, def.size - pos.contents)
  | (Union(tag), CompoundInit(items, _)) =>
    let def = structs->Dict.get(tag)->Option.getOrThrow
    if items->Array.length > 1 {
      fail("too many initializers for union")
    }
    let m = def.members->Array.getUnsafe(0)
    let first = staticInitFor(m.mty, items->Array.getUnsafe(0))
    zeroPadded(first, def.size - size(m.mty))
  | (Array(_) | Struct(_) | Union(_), SingleInit(_)) => fail("invalid initializer for aggregate")
  | (_, CompoundInit(_)) => fail("compound initializer for scalar")
  | (Pointer(Char), SingleInit({e: StringLit(bytes)})) => [PointerInit(addStringConstant(bytes))]
  | (t, SingleInit(e)) =>
    let e = tcConvert(e)
    if isPointer(t) {
      if !isNullPointerConstant(e) {
        fail("non-constant pointer initializer")
      }
      [IntInit(8, 0n)]
    } else {
      if !isArith(e.ty) {
        fail("invalid static initializer")
      }
      switch fold(e) {
      | Some(v) =>
        switch convertConst(v, t) {
        | DV(f) => [DoubleInit(f)]
        | IV(i) => [IntInit(size(t), i)]
        }
      | None => fail("non-constant static initializer")
      }
    }
  }

let rec tcInit = (t, init) =>
  switch (t, init) {
  | (Array(elem, n), SingleInit({e: StringLit(bytes)} as e)) if isCharacter(elem) =>
    if BigInt.fromInt(bytes->Array.length) > n {
      fail("string literal too long for array")
    }
    SingleInit({...e, ty: t})
  | (Array(elem, n), CompoundInit(items, _)) =>
    if BigInt.fromInt(items->Array.length) > n {
      fail("too many initializers")
    }
    CompoundInit(items->Array.map(i => tcInit(elem, i)), t)
  | (Struct(tag), CompoundInit(items, _)) =>
    let def = structs->Dict.get(tag)->Option.getOrThrow
    if items->Array.length > def.members->Array.length {
      fail("too many initializers")
    }
    CompoundInit(
      items->Array.mapWithIndex((i, k) => tcInit((def.members->Array.getUnsafe(k)).mty, i)),
      t,
    )
  | (Union(tag), CompoundInit(items, _)) =>
    let def = structs->Dict.get(tag)->Option.getOrThrow
    if items->Array.length > 1 {
      fail("too many initializers for union")
    }
    CompoundInit([tcInit((def.members->Array.getUnsafe(0)).mty, items->Array.getUnsafe(0))], t)
  | (Array(_), SingleInit(_)) => fail("invalid array initializer")
  | (_, CompoundInit(_)) => fail("compound initializer for scalar")
  | (t, SingleInit(e)) => SingleInit(convertByAssignment(tcConvert(e), t))
  }

// ---------- declarations ----------

let zeroInitFor = t => [ZeroInit(size(t))]

let tcStructDecl = (d: structDecl) =>
  switch d.members {
  | None => ()
  | Some(ms) =>
    if structs->Dict.get(d.tag)->Option.isSome {
      fail("structure redefinition")
    }
    let seen = Dict.make()
    let offset = ref(0)
    let align = ref(1)
    let members = ms->Array.map(((name, t)) => {
      if seen->Dict.get(name)->Option.isSome {
        fail(`duplicate member '${name}'`)
      }
      seen->Dict.set(name, true)
      validateType(t)
      if !isComplete(t) {
        fail("member has incomplete type")
      }
      let a = alignment(t)
      align := Math.Int.max(align.contents, a)
      let off = if d.isUnion {
        0
      } else {
        let o = (offset.contents + a - 1) / a * a
        offset := o + size(t)
        o
      }
      if d.isUnion {
        offset := Math.Int.max(offset.contents, size(t))
      }
      {mname: name, mty: t, offset: off}
    })
    let a = align.contents
    structs->Dict.set(d.tag, {align: a, size: (offset.contents + a - 1) / a * a, members})
  }

let checkVarType = (t, ~definition) => {
  validateType(t)
  if t == Void {
    fail("variable of void type")
  }
  if definition && !isComplete(t) {
    fail("variable of incomplete type")
  }
}

let tcFileScopeVar = (v: varDecl) => {
  checkVarType(v.vty, ~definition=v.storage != Extern || v.init->Option.isSome)
  let init = switch v.init {
  | Some(i) => Initial(staticInitFor(v.vty, i))
  | None => v.storage == Extern ? NoInitializer : Tentative
  }
  let global = ref(v.storage != Static)
  let init = switch symbols->Dict.get(v.name) {
  | Some({ty, attrs: StaticAttr(oldInit, oldGlobal)}) =>
    if ty != v.vty {
      fail(`conflicting types for '${v.name}'`)
    }
    if v.storage == Extern {
      global := oldGlobal
    } else if oldGlobal != global.contents {
      fail(`conflicting linkage for '${v.name}'`)
    }
    switch (oldInit, init) {
    | (Initial(_), Initial(_)) => fail(`redefinition of '${v.name}'`)
    | (Initial(_), _) => oldInit
    | (_, Initial(_)) => init
    | (Tentative, _) | (_, Tentative) => Tentative
    | _ => NoInitializer
    }
  | Some(_) => fail(`'${v.name}' redeclared as a different kind of symbol`)
  | None => init
  }
  symbols->Dict.set(v.name, {ty: v.vty, attrs: StaticAttr(init, global.contents)})
}

let tcFunDecl = (f: funDecl, ~checkBody) => {
  validateType(f.fty)
  let (params, ret) = switch f.fty {
  | FunType(ps, r) => (ps, r)
  | _ => fail("unreachable")
  }
  switch ret {
  | Array(_) => fail("function returning array")
  | _ => ()
  }
  params->Array.forEach(p =>
    if p == Void {
      fail("void parameter")
    }
  )
  let hasBody = f.body->Option.isSome
  if hasBody {
    if ret != Void && !isComplete(ret) {
      fail("incomplete return type")
    }
    params->Array.forEach(p =>
      if !isComplete(p) {
        fail("incomplete parameter type")
      }
    )
  }
  let global = ref(f.fstorage != Static)
  let defined = ref(hasBody)
  switch symbols->Dict.get(f.fname) {
  | Some({ty, attrs: FunAttr(oldDefined, oldGlobal)}) =>
    if ty != f.fty {
      fail(`incompatible redeclaration of '${f.fname}'`)
    }
    if oldDefined && hasBody {
      fail(`redefinition of '${f.fname}'`)
    }
    if oldGlobal && f.fstorage == Static {
      fail(`static declaration of '${f.fname}' follows non-static`)
    }
    global := oldGlobal
    defined := oldDefined || hasBody
  | Some(_) => fail(`'${f.fname}' redeclared as a function`)
  | None => ()
  }
  symbols->Dict.set(f.fname, {ty: f.fty, attrs: FunAttr(defined.contents, global.contents)})
  switch f.body {
  | Some(body) =>
    f.params->Array.forEachWithIndex((p, i) =>
      symbols->Dict.set(p, {ty: params->Array.getUnsafe(i), attrs: LocalAttr})
    )
    FunDecl({...f, body: Some(checkBody(body, ret))})
  | None => FunDecl(f)
  }
}

// ---------- statements ----------

type switchCtx = {
  stype: ctype,
  cases: array<(option<const>, string)>,
  values: Dict.t<bool>,
}

let caseCounter = ref(0)

let constOfType = (v, t) =>
  switch t {
  | Int => CInt(v)
  | UInt => CUInt(v)
  | Long => CLong(v)
  | _ => CULong(v)
  }

let rec tcStatement = (st, ret, sw: option<switchCtx>): statement => {
  let cond = e => {
    let e = tcConvert(e)
    if !isScalar(e.ty) {
      fail("controlling expression must be scalar")
    }
    e
  }
  let sub = s => tcStatement(s, ret, sw)
  switch st {
  | Return(None) => ret == Void ? st : fail("return without value in non-void function")
  | Return(Some(e)) =>
    if ret == Void {
      fail("return with value in void function")
    }
    Return(Some(convertByAssignment(tcConvert(e), ret)))
  | Expression(e) => Expression(tcConvert(e))
  | If(c, t, e) => If(cond(c), sub(t), e->Option.map(sub))
  | Compound(items) => Compound(tcBlock(items, ret, sw))
  | While(c, body, l) => While(cond(c), sub(body), l)
  | DoWhile(body, c, l) => DoWhile(sub(body), cond(c), l)
  | For(init, c, post, body, l) =>
    let init = switch init {
    | InitDecl(v) =>
      switch tcLocalVar(v) {
      | VarDecl(v) => InitDecl(v)
      | _ => fail("unreachable")
      }
    | InitExp(e) => InitExp(e->Option.map(tcConvert))
    }
    For(init, c->Option.map(cond), post->Option.map(tcConvert), sub(body), l)
  | Break(_) | Continue(_) | Null | Goto(_) => st
  | Labeled(l, s) => Labeled(l, sub(s))
  | Switch(c, body, l, _) =>
    let c = tcConvert(c)
    if !isInteger(c.ty) {
      fail("switch on non-integer")
    }
    let t = promote(c.ty)
    let ctx = {stype: t, cases: [], values: Dict.make()}
    let body = tcStatement(body, ret, Some(ctx))
    Switch(convertTo(c, t), body, l, ctx.cases)
  | Case(e, s, l) =>
    let ctx = sw->Option.getOrThrow
    let e = tcConvert(e)
    if !isInteger(e.ty) {
      fail("case label must be an integer constant")
    }
    let v = switch fold(e) {
    | Some(v) =>
      switch convertConst(v, ctx.stype) {
      | IV(i) => i
      | DV(_) => fail("non-integer case")
      }
    | None => fail("case label is not a constant")
    }
    let key = v->BigInt.toString
    if ctx.values->Dict.get(key)->Option.isSome {
      fail("duplicate case value")
    }
    ctx.values->Dict.set(key, true)
    caseCounter := caseCounter.contents + 1
    let label = `${l}.case${caseCounter.contents->Int.toString}`
    ctx.cases->Array.push((Some(constOfType(v, ctx.stype)), label))
    Case(e, sub(s), label)
  | Default(s, l) =>
    let ctx = sw->Option.getOrThrow
    if ctx.values->Dict.get("default")->Option.isSome {
      fail("duplicate default")
    }
    ctx.values->Dict.set("default", true)
    let label = `${l}.default`
    ctx.cases->Array.push((None, label))
    Default(sub(s), label)
  }
}

and tcBlock = (items, ret, sw) =>
  items->Array.map(item =>
    switch item {
    | S(s) => S(tcStatement(s, ret, sw))
    | D(d) => D(tcLocalDecl(d))
    }
  )

and tcLocalDecl = d =>
  switch d {
  | VarDecl(v) => tcLocalVar(v)
  | FunDecl(f) => tcFunDecl(f, ~checkBody=(_, _) => fail("unreachable"))
  | StructDecl(s) =>
    tcStructDecl(s)
    d
  }

and tcLocalVar = (v: varDecl) =>
  switch v.storage {
  | Extern =>
    checkVarType(v.vty, ~definition=false)
    if v.init->Option.isSome {
      fail("initializer on local extern declaration")
    }
    switch symbols->Dict.get(v.name) {
    | Some({ty: FunType(_)}) => fail(`'${v.name}' redeclared as a variable`)
    | Some({ty}) if ty != v.vty => fail(`conflicting types for '${v.name}'`)
    | Some(_) => ()
    | None => symbols->Dict.set(v.name, {ty: v.vty, attrs: StaticAttr(NoInitializer, true)})
    }
    VarDecl(v)
  | Static =>
    checkVarType(v.vty, ~definition=true)
    let init = switch v.init {
    | Some(i) => staticInitFor(v.vty, i)
    | None => zeroInitFor(v.vty)
    }
    symbols->Dict.set(v.name, {ty: v.vty, attrs: StaticAttr(Initial(init), false)})
    VarDecl({...v, init: None})
  | NoStorage =>
    checkVarType(v.vty, ~definition=true)
    symbols->Dict.set(v.name, {ty: v.vty, attrs: LocalAttr})
    VarDecl({...v, init: v.init->Option.map(i => tcInit(v.vty, i))})
  }

let typecheck = (prog: program): program =>
  prog->Array.map(d =>
    switch d {
    | FunDecl(f) =>
      tcFunDecl(f, ~checkBody=(body, ret) => tcBlock(body, ret, None))
    | VarDecl(v) =>
      tcFileScopeVar(v)
      d
    | StructDecl(s) =>
      tcStructDecl(s)
      d
    }
  )
