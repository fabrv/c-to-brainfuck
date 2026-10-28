open Ast
module L = Lexer

type state = {tokens: array<L.token>, mutable pos: int}

let peekAt = (s, k) => s.tokens->Array.get(s.pos + k)
let peek = s => peekAt(s, 0)
let advance = s => s.pos = s.pos + 1
let next = s => {
  let t = peek(s)
  advance(s)
  switch t {
  | Some(t) => t
  | None => fail("unexpected end of input")
  }
}
let isPunct = (s, p) => peek(s) == Some(L.Punct(p))
let expectPunct = (s, p) =>
  switch next(s) {
  | L.Punct(q) if q == p => ()
  | t => fail(`expected '${p}' but found '${t->L.tokenToString}'`)
  }
let accept = (s, p) =>
  if isPunct(s, p) {
    advance(s)
    true
  } else {
    false
  }
let expectIdent = s =>
  switch next(s) {
  | L.Identifier(name) => name
  | t => fail(`expected identifier but found '${t->L.tokenToString}'`)
  }

// ---------- types ----------

let isTypeSpecifier = (t: option<L.token>) =>
  switch t {
  | Some(KwInt | KwLong | KwUnsigned | KwSigned | KwDouble | KwChar | KwVoid | KwStruct | KwUnion) =>
    true
  | _ => false
  }
let isSpecifier = t =>
  isTypeSpecifier(t) ||
  switch t {
  | Some(KwStatic | KwExtern) => true
  | _ => false
  }

type spec = Basic(string) | Tagged(bool, string) // isUnion, tag

let resolveType = (specs: array<spec>): ctype => {
  let count = w => specs->Array.filter(s => s == Basic(w))->Array.length
  let tagged = specs->Array.filterMap(s =>
    switch s {
    | Tagged(u, t) => Some((u, t))
    | _ => None
    }
  )
  let n = specs->Array.length
  switch tagged {
  | [(isUnion, tag)] if n == 1 => isUnion ? Union(tag) : Struct(tag)
  | [] =>
    if n == 0 {
      fail("missing type specifier")
    }
    ["int", "long", "unsigned", "signed", "double", "char", "void"]->Array.forEach(w =>
      if count(w) > 1 {
        fail(`duplicate type specifier '${w}'`)
      }
    )
    if count("signed") > 0 && count("unsigned") > 0 {
      fail("both signed and unsigned")
    }
    if count("void") > 0 {
      n == 1 ? Void : fail("invalid type specifier with void")
    } else if count("double") > 0 {
      n == 1 ? Double : fail("invalid type specifier with double")
    } else if count("char") > 0 {
      if count("int") > 0 || count("long") > 0 {
        fail("invalid type specifier with char")
      }
      count("unsigned") > 0 ? UChar : count("signed") > 0 ? SChar : Char
    } else if count("unsigned") > 0 {
      count("long") > 0 ? ULong : UInt
    } else if count("long") > 0 {
      Long
    } else {
      Int
    }
  | _ => fail("invalid type specifiers")
  }
}

let parseConstValue = (digits, suffix) => {
  let v = BigInt.fromString(digits)->Option.getOr(0n)
  let intMax = 2147483647n
  let longMax = 9223372036854775807n
  let uintMax = 4294967295n
  let ulongMax = 18446744073709551615n
  switch suffix {
  | "" =>
    if v <= intMax {
      CInt(v)
    } else if v <= longMax {
      CLong(v)
    } else {
      fail("integer constant too large")
    }
  | "l" => v <= longMax ? CLong(v) : fail("integer constant too large")
  | "u" =>
    if v <= uintMax {
      CUInt(v)
    } else if v <= ulongMax {
      CULong(v)
    } else {
      fail("integer constant too large")
    }
  | _ => v <= ulongMax ? CULong(v) : fail("integer constant too large")
  }
}

type rec declarator =
  | Ident(string)
  | PointerD(declarator)
  | ArrayD(declarator, bigint)
  | FunD(array<(ctype, declarator)>, declarator)

type rec abstractDeclarator =
  | AbsBase
  | AbsPointer(abstractDeclarator)
  | AbsArray(abstractDeclarator, bigint)

let parseArraySize = s => {
  let size = switch next(s) {
  | L.IntConst(d, suf) =>
    switch parseConstValue(d, suf) {
    | CInt(v) | CLong(v) | CUInt(v) | CULong(v) => v
    | _ => 0n
    }
  | L.CharConst(c) => BigInt.fromInt(c)
  | _ => fail("array size must be an integer constant")
  }
  expectPunct(s, "]")
  if size <= 0n {
    fail("array size must be positive")
  }
  size
}

let rec parseSpecifiers = (s, ~allowStorage: bool) => {
  let specs = []
  let storage = ref(None)
  let continue = ref(true)
  while continue.contents {
    switch peek(s) {
    | Some(KwInt) => specs->Array.push(Basic("int"))
    | Some(KwLong) => specs->Array.push(Basic("long"))
    | Some(KwUnsigned) => specs->Array.push(Basic("unsigned"))
    | Some(KwSigned) => specs->Array.push(Basic("signed"))
    | Some(KwDouble) => specs->Array.push(Basic("double"))
    | Some(KwChar) => specs->Array.push(Basic("char"))
    | Some(KwVoid) => specs->Array.push(Basic("void"))
    | Some((KwStruct | KwUnion) as kw) =>
      advance(s)
      let tag = expectIdent(s)
      specs->Array.push(Tagged(kw == KwUnion, tag))
      s.pos = s.pos - 1
    | Some((KwStatic | KwExtern) as kw) =>
      if !allowStorage || storage.contents->Option.isSome {
        fail("unexpected storage class")
      }
      storage := Some(kw == KwStatic ? Static : Extern)
    | _ => continue := false
    }
    if continue.contents {
      advance(s)
    }
  }
  (specs, storage.contents->Option.getOr(NoStorage))
}

and parseTypeName = s => {
  let (specs, _) = parseSpecifiers(s, ~allowStorage=false)
  let base = resolveType(specs)
  applyAbstract(parseAbstract(s), base)
}

and parseAbstract = s =>
  if accept(s, "*") {
    AbsPointer(parseAbstract(s))
  } else {
    let inner = if isPunct(s, "(") && (peekAt(s, 1) == Some(L.Punct("*")) || peekAt(s, 1) == Some(L.Punct("(")) || peekAt(s, 1) == Some(L.Punct("["))) {
      advance(s)
      let d = parseAbstract(s)
      expectPunct(s, ")")
      d
    } else {
      AbsBase
    }
    let d = ref(inner)
    while accept(s, "[") {
      d := AbsArray(d.contents, parseArraySize(s))
    }
    d.contents
  }

and applyAbstract = (d, base) =>
  switch d {
  | AbsBase => base
  | AbsPointer(d) => applyAbstract(d, Pointer(base))
  | AbsArray(d, n) => applyAbstract(d, Array(base, n))
  }

and parseDeclarator = s =>
  if accept(s, "*") {
    PointerD(parseDeclarator(s))
  } else {
    let simple = if accept(s, "(") {
      let d = parseDeclarator(s)
      expectPunct(s, ")")
      d
    } else {
      Ident(expectIdent(s))
    }
    if isPunct(s, "(") {
      advance(s)
      let params = if peek(s) == Some(KwVoid) && peekAt(s, 1) == Some(L.Punct(")")) {
        advance(s)
        []
      } else {
        let ps = []
        let continue = ref(true)
        while continue.contents {
          let (specs, _) = parseSpecifiers(s, ~allowStorage=false)
          let base = resolveType(specs)
          ps->Array.push((base, parseDeclarator(s)))
          continue := accept(s, ",")
        }
        ps
      }
      expectPunct(s, ")")
      FunD(params, simple)
    } else {
      let d = ref(simple)
      while accept(s, "[") {
        d := ArrayD(d.contents, parseArraySize(s))
      }
      d.contents
    }
  }

// Returns (name, type, parameter names)
let rec processDeclarator = (d, base) =>
  switch d {
  | Ident(name) => (name, base, [])
  | PointerD(d) => processDeclarator(d, Pointer(base))
  | ArrayD(d, n) => processDeclarator(d, Array(base, n))
  | FunD(params, Ident(name)) =>
    let names = []
    let types = params->Array.map(((pbase, pd)) => {
      let (pname, pty, _) = processDeclarator(pd, pbase)
      switch pty {
      | FunType(_) => fail("function pointer parameters are not supported")
      | _ => ()
      }
      names->Array.push(pname)
      switch pty {
      | Array(Void, _) => fail("array of void")
      | _ => ()
      }
      switch pty {
      | Array(t, _) => Pointer(t)
      | t => t
      }
    })
    (name, FunType(types, base), names)
  | FunD(_) => fail("can't apply additional type derivations to a function type")
  }

// ---------- expressions ----------

let binaryPrec = (t: option<L.token>) =>
  switch t {
  | Some(Punct(p)) =>
    switch p {
    | "*" | "/" | "%" => Some(50)
    | "+" | "-" => Some(45)
    | "<<" | ">>" => Some(40)
    | "<" | "<=" | ">" | ">=" => Some(35)
    | "==" | "!=" => Some(30)
    | "&" => Some(25)
    | "^" => Some(20)
    | "|" => Some(15)
    | "&&" => Some(10)
    | "||" => Some(5)
    | "?" => Some(3)
    | "=" | "+=" | "-=" | "*=" | "/=" | "%=" | "&=" | "|=" | "^=" | "<<=" | ">>=" => Some(1)
    | _ => None
    }
  | _ => None
  }

let binop = p =>
  switch p {
  | "*" => Mul
  | "/" => Div
  | "%" => Mod
  | "+" => Add
  | "-" => Sub
  | "<<" => Shl
  | ">>" => Shr
  | "<" => Lt
  | "<=" => Le
  | ">" => Gt
  | ">=" => Ge
  | "==" => Eq
  | "!=" => Ne
  | "&" => BitAnd
  | "^" => BitXor
  | "|" => BitOr
  | "&&" => And
  | "||" => Or
  | _ => fail(`unknown operator ${p}`)
  }

let rec parseExp = (s, minPrec) => {
  let left = ref(parseCast(s))
  let continue = ref(true)
  while continue.contents {
    switch binaryPrec(peek(s)) {
    | Some(prec) if prec >= minPrec =>
      switch next(s) {
      | Punct("=") => left := mk(Assign(left.contents, parseExp(s, prec)))
      | Punct("?") =>
        let middle = parseExp(s, 0)
        expectPunct(s, ":")
        left := mk(Conditional(left.contents, middle, parseExp(s, prec)))
      | Punct(p) if prec == 1 =>
        let op = binop(p->String.slice(~start=0, ~end=p->String.length - 1))
        left := mk(CompoundAssign(op, left.contents, parseExp(s, prec), Void))
      | Punct(p) => left := mk(Binary(binop(p), left.contents, parseExp(s, prec + 1)))
      | _ => ()
      }
    | _ => continue := false
    }
  }
  left.contents
}

and parseCast = s =>
  if isPunct(s, "(") && isTypeSpecifier(peekAt(s, 1)) {
    advance(s)
    let t = parseTypeName(s)
    expectPunct(s, ")")
    mk(Cast(t, parseCast(s)))
  } else {
    parseUnary(s)
  }

and parseUnary = s =>
  switch peek(s) {
  | Some(Punct("-")) =>
    advance(s)
    mk(Unary(Negate, parseCast(s)))
  | Some(Punct("~")) =>
    advance(s)
    mk(Unary(Complement, parseCast(s)))
  | Some(Punct("!")) =>
    advance(s)
    mk(Unary(Not, parseCast(s)))
  | Some(Punct("++")) =>
    advance(s)
    mk(Unary(PreInc, parseCast(s)))
  | Some(Punct("--")) =>
    advance(s)
    mk(Unary(PreDec, parseCast(s)))
  | Some(Punct("*")) =>
    advance(s)
    mk(Deref(parseCast(s)))
  | Some(Punct("&")) =>
    advance(s)
    mk(AddrOf(parseCast(s)))
  | Some(KwSizeof) =>
    advance(s)
    if isPunct(s, "(") && isTypeSpecifier(peekAt(s, 1)) {
      advance(s)
      let t = parseTypeName(s)
      expectPunct(s, ")")
      mk(SizeOfT(t))
    } else {
      mk(SizeOf(parseUnary(s)))
    }
  | _ => parsePostfix(s)
  }

and parsePostfix = s => {
  let e = ref(parsePrimary(s))
  let continue = ref(true)
  while continue.contents {
    switch peek(s) {
    | Some(Punct("[")) =>
      advance(s)
      let idx = parseExp(s, 0)
      expectPunct(s, "]")
      e := mk(Subscript(e.contents, idx))
    | Some(Punct(".")) =>
      advance(s)
      e := mk(Dot(e.contents, expectIdent(s)))
    | Some(Punct("->")) =>
      advance(s)
      e := mk(Arrow(e.contents, expectIdent(s)))
    | Some(Punct("++")) =>
      advance(s)
      e := mk(Unary(PostInc, e.contents))
    | Some(Punct("--")) =>
      advance(s)
      e := mk(Unary(PostDec, e.contents))
    | _ => continue := false
    }
  }
  e.contents
}

and parsePrimary = s =>
  switch next(s) {
  | IntConst(d, suf) => mk(Constant(parseConstValue(d, suf)))
  | CharConst(c) => mk(Constant(CInt(BigInt.fromInt(c))))
  | FloatConst(f) => mk(Constant(CDouble(f)))
  | StringLit(bytes) =>
    let all = ref(bytes)
    let continue = ref(true)
    while continue.contents {
      switch peek(s) {
      | Some(StringLit(more)) =>
        advance(s)
        all := all.contents->Array.concat(more)
      | _ => continue := false
      }
    }
    mk(StringLit(all.contents))
  | Identifier(name) =>
    if accept(s, "(") {
      let args = []
      if !accept(s, ")") {
        let continue = ref(true)
        while continue.contents {
          args->Array.push(parseExp(s, 1))
          continue := accept(s, ",")
        }
        expectPunct(s, ")")
      }
      mk(FunCall(name, args))
    } else {
      mk(Var(name))
    }
  | Punct("(") =>
    let e = parseExp(s, 0)
    expectPunct(s, ")")
    e
  | t => fail(`unexpected token '${t->L.tokenToString}' in expression`)
  }

// ---------- declarations & statements ----------

let rec parseInitializer = s =>
  if accept(s, "{") {
    let items = []
    let continue = ref(true)
    while continue.contents {
      items->Array.push(parseInitializer(s))
      if accept(s, ",") {
        continue := !isPunct(s, "}")
      } else {
        continue := false
      }
    }
    expectPunct(s, "}")
    if items->Array.length == 0 {
      fail("empty initializer list")
    }
    CompoundInit(items, Void)
  } else {
    SingleInit(parseExp(s, 1))
  }

let parseStructDecl = (s, isUnion, tag) => {
  // `{` already consumed
  let members = []
  while !accept(s, "}") {
    let (specs, _) = parseSpecifiers(s, ~allowStorage=false)
    let base = resolveType(specs)
    let (name, ty, _) = processDeclarator(parseDeclarator(s), base)
    switch ty {
    | FunType(_) => fail("struct member can't be a function")
    | _ => ()
    }
    expectPunct(s, ";")
    members->Array.push((name, ty))
  }
  if members->Array.length == 0 {
    fail("struct must have at least one member")
  }
  expectPunct(s, ";")
  StructDecl({tag, isUnion, members: Some(members)})
}

let rec parseDeclaration = (s): decl => {
  // struct/union declaration: `struct tag;` or `struct tag { ... };`
  switch (peek(s), peekAt(s, 1), peekAt(s, 2)) {
  | (Some((KwStruct | KwUnion) as kw), Some(Identifier(tag)), Some(Punct("{"))) =>
    s.pos = s.pos + 3
    parseStructDecl(s, kw == KwUnion, tag)
  | (Some((KwStruct | KwUnion) as kw), Some(Identifier(tag)), Some(Punct(";"))) =>
    s.pos = s.pos + 3
    StructDecl({tag, isUnion: kw == KwUnion, members: None})
  | _ =>
    let (specs, storage) = parseSpecifiers(s, ~allowStorage=true)
    let base = resolveType(specs)
    let (name, ty, params) = processDeclarator(parseDeclarator(s), base)
    switch ty {
    | FunType(_) =>
      let body = if accept(s, ";") {
        None
      } else {
        expectPunct(s, "{")
        Some(parseBlockBody(s))
      }
      FunDecl({fname: name, params, body, fty: ty, fstorage: storage})
    | _ =>
      let init = accept(s, "=") ? Some(parseInitializer(s)) : None
      expectPunct(s, ";")
      VarDecl({name, init, vty: ty, storage})
    }
  }
}

and parseBlockBody = s => {
  let items = []
  while !accept(s, "}") {
    items->Array.push(parseBlockItem(s))
  }
  items
}

and parseBlockItem = s =>
  if isSpecifier(peek(s)) {
    D(parseDeclaration(s))
  } else {
    S(parseStatement(s))
  }

and parseOptExp = (s, terminator) =>
  if accept(s, terminator) {
    None
  } else {
    let e = parseExp(s, 0)
    expectPunct(s, terminator)
    Some(e)
  }

and parseStatement = s =>
  switch (peek(s), peekAt(s, 1)) {
  | (Some(KwReturn), _) =>
    advance(s)
    Return(parseOptExp(s, ";"))
  | (Some(KwIf), _) =>
    advance(s)
    expectPunct(s, "(")
    let cond = parseExp(s, 0)
    expectPunct(s, ")")
    let then_ = parseStatement(s)
    let else_ = peek(s) == Some(KwElse) ? {
        advance(s)
        Some(parseStatement(s))
      } : None
    If(cond, then_, else_)
  | (Some(Punct("{")), _) =>
    advance(s)
    Compound(parseBlockBody(s))
  | (Some(KwBreak), _) =>
    advance(s)
    expectPunct(s, ";")
    Break("")
  | (Some(KwContinue), _) =>
    advance(s)
    expectPunct(s, ";")
    Continue("")
  | (Some(KwWhile), _) =>
    advance(s)
    expectPunct(s, "(")
    let cond = parseExp(s, 0)
    expectPunct(s, ")")
    While(cond, parseStatement(s), "")
  | (Some(KwDo), _) =>
    advance(s)
    let body = parseStatement(s)
    if next(s) != KwWhile {
      fail("expected while")
    }
    expectPunct(s, "(")
    let cond = parseExp(s, 0)
    expectPunct(s, ")")
    expectPunct(s, ";")
    DoWhile(body, cond, "")
  | (Some(KwFor), _) =>
    advance(s)
    expectPunct(s, "(")
    let init = if isSpecifier(peek(s)) {
      switch parseDeclaration(s) {
      | VarDecl(v) => InitDecl(v)
      | _ => fail("for loop initializer must be a variable declaration")
      }
    } else {
      InitExp(parseOptExp(s, ";"))
    }
    let cond = parseOptExp(s, ";")
    let post = parseOptExp(s, ")")
    For(init, cond, post, parseStatement(s), "")
  | (Some(Punct(";")), _) =>
    advance(s)
    Null
  | (Some(KwGoto), _) =>
    advance(s)
    let label = expectIdent(s)
    expectPunct(s, ";")
    Goto(label)
  | (Some(Identifier(label)), Some(Punct(":"))) =>
    s.pos = s.pos + 2
    Labeled(label, parseStatement(s))
  | (Some(KwSwitch), _) =>
    advance(s)
    expectPunct(s, "(")
    let cond = parseExp(s, 0)
    expectPunct(s, ")")
    Switch(cond, parseStatement(s), "", [])
  | (Some(KwCase), _) =>
    advance(s)
    let e = parseExp(s, 0)
    expectPunct(s, ":")
    Case(e, parseStatement(s), "")
  | (Some(KwDefault), _) =>
    advance(s)
    expectPunct(s, ":")
    Default(parseStatement(s), "")
  | _ =>
    let e = parseExp(s, 0)
    expectPunct(s, ";")
    Expression(e)
  }

let parse = (tokens: array<L.token>): program => {
  let s = {tokens, pos: 0}
  let decls = []
  while s.pos < tokens->Array.length {
    decls->Array.push(parseDeclaration(s))
  }
  decls
}
