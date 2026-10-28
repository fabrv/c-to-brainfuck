// Identifier resolution: gives every local variable and struct tag a unique
// name, checks goto labels, and annotates break/continue/case/default with the
// label of their enclosing loop or switch.
open Ast

type idEntry = {unique: string, hasLinkage: bool}
type tagEntry = {utag: string, isUnion: bool}
type scope = {ids: Dict.t<idEntry>, tags: Dict.t<tagEntry>}

let counter = ref(0)
let fresh = name => {
  counter := counter.contents + 1
  `${name}.${counter.contents->Int.toString}`
}

let newScope = () => {ids: Dict.make(), tags: Dict.make()}

let rec lookup = (scopes: list<scope>, f) =>
  switch scopes {
  | list{} => None
  | list{s, ...rest} =>
    switch f(s) {
    | Some(x) => Some(x)
    | None => lookup(rest, f)
    }
  }

let rec resolveType = (scopes, t) =>
  switch t {
  | Struct(tag) | Union(tag) =>
    let isUnion = switch t {
    | Union(_) => true
    | _ => false
    }
    switch lookup(scopes, s => s.tags->Dict.get(tag)) {
    | Some({utag, isUnion: u}) =>
      if u != isUnion {
        fail(`tag '${tag}' was declared as a different kind of type`)
      }
      isUnion ? Union(utag) : Struct(utag)
    | None => fail(`undeclared structure tag '${tag}'`)
    }
  | Pointer(t) => Pointer(resolveType(scopes, t))
  | Array(t, n) => Array(resolveType(scopes, t), n)
  | FunType(ps, r) => FunType(ps->Array.map(p => resolveType(scopes, p)), resolveType(scopes, r))
  | t => t
  }

let rec resolveExp = (scopes, e: exp): exp => {
  let r = resolveExp(scopes, ...)
  let e' = switch e.e {
  | Constant(_) | StringLit(_) => e.e
  | Var(name) =>
    switch lookup(scopes, s => s.ids->Dict.get(name)) {
    | Some({unique}) => Var(unique)
    | None => fail(`undeclared variable '${name}'`)
    }
  | Cast(t, x) => Cast(resolveType(scopes, t), r(x))
  | Unary(op, x) => Unary(op, r(x))
  | Binary(op, a, b) => Binary(op, r(a), r(b))
  | Assign(a, b) => Assign(r(a), r(b))
  | CompoundAssign(op, a, b, t) => CompoundAssign(op, r(a), r(b), t)
  | Conditional(a, b, c) => Conditional(r(a), r(b), r(c))
  | FunCall(name, args) =>
    switch lookup(scopes, s => s.ids->Dict.get(name)) {
    | Some({unique}) => FunCall(unique, args->Array.map(r))
    | None => fail(`undeclared function '${name}'`)
    }
  | Deref(x) => Deref(r(x))
  | AddrOf(x) => AddrOf(r(x))
  | Subscript(a, b) => Subscript(r(a), r(b))
  | SizeOf(x) => SizeOf(r(x))
  | SizeOfT(t) => SizeOfT(resolveType(scopes, t))
  | Dot(x, m) => Dot(r(x), m)
  | Arrow(x, m) => Arrow(r(x), m)
  }
  {...e, e: e'}
}

let rec resolveInit = (scopes, i) =>
  switch i {
  | SingleInit(e) => SingleInit(resolveExp(scopes, e))
  | CompoundInit(items, t) => CompoundInit(items->Array.map(x => resolveInit(scopes, x)), t)
  }

let resolveStructDecl = (scopes: list<scope>, d: structDecl) => {
  let current = scopes->List.headExn
  let utag = switch current.tags->Dict.get(d.tag) {
  | Some({utag, isUnion}) =>
    if isUnion != d.isUnion {
      fail(`tag '${d.tag}' redeclared as a different kind`)
    }
    utag
  | None =>
    let u = fresh(d.tag)
    current.tags->Dict.set(d.tag, {utag: u, isUnion: d.isUnion})
    u
  }
  let members =
    d.members->Option.map(ms =>
      ms->Array.map(((name, t)) => (name, resolveType(scopes, t)))
    )
  {...d, tag: utag, members}
}

let declareFileScope = (scopes: list<scope>, name) => {
  let current = scopes->List.headExn
  current.ids->Dict.set(name, {unique: name, hasLinkage: true})
}

let checkDuplicateParams = (f: funDecl) => {
  let seen = Dict.make()
  f.params->Array.forEach(p => {
    if seen->Dict.get(p)->Option.isSome {
      fail(`duplicate parameter '${p}'`)
    }
    seen->Dict.set(p, true)
  })
}

let resolveLocalVar = (scopes: list<scope>, v: varDecl) => {
  let current = scopes->List.headExn
  switch current.ids->Dict.get(v.name) {
  | Some(prev) if !(prev.hasLinkage && v.storage == Extern) =>
    fail(`conflicting local declarations of '${v.name}'`)
  | _ => ()
  }
  if v.storage == Extern {
    current.ids->Dict.set(v.name, {unique: v.name, hasLinkage: true})
    {...v, vty: resolveType(scopes, v.vty)}
  } else {
    let unique = fresh(v.name)
    current.ids->Dict.set(v.name, {unique, hasLinkage: false})
    {
      ...v,
      name: unique,
      vty: resolveType(scopes, v.vty),
      init: v.init->Option.map(i => resolveInit(scopes, i)),
    }
  }
}

// ----- statements -----

type ctx = {
  scopes: list<scope>,
  fname: string,
  loop: option<string>, // innermost loop (for continue)
  breakable: option<string>, // innermost loop or switch (for break)
  switchLabel: option<string>,
}

let rec resolveStatement = (ctx: ctx, st: statement): statement => {
  let re = resolveExp(ctx.scopes, ...)
  switch st {
  | Return(e) => Return(e->Option.map(re))
  | Expression(e) => Expression(re(e))
  | If(c, t, e) =>
    If(re(c), resolveStatement(ctx, t), e->Option.map(s => resolveStatement(ctx, s)))
  | Compound(items) => Compound(resolveBlock({...ctx, scopes: list{newScope(), ...ctx.scopes}}, items))
  | Break(_) =>
    switch ctx.breakable {
    | Some(l) => Break(l)
    | None => fail("break statement outside of loop or switch")
    }
  | Continue(_) =>
    switch ctx.loop {
    | Some(l) => Continue(l)
    | None => fail("continue statement outside of loop")
    }
  | While(c, body, _) =>
    let l = fresh("loop")
    let inner = {...ctx, loop: Some(l), breakable: Some(l)}
    While(re(c), resolveStatement(inner, body), l)
  | DoWhile(body, c, _) =>
    let l = fresh("loop")
    let inner = {...ctx, loop: Some(l), breakable: Some(l)}
    DoWhile(resolveStatement(inner, body), re(c), l)
  | For(init, c, post, body, _) =>
    let l = fresh("loop")
    let scopes = list{newScope(), ...ctx.scopes}
    let init = switch init {
    | InitDecl(v) =>
      if v.storage != NoStorage {
        fail("storage class in for loop initializer")
      }
      InitDecl(resolveLocalVar(scopes, v))
    | InitExp(e) => InitExp(e->Option.map(resolveExp(scopes, ...)))
    }
    let inner = {...ctx, scopes, loop: Some(l), breakable: Some(l)}
    For(
      init,
      c->Option.map(resolveExp(scopes, ...)),
      post->Option.map(resolveExp(scopes, ...)),
      resolveStatement(inner, body),
      l,
    )
  | Null => Null
  | Goto(label) => Goto(`${ctx.fname}..${label}`)
  | Labeled(label, s) => Labeled(`${ctx.fname}..${label}`, resolveStatement(ctx, s))
  | Switch(c, body, _, _) =>
    let l = fresh("switch")
    let inner = {...ctx, breakable: Some(l), switchLabel: Some(l)}
    Switch(re(c), resolveStatement(inner, body), l, [])
  | Case(e, s, _) =>
    switch ctx.switchLabel {
    | Some(l) => Case(re(e), resolveStatement(ctx, s), l)
    | None => fail("case outside of switch")
    }
  | Default(s, _) =>
    switch ctx.switchLabel {
    | Some(l) => Default(resolveStatement(ctx, s), l)
    | None => fail("default outside of switch")
    }
  }
}

and resolveBlock = (ctx, items) =>
  items->Array.map(item =>
    switch item {
    | S(s) => S(resolveStatement(ctx, s))
    | D(d) => D(resolveLocalDecl(ctx, d))
    }
  )

and resolveLocalDecl = (ctx, d) =>
  switch d {
  | VarDecl(v) => VarDecl(resolveLocalVar(ctx.scopes, v))
  | FunDecl(f) =>
    if f.body->Option.isSome {
      fail("nested function definitions are not allowed")
    }
    if f.fstorage == Static {
      fail("static block-scope function declaration")
    }
    checkDuplicateParams(f)
    let current = ctx.scopes->List.headExn
    switch current.ids->Dict.get(f.fname) {
    | Some(prev) if !prev.hasLinkage => fail(`'${f.fname}' redeclared as a function`)
    | _ => ()
    }
    declareFileScope(ctx.scopes, f.fname)
    FunDecl({...f, fty: resolveType(ctx.scopes, f.fty)})
  | StructDecl(s) => StructDecl(resolveStructDecl(ctx.scopes, s))
  }

// ----- goto label validation -----

let rec collectLabels = (st, defined: Dict.t<bool>, used: array<string>) =>
  switch st {
  | Labeled(l, s) =>
    if defined->Dict.get(l)->Option.isSome {
      fail(`duplicate label '${l}'`)
    }
    defined->Dict.set(l, true)
    collectLabels(s, defined, used)
  | Goto(l) => used->Array.push(l)
  | If(_, t, e) =>
    collectLabels(t, defined, used)
    e->Option.forEach(s => collectLabels(s, defined, used))
  | Compound(items) =>
    items->Array.forEach(i =>
      switch i {
      | S(s) => collectLabels(s, defined, used)
      | D(_) => ()
      }
    )
  | While(_, s, _) | DoWhile(s, _, _) | For(_, _, _, s, _) | Switch(_, s, _, _) | Case(_, s, _)
  | Default(s, _) =>
    collectLabels(s, defined, used)
  | Return(_) | Expression(_) | Break(_) | Continue(_) | Null => ()
  }

let resolveFunction = (scopes: list<scope>, f: funDecl) => {
  let current = scopes->List.headExn
  switch current.ids->Dict.get(f.fname) {
  | Some(prev) if !prev.hasLinkage => fail(`'${f.fname}' redeclared`)
  | _ => ()
  }
  declareFileScope(scopes, f.fname)
  let fty = resolveType(scopes, f.fty)
  checkDuplicateParams(f)
  switch f.body {
  | None => FunDecl({...f, fty})
  | Some(body) =>
    let inner = list{newScope(), ...scopes}
    let paramScope = inner->List.headExn
    let params = f.params->Array.map(p => {
      if paramScope.ids->Dict.get(p)->Option.isSome {
        fail(`duplicate parameter '${p}'`)
      }
      let u = fresh(p)
      paramScope.ids->Dict.set(p, {unique: u, hasLinkage: false})
      u
    })
    let ctx = {scopes: inner, fname: f.fname, loop: None, breakable: None, switchLabel: None}
    let body = resolveBlock(ctx, body)
    let defined = Dict.make()
    let used = []
    collectLabels(Compound(body), defined, used)
    used->Array.forEach(l =>
      if defined->Dict.get(l)->Option.isNone {
        fail(`undefined label '${l}'`)
      }
    )
    FunDecl({...f, fty, params, body: Some(body)})
  }
}

let resolve = (prog: program): program => {
  let scopes = list{newScope()}
  prog->Array.map(d =>
    switch d {
    | FunDecl(f) => resolveFunction(scopes, f)
    | VarDecl(v) =>
      declareFileScope(scopes, v.name)
      VarDecl({
        ...v,
        vty: resolveType(scopes, v.vty),
        init: v.init->Option.map(i => resolveInit(scopes, i)),
      })
    | StructDecl(s) => StructDecl(resolveStructDecl(scopes, s))
    }
  )
}
