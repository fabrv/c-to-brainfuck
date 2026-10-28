type rec ctype =
  | Char
  | SChar
  | UChar
  | Int
  | Long
  | UInt
  | ULong
  | Double
  | Void
  | Pointer(ctype)
  | Array(ctype, bigint)
  | FunType(array<ctype>, ctype)
  | Struct(string) // unique tag after resolution
  | Union(string)

type const =
  | CInt(bigint)
  | CLong(bigint)
  | CUInt(bigint)
  | CULong(bigint)
  | CDouble(float)
  | CChar(bigint)
  | CUChar(bigint)

type unop = Negate | Complement | Not | PreInc | PreDec | PostInc | PostDec

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | And
  | Or
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | BitAnd
  | BitOr
  | BitXor
  | Shl
  | Shr

type rec exp = {e: expr, ty: ctype}
and expr =
  | Constant(const)
  | StringLit(array<int>)
  | Var(string)
  | Cast(ctype, exp)
  | Unary(unop, exp)
  | Binary(binop, exp, exp)
  | Assign(exp, exp)
  // lhs op= rhs, computed in `common` type (filled in by the type checker)
  | CompoundAssign(binop, exp, exp, ctype)
  | Conditional(exp, exp, exp)
  | FunCall(string, array<exp>)
  | Deref(exp)
  | AddrOf(exp)
  | Subscript(exp, exp)
  | SizeOf(exp)
  | SizeOfT(ctype)
  | Dot(exp, string)
  | Arrow(exp, string)

// Untyped expressions use Void as a placeholder type.
let mk = e => {e, ty: Void}

type rec initializer =
  | SingleInit(exp)
  | CompoundInit(array<initializer>, ctype)

type storage = NoStorage | Static | Extern

type varDecl = {
  name: string,
  init: option<initializer>,
  vty: ctype,
  storage: storage,
}

type rec funDecl = {
  fname: string,
  params: array<string>,
  body: option<array<blockItem>>,
  fty: ctype,
  fstorage: storage,
}

and structDecl = {
  tag: string,
  isUnion: bool,
  members: option<array<(string, ctype)>>,
}

and decl =
  | VarDecl(varDecl)
  | FunDecl(funDecl)
  | StructDecl(structDecl)

and forInit = InitDecl(varDecl) | InitExp(option<exp>)

and statement =
  | Return(option<exp>)
  | Expression(exp)
  | If(exp, statement, option<statement>)
  | Compound(array<blockItem>)
  | Break(string)
  | Continue(string)
  | While(exp, statement, string)
  | DoWhile(statement, exp, string)
  | For(forInit, option<exp>, option<exp>, statement, string)
  | Null
  | Goto(string)
  | Labeled(string, statement)
  // cond, body, label, cases: (value or None for default, case label)
  | Switch(exp, statement, string, array<(option<const>, string)>)
  | Case(exp, statement, string)
  | Default(statement, string)

and blockItem = S(statement) | D(decl)

type program = array<decl>

exception CompileError(string)
let fail = msg => throw(CompileError(msg))
