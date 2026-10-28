# Brainfuck to C compiler
The one and only true 8bit BF to full ANSI C compiler

## C compiler

`my_compiler` compiles C (the language of *Writing a C Compiler*, chapters
1-18 including extra credit features: integer types, `double`, pointers,
arrays, strings, structs, unions, `switch`, `goto`, ...) to the custom
assembly in `Basic ASM.md`, which assembles to Brainfuck (`src/Main.res`).

```
./my_compiler prog.c          # produces ./prog
./my_compiler -S prog.c       # produces prog.s (assembly)
./my_compiler --lex|--parse|--validate|--tacky|--codegen prog.c
bun src/Main.js prog.s prog.bf   # assemble to Brainfuck
```

The executable runs the assembly on a JIT (`src/AsmJit.res`) with exactly
the Brainfuck VM's semantics; `bun src/AsmRun.js prog --interp` uses the
reference interpreter (`src/AsmInterpreter.res`), and `--profile` prints
executed instruction counts. `tests/vm/diff.sh` checks the BF VM, the
interpreter and the JIT against each other.

Pipeline (`src/c`): `Lexer` → `Parser` → `Resolve` (scopes, labels) →
`TypeCheck` → `Tacky` (IR) → `Emit` (assembly). Each VM memory word holds one
C byte, so objects have their x86-64 sizes and alignment. Programs are linked
with `runtime/libc.c` (putchar, malloc, string functions and software
floating point), compiled by the same compiler.

Limits of the target: 64K words of memory (data, stack and heap), 65536
instructions, and no separate compilation/linking with other compilers.
