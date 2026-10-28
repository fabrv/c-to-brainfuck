# Operations

ADD   rx        ; R0 = R0 + rx
SUB   rx        ; R0 = R0 - rx
MUL   rx        ; R0 = R0 * rx
DIV   rx        ; R0 = R0 / rx
MOD   rx        ; R0 = R0 % rx
AND   rx        ; R0 = R0 & rx
OR    rx        ; R0 = R0 | rx
XOR   rx        ; R0 = R0 ^ rx

MOV   rx        ; R0 = rx
STO   rx        ; rx = R0 (store R0 into rx)
LD    rx        ; R0 = memory[rx]
ST    rx        ; memory[rx] = R0
LDI   rx        ; R0 = immediate (next 2 bytes)
LDO   rx        ; R0 = memory[rx + next byte]

SHL   rx        ; R0 = R0 << rx
SHR   rx        ; R0 = R0 >> rx

CMP   rx        ; Compare R0 with rx, set flags
TST             ; Test if R0 === 0, set flags (EQ=1 if R0==0, GT=1 if R0>0)

JMP   rx        ; PC = immediate (rx ignored, next 2 bytes)
JEQ   rx        ; Jump if equal
JNE   rx        ; Jump if not equal
JLT   rx        ; Jump if less than
JGT   rx        ; Jump if greater than
JLE   rx        ; Jump if less or equal
JGE   rx        ; Jump if greater or equal
JMPR  rx        ; PC = rx (register indirect jump)

CALL  rx        ; FP = SP, push PC, jump to immediate (next 2 bytes)
RET   rx        ; Pop PC (rx ignored)

PUSH  rx        ; Push rx onto stack
POP   rx        ; Pop stack into rx
INC   rx        ; rx = rx + 1
DEC   rx        ; rx = rx - 1
NOP   rx        ; Do nothing (rx ignored)

OUT   rx        ; Output rx as ASCII character to stdout
INP   rx        ; Output rx as ASCII character to stdout

# Semantics notes

Pinned down by running probes on the Brainfuck VM (`tests/vm/*.asm`,
checked with `tests/vm/diff.sh`); `src/AsmInterpreter.res` implements exactly
these semantics.

- Registers and memory words are 16 bits; arithmetic wraps modulo 2^16.
  Memory is word addressed (65536 words), and starts zeroed.
- Every instruction ends with `IP += 1`, so a jump to a label resumes at the
  instruction after the label slot. Writing IP (e.g. `STO IP`) is a jump.
  The machine halts when IP runs past the last instruction.
- `CMP rx` sets EQ = (A == rx) and GT = (A > rx), **unsigned**. `TST` sets
  EQ = (A == 0) and GT = (A != 0). JLT = !EQ && !GT, JLE = !GT,
  JGE = EQ || GT. `CMP A` is not supported (it doesn't clear the flags).
- `AND`, `OR`, `XOR` are **logical** (result 0 or 1), not bitwise.
  `NOT` is bitwise complement. `BOOL rx` sets rx to 65535 if non-zero.
- `DIV` is unsigned. `MOD` is not supported: the VM's implementation returns
  wrong results for larger operands.
- `SHL rx` shifts by the low byte of rx; `SHR rx` by the whole word.
- `PUSH` *adds* rx to `mem[SP]` (so `mem[SP]` must be zero) and increments SP.
  `POP` decrements SP, reads `mem[SP]` and zeroes it. `CALL` does
  `FP = SP`, pushes the address of the CALL instruction and jumps; `RET` pops
  into IP (resuming after the CALL).
- `OUT rx` writes the low byte of rx.
