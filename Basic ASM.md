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
