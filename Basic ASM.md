# Operations

0x00  ADD   rx        ; R0 = R0 + rx
0x01  SUB   rx        ; R0 = R0 - rx
0x02  MUL   rx        ; R0 = R0 * rx
0x03  DIV   rx        ; R0 = R0 / rx
0x04  MOD   rx        ; R0 = R0 % rx
0x05  AND   rx        ; R0 = R0 & rx
0x06  OR    rx        ; R0 = R0 | rx
0x07  XOR   rx        ; R0 = R0 ^ rx

0x08  MOV   rx        ; R0 = rx
0x09  STO   rx        ; rx = R0 (store R0 into rx)
0x0A  LD    rx        ; R0 = memory[rx]
0x0B  ST    rx        ; memory[rx] = R0
0x0C  LDI   rx        ; R0 = immediate (next 2 bytes)
0x0D  LDO   rx        ; R0 = memory[rx + next byte]

0x0E  SHL   rx        ; R0 = R0 << rx
0x0F  SHR   rx        ; R0 = R0 >> rx

0x10  CMP   rx        ; Compare R0 with rx, set flags
0x11  TST             ; Test if R0 === 0, set flags (EQ=1 if R0==0, GT=1 if R0>0)

0x12  JMP   rx        ; PC = immediate (rx ignored, next 2 bytes)
0x13  JEQ   rx        ; Jump if equal
0x14  JNE   rx        ; Jump if not equal
0x15  JLT   rx        ; Jump if less than
0x16  JGT   rx        ; Jump if greater than
0x17  JLE   rx        ; Jump if less or equal
0x18  JGE   rx        ; Jump if greater or equal
0x19  JMPR  rx        ; PC = rx (register indirect jump)

0x1A  CALL  rx        ; FP = SP, push PC, jump to immediate (next 2 bytes)
0x1B  RET   rx        ; Pop PC (rx ignored)

0x1C  PUSH  rx        ; Push rx onto stack
0x1D  POP   rx        ; Pop stack into rx
0x1E  INC   rx        ; rx = rx + 1
0x1F  DEC   rx        ; rx = rx - 1
0x20  NOP   rx        ; Do nothing (rx ignored)
0x21  OUT   rx        ; Output rx as ASCII character to stdout
0x21  INP   rx        ; Output rx as ASCII character to stdout
