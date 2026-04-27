LDI 20
STO B
LDI 1
STO C
LDI 3
PUSH A
LDI 5
PUSH A
LDI 15
PUSH A
start:
  LDO SP, -1
  STO D
  MOV C
  MOD D
  TST
  JEQ fizzbuzz
  LDO SP, -2
  STO D
  MOV C
  MOD D
  TST
  JEQ buzz
  LDO SP, -3
  STO D
  MOV C
  MOD D
  TST
  JEQ fizz
  CALL number
  JMP end
fizzbuzz:
  LDI 0x4669
  OUT A
  LDI 0x7A7A
  OUT A
  LDI 0x6275
  OUT A
  LDI 0x7A7A
  OUT A
  LDI 0x0A0D
  OUT A
  JMP end
buzz:
  LDI 0x4275
  OUT A
  LDI 0x7A7A
  OUT A
  LDI 0x0A0D
  OUT A
  JMP end
fizz:
  LDI 0x4669
  OUT A
  LDI 0x7A7A
  OUT A
  LDI 0x0A0D
  OUT A
  JMP end
number:
  LDI 0x0030
  ADD C
  OUT A
  LDI 0x0A0D
  OUT A
  RET
end:
  INC C
  DEC B
  MOV B
  TST
  JNE start
