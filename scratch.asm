_main:
  CALL main
  JMP _end
main:
  LDI 0
  PUSH A
  LDI 1
  POP B
  MUL B
  RET
_end:
