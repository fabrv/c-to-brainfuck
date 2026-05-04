_main:
CALL main
JMP _end
main:
LDI 4

PUSH A
LDI 2

POP B
MUL B

PUSH A
LDI 2

POP B
ADD B
RET

_end:
