; Fibonacci(10) = 55
; Computes the 10th Fibonacci number, result left in R0.
;
; Registers:
;   R0 (A) - accumulator / current fib value
;   R1 (B) - previous fib value
;   R2 (C) - counter
;   R3 (D) - limit (10)
;
; Fib sequence: 1 1 2 3 5 8 13 21 34 55
;               1 2 3 4 5 6  7  8  9 10

; --- Setup ---
; addr 00: B = 0
; addr 03: D = 10 (limit)
        LDI   0x0A
        STO   R3
; addr 06: C = 1 (counter starts at 1, we already have fib(1))
        LDI   0x01
        STO   R2
; addr 09: A = 1 (current fib value, loaded last so it stays in R0)
        LDI   0x01

; --- Loop (addr 0x0C) ---
; At loop entry: A = current, B = previous
loop:
; addr 0C: save current in temp (push A)
        PUSH  R0
; addr 0D: A = A + B (new current = current + previous)
        ADD   R1
; addr 0E: B = old current (pop into B)
        POP   R1
; addr 0F: C++ (increment counter)
        INC   R2
; addr 10: compare counter with limit
        PUSH  R0
        MOV   R2
        CMP   R3
        POP   R0
; addr 14: if counter < limit, loop back
        JLT   loop ; 0x0C
