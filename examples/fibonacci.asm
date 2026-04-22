; Fibonacci(n): computes the nth Fibonacci number
; Result ends up in register A

        LDI   10        ; 0:  A = 10
        STO   B         ; 1:  B = n (counter)
        LDI   0         ; 2:  A = 0
        STO   C         ; 3:  C = fib_prev = 0
        LDI   1         ; 4:  A = 1
        STO   D         ; 5:  D = fib_curr = 1
loop:                   ; 6:  (no-op label slot)
        LDI   0         ; 7:  A = 0
        CMP   B         ; 8:  compare 0 with B
        JEQ   end       ; 9:  if B == 0, jump to end
        MOV   D         ; 10: A = fib_curr
        STO   E         ; 11: E = temp = fib_curr
        ADD   C         ; 12: A = fib_curr + fib_prev
        STO   D         ; 13: D = new fib_curr
        MOV   E         ; 14: A = temp
        STO   C         ; 15: C = fib_prev = old fib_curr
        LDI   1         ; 16: A = 1
        STO   E         ; 17: E = 1
        MOV   B         ; 18: A = B
        SUB   E         ; 19: A = B - 1
        STO   B         ; 20: B = B - 1
        JMP   loop      ; 21: jump back to loop
end:                    ; 22: (no-op label slot)
        MOV   C         ; 23: A = fib(n) (result in C after n iterations)
        JMP   100       ; 24: halt
