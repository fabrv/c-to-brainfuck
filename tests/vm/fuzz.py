# Generates random VM-safe assembly programs for differential testing.
# usage: python3 fuzz.py SEED > prog.asm
import random, sys
rng = random.Random(int(sys.argv[1]))
R = ["A", "B", "C", "D", "E"]
def small(): return rng.choice([0, 1, 2, 3, 7, 255, 256, 300, 1000])
out = ["LDI 200", "STO SP", "LDI 50", "STO FP"]
for i in range(rng.randint(10, 40)):
    k = rng.randint(0, 17)
    r = rng.choice(R[1:])
    if k == 0: out += [f"LDI {small()}"]
    elif k == 1: out += [f"STO {r}"]
    elif k == 2: out += [f"MOV {r}"]
    elif k == 3: out += [f"LDI {small()}", f"STO {r}", f"LDI {small()}", rng.choice(["ADD", "SUB", "AND", "OR", "XOR"]) + f" {r}"]
    elif k == 4: out += [f"LDI {rng.randint(0,40)}", f"STO {r}", f"LDI {rng.randint(0,40)}", f"MUL {r}"]
    elif k == 5: out += [f"LDI {rng.randint(1,9)}", f"STO {r}", f"LDI {small()}", f"DIV {r}"]
    elif k == 6: out += [f"LDI {rng.randint(0,20)}", f"STO {r}", f"LDI {small()}", rng.choice(["SHL", "SHR"]) + f" {r}"]
    elif k == 7: out += ["NOT"]
    elif k == 8: out += [f"PUSH {rng.choice(R)}"]
    elif k == 9: out += [f"LDI {rng.randint(0, 30)}", f"STO {r}", f"LDI {small()}", f"ST {r}"]
    elif k == 10: out += [f"LDI {rng.randint(0, 30)}", f"STO {r}", f"LD {r}"]
    elif k == 11: out += [f"LDO FP, {rng.randint(-10, 10)}"]
    elif k == 12: out += [f"INC {rng.choice(R)}", f"DEC {rng.choice(R)}"]
    elif k == 13: out += [f"BOOL {r}"]
    elif k == 14: out += [f"LDI {small()}", f"STO {r}", f"LDI {small()}", f"CMP {r}",
                          f"{rng.choice(['JEQ','JNE','JLT','JGT','JLE','JGE'])} s{i}", "INC B", f"s{i}:"]
    elif k == 15: out += ["TST", f"{rng.choice(['JEQ','JNE','JGT','JLE'])} t{i}", "INC C", f"t{i}:"]
    elif k == 16: out += [f"CALL f{i}", f"JMP g{i}", f"f{i}:", "LDO FP, 0", "STO D", "RET", f"g{i}:"]
    elif k == 17: out += [f"LDI {rng.randint(32, 126)}", "OUT A"]
print("\n".join(out))
