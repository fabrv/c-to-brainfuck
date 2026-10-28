#!/bin/sh
# Differential test: runs each program on the Brainfuck VM (via runtime/bfrun),
# the reference interpreter and the JIT, and compares registers, memory,
# stdout and exit code.   usage: tests/vm/diff.sh [file.asm ...]   (default: tests/vm/*.asm)
cd "$(dirname "$0")/../.."
[ -x runtime/bfrun ] || cc -O2 -o runtime/bfrun runtime/bfrun.c || exit 1
w=$(mktemp -d)
[ $# -eq 0 ] && set -- tests/vm/*.asm
pass=0; fail=0
for f in "$@"; do
  bun src/Main.js "$f" "$w/p.bf" >/dev/null
  BFRUN_DUMP=1 runtime/bfrun "$w/p.bf" >"$w/bf.out" 2>"$w/bf.dump"; e1=$?
  bun src/AsmRun.js "$f" --dump --interp >"$w/in.out" 2>"$w/in.dump"; e2=$?
  bun src/AsmRun.js "$f" --dump >"$w/jit.out" 2>"$w/jit.dump"; e3=$?
  if cmp -s "$w/bf.dump" "$w/in.dump" && cmp -s "$w/bf.out" "$w/in.out" && [ $e1 = $e2 ] &&
     cmp -s "$w/bf.dump" "$w/jit.dump" && cmp -s "$w/bf.out" "$w/jit.out" && [ $e1 = $e3 ]; then
    pass=$((pass+1))
  else
    fail=$((fail+1)); echo "MISMATCH $f (exit bf=$e1 interp=$e2 jit=$e3)"
    diff "$w/bf.dump" "$w/in.dump" | head -4; diff "$w/bf.dump" "$w/jit.dump" | head -4
  fi
done
rm -rf "$w"
echo "pass=$pass fail=$fail"
[ $fail -eq 0 ]
