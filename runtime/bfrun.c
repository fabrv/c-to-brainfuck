// Fast Brainfuck interpreter used to execute compiled C programs.
// Usage: bfrun program.bf
// Exits with the low byte of VM register A (cell 5) when the program halts.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { OP_ADD, OP_MOVE, OP_LOOP, OP_END, OP_OUT, OP_IN, OP_CLEAR, OP_MULADD, OP_SCAN };

typedef struct { int op; int arg; int arg2; } Ins;

#define MEMSIZE (1 << 24)

int main(int argc, char **argv) {
  if (argc < 2) { fprintf(stderr, "usage: bfrun file.bf\n"); return 255; }
  FILE *f = fopen(argv[1], "rb");
  if (!f) { perror("bfrun"); return 255; }
  fseek(f, 0, SEEK_END); long n = ftell(f); fseek(f, 0, SEEK_SET);
  char *src = malloc(n + 1); fread(src, 1, n, f); fclose(f);

  Ins *code = malloc(sizeof(Ins) * (n + 2)); int len = 0;
  int *stack = malloc(sizeof(int) * (n + 1)); int sp = 0;
  for (long i = 0; i < n; i++) {
    char c = src[i];
    switch (c) {
    case '+': case '-': {
      int d = 0;
      while (i < n && (src[i] == '+' || src[i] == '-' || !strchr("<>[].,", src[i]))) { if (src[i]=='+') d++; else if (src[i]=='-') d--; i++; }
      i--; if (d & 255) code[len++] = (Ins){OP_ADD, d, 0}; break; }
    case '<': case '>': {
      int d = 0;
      while (i < n && (src[i] == '<' || src[i] == '>' || !strchr("+-[].,", src[i]))) { if (src[i]=='>') d++; else if (src[i]=='<') d--; i++; }
      i--; if (d) code[len++] = (Ins){OP_MOVE, d, 0}; break; }
    case '[': stack[sp++] = len; code[len++] = (Ins){OP_LOOP, 0, 0}; break;
    case ']': {
      int open = stack[--sp];
      // [-] / [+]
      if (len - open == 2 && code[open+1].op == OP_ADD && (code[open+1].arg & 1)) { len = open; code[len++] = (Ins){OP_CLEAR,0,0}; break; }
      // [>] / [<]
      if (len - open == 2 && code[open+1].op == OP_MOVE) { int d = code[open+1].arg; len = open; code[len++] = (Ins){OP_SCAN,d,0}; break; }
      // multiply loops: only ADD/MOVE, net move 0, origin decremented by 1
      int ok = 1, pos = 0, origin = 0;
      for (int k = open+1; k < len; k++) {
        if (code[k].op == OP_MOVE) pos += code[k].arg;
        else if (code[k].op == OP_ADD) { if (pos == 0) origin += code[k].arg; }
        else { ok = 0; break; }
      }
      if (ok && pos == 0 && (origin & 255) == 255) {
        Ins tmp[256]; int tl = 0; pos = 0;
        for (int k = open+1; k < len && tl < 250; k++) {
          if (code[k].op == OP_MOVE) pos += code[k].arg;
          else if (pos != 0) tmp[tl++] = (Ins){OP_MULADD, pos, code[k].arg};
        }
        if (tl < 250) { len = open; for (int k = 0; k < tl; k++) code[len++] = tmp[k]; code[len++] = (Ins){OP_CLEAR,0,0}; break; }
      }
      code[open].arg = len; code[len++] = (Ins){OP_END, open, 0}; break; }
    case '.': code[len++] = (Ins){OP_OUT,0,0}; break;
    case ',': code[len++] = (Ins){OP_IN,0,0}; break;
    default: break;
    }
  }
  if (sp) { fprintf(stderr, "bfrun: unbalanced brackets\n"); return 255; }

  unsigned char *mem = calloc(MEMSIZE, 1);
  unsigned char *p = mem;
  for (int pc = 0; pc < len; pc++) {
    Ins in = code[pc];
    switch (in.op) {
    case OP_ADD: *p += in.arg; break;
    case OP_MOVE: p += in.arg; break;
    case OP_LOOP: if (!*p) pc = in.arg; break;
    case OP_END: if (*p) pc = in.arg; break;
    case OP_OUT: putchar(*p); break;
    case OP_IN: { int c = getchar(); *p = c == EOF ? 0 : c; break; }
    case OP_CLEAR: *p = 0; break;
    case OP_MULADD: p[in.arg] += *p * in.arg2; break;
    case OP_SCAN: while (*p) p += in.arg; break;
    }
  }
  fflush(stdout);
  if (getenv("BFRUN_DUMP")) {
    // Same format as `AsmRun --dump`, so the two can be diffed.
    const char *names[] = {"IO","A","B","C","D","E","IP","FP","SP"};
    for (int r = 1; r < 9; r++) fprintf(stderr, "%s=%d ", names[r], mem[r*4]*256 + mem[r*4+1]);
    fprintf(stderr, "EQ=%d GT=%d\n", mem[64], mem[65]);
    for (long k = 0; k < 65536; k++) {
      int w = mem[84 + 8*k]*256 + mem[85 + 8*k];
      if (w) fprintf(stderr, "m[%ld]=%d\n", k, w);
    }
  }
  return mem[5];
}
