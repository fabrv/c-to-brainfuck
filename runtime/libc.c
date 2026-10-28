/* Minimal C library for the Brainfuck VM target.
 * Compiled by our own compiler together with every program; only the
 * functions a program actually calls end up in the output.
 *
 * Intrinsics provided by the code generator:
 *   __putc(c)   write the low byte of c to stdout (VM: OUT)
 *   __halt(c)   stop the machine with exit code c
 */
void __putc(int c);
void __halt(int code);

int putchar(int c) {
    __putc(c);
    return c;
}

int puts(char *s) {
    while (*s) {
        __putc(*s);
        s = s + 1;
    }
    __putc(10);
    return 0;
}

void exit(int status) {
    __halt(status);
}

/* ---- memory allocation: a bump allocator growing down from the top of
 * memory; each block has a 16-byte header holding its size. ---- */

static unsigned long __heap_top = 65520;

void *malloc(unsigned long size) {
    unsigned long rounded = (size + 15) / 16 * 16;
    unsigned long *header;
    __heap_top = __heap_top - rounded - 16;
    header = (unsigned long *)__heap_top;
    *header = size;
    return (void *)(__heap_top + 16);
}

void free(void *ptr) {
}

void *memset(void *s, int c, unsigned long n) {
    unsigned char *p = s;
    unsigned long i;
    for (i = 0; i < n; i = i + 1) p[i] = c;
    return s;
}

void *memcpy(void *s1, void *s2, unsigned long n) {
    unsigned char *d = s1;
    unsigned char *s = s2;
    unsigned long i;
    for (i = 0; i < n; i = i + 1) d[i] = s[i];
    return s1;
}

void *calloc(unsigned long nmemb, unsigned long size) {
    unsigned long total = nmemb * size;
    void *p = malloc(total);
    memset(p, 0, total);
    return p;
}

void *realloc(void *ptr, unsigned long size) {
    void *p = malloc(size);
    if (ptr) {
        unsigned long old = *((unsigned long *)ptr - 2);
        memcpy(p, ptr, old < size ? old : size);
    }
    return p;
}

void *aligned_alloc(unsigned long alignment, unsigned long size) {
    unsigned long p = (unsigned long)malloc(size + alignment);
    return (void *)((p + alignment - 1) / alignment * alignment);
}

/* ---- strings ---- */

unsigned long strlen(char *s) {
    unsigned long n = 0;
    while (s[n]) n = n + 1;
    return n;
}

int strcmp(char *s1, char *s2) {
    unsigned char *a = (unsigned char *)s1;
    unsigned char *b = (unsigned char *)s2;
    while (*a && *a == *b) {
        a = a + 1;
        b = b + 1;
    }
    return *a - *b;
}

int memcmp(void *s1, void *s2, unsigned long n) {
    unsigned char *a = s1;
    unsigned char *b = s2;
    unsigned long i;
    for (i = 0; i < n; i = i + 1) {
        if (a[i] != b[i]) return a[i] - b[i];
    }
    return 0;
}

int atoi(char *s) {
    int sign = 1;
    int n = 0;
    while (*s == ' ' || *s == '\t' || *s == '\n') s = s + 1;
    if (*s == '-') {
        sign = -1;
        s = s + 1;
    } else if (*s == '+') {
        s = s + 1;
    }
    while (*s >= '0' && *s <= '9') {
        n = n * 10 + (*s - '0');
        s = s + 1;
    }
    return sign * n;
}

/* ---- software floating point (IEEE 754 binary64, round to nearest even) ----
 * The code generator lowers every double operation to a call to one of the
 * __d* functions below. They work on the raw bit patterns and must never
 * use double arithmetic themselves.
 *
 * Internally a finite value is (sign, e, sig) with value = sig * 2^(e - 1085);
 * when normalized, sig has its leading 1 in bit 62, so the low 10 bits are
 * guard/round/sticky bits and e is the biased exponent of the result.
 */

static unsigned long __sf_bits(double x) {
    return *(unsigned long *)&x;
}

static double __sf_double(unsigned long b) {
    return *(double *)&b;
}

/* constants are macros so the code generator sees literal operands */
#define __sf_signbit 9223372036854775808ul /* 1 << 63 */
#define __sf_magnitude 9223372036854775807ul /* ~(1 << 63) */
#define __sf_implicit 4503599627370496ul /* 1 << 52 */
#define __sf_fracmask 4503599627370495ul /* (1 << 52) - 1 */
#define __sf_qnan 9221120237041090560ul /* 0x7FF8000000000000 */
#define __sf_inf 9218868437227405312ul /* 0x7FF0000000000000 */

static int __sf_exp(unsigned long b) {
    return (int)((b >> 52) & 2047);
}

static unsigned long __sf_frac(unsigned long b) {
    return b & __sf_fracmask;
}

static int __sf_isnan(unsigned long b) {
    return __sf_exp(b) == 2047 && __sf_frac(b) != 0;
}

/* Shift right by n, OR-ing any bits shifted out into bit 0. */
static unsigned long __sf_jam(unsigned long x, int n) {
    if (n <= 0) return x;
    if (n >= 64) return x != 0;
    return (x >> n) | ((x << (64 - n)) != 0);
}

/* Unpacks a nonzero finite value into a significand in [2^52, 2^53) and an
 * exponent (subnormals are normalized, so the exponent may be <= 0). */
static unsigned long __sf_unpack(unsigned long b, int *e) {
    int exp = __sf_exp(b);
    unsigned long m = __sf_frac(b);
    if (exp == 0) {
        exp = 1;
        while (m < __sf_implicit) {
            m = m << 1;
            exp = exp - 1;
        }
    } else {
        m = m + __sf_implicit;
    }
    *e = exp;
    return m;
}

static double __sf_round_pack(unsigned long sign, int e, unsigned long sig) {
    unsigned long low;
    if (e >= 2047) return __sf_double(sign + __sf_inf);
    if (e <= 0) {
        sig = __sf_jam(sig, 1 - e);
        e = 0;
    }
    low = sig & 1023;
    sig = sig >> 10;
    if (low > 512 || (low == 512 && (sig & 1))) sig = sig + 1;
    if (e == 0) return __sf_double(sign + sig); /* may round up into the normal range */
    if (sig == __sf_implicit << 1) {
        sig = __sf_implicit;
        e = e + 1;
        if (e >= 2047) return __sf_double(sign + __sf_inf);
    }
    /* the fields are disjoint, so + is | */
    return __sf_double(sign + ((unsigned long)e << 52) + (sig - __sf_implicit));
}

/* Normalizes sig so its leading 1 is in bit 62, then rounds and packs. */
static double __sf_norm_pack(unsigned long sign, int e, unsigned long sig) {
    if (sig == 0) return __sf_double(sign);
    while (sig >= __sf_signbit) {
        sig = __sf_jam(sig, 1);
        e = e + 1;
    }
    while (sig < 18014398509481984ul) { /* 2^54: move a byte at a time */
        sig = sig << 8;
        e = e - 8;
    }
    while (sig < 4611686018427387904ul) { /* 2^62 */
        sig = sig << 1;
        e = e - 1;
    }
    return __sf_round_pack(sign, e, sig);
}

double __dneg(double x) {
    return __sf_double(__sf_bits(x) ^ __sf_signbit);
}

static double __sf_add(unsigned long a, unsigned long b, int subtract) {
    unsigned long sa = a & __sf_signbit;
    unsigned long sb = b & __sf_signbit;
    if (subtract) sb = sb ^ __sf_signbit;
    unsigned long ma;
    unsigned long mb;
    unsigned long t;
    int ea;
    int eb;
    int ti;
    if (__sf_isnan(a) || __sf_isnan(b)) return __sf_double(__sf_qnan);
    if (__sf_exp(a) == 2047) {
        if (__sf_exp(b) == 2047 && sa != sb) return __sf_double(__sf_qnan);
        return __sf_double(a);
    }
    if (__sf_exp(b) == 2047) return __sf_double(sb + __sf_inf);
    if ((a << 1) == 0) {
        if ((b << 1) == 0) return __sf_double(sa & sb);
        return __sf_double(sb + (b & __sf_magnitude));
    }
    if ((b << 1) == 0) return __sf_double(a);
    ma = __sf_unpack(a, &ea) << 10;
    mb = __sf_unpack(b, &eb) << 10;
    /* make a the operand with the larger magnitude */
    if (eb > ea || (eb == ea && mb > ma)) {
        t = ma; ma = mb; mb = t;
        ti = ea; ea = eb; eb = ti;
        t = sa; sa = sb; sb = t;
    }
    mb = __sf_jam(mb, ea - eb);
    if (sa == sb) return __sf_norm_pack(sa, ea, ma + mb);
    if (ma == mb) return __sf_double(0);
    return __sf_norm_pack(sa, ea, ma - mb);
}

double __dadd(double x, double y) {
    return __sf_add(__sf_bits(x), __sf_bits(y), 0);
}

double __dsub(double x, double y) {
    return __sf_add(__sf_bits(x), __sf_bits(y), 1);
}

double __dmul(double x, double y) {
    unsigned long a = __sf_bits(x);
    unsigned long b = __sf_bits(y);
    unsigned long sign = (a >> 63) != (b >> 63) ? __sf_signbit : 0;
    unsigned long ma;
    unsigned long mb;
    unsigned long al;
    unsigned long ah;
    unsigned long bl;
    unsigned long bh;
    unsigned long lo;
    unsigned long mid;
    unsigned long hi;
    unsigned long mid2;
    int ea;
    int eb;
    if (__sf_isnan(a) || __sf_isnan(b)) return __sf_double(__sf_qnan);
    if (__sf_exp(a) == 2047 || __sf_exp(b) == 2047) {
        if ((a << 1) == 0 || (b << 1) == 0) return __sf_double(__sf_qnan);
        return __sf_double(sign + __sf_inf);
    }
    if ((a << 1) == 0 || (b << 1) == 0) return __sf_double(sign);
    ma = __sf_unpack(a, &ea);
    mb = __sf_unpack(b, &eb);
    /* 128-bit product from 32-bit halves */
    al = ma & 4294967295ul;
    ah = ma >> 32;
    bl = mb & 4294967295ul;
    bh = mb >> 32;
    lo = al * bl;
    mid = al * bh;
    mid2 = ah * bl;
    hi = ah * bh;
    mid = mid + mid2;
    if (mid < mid2) hi = hi + (1ul << 32);
    hi = hi + (mid >> 32);
    mid = mid << 32;
    lo = lo + mid;
    if (lo < mid) hi = hi + 1;
    /* product is in [2^104, 2^106); keep its top bits plus a sticky bit */
    return __sf_norm_pack(sign, ea + eb - 1023, (hi << 22) | (lo >> 42) | ((lo << 22) != 0));
}

double __ddiv(double x, double y) {
    unsigned long a = __sf_bits(x);
    unsigned long b = __sf_bits(y);
    unsigned long sign = (a >> 63) != (b >> 63) ? __sf_signbit : 0;
    unsigned long ma;
    unsigned long mb;
    unsigned long q = 0;
    int ea;
    int eb;
    int i;
    if (__sf_isnan(a) || __sf_isnan(b)) return __sf_double(__sf_qnan);
    if (__sf_exp(a) == 2047) {
        if (__sf_exp(b) == 2047) return __sf_double(__sf_qnan);
        return __sf_double(sign + __sf_inf);
    }
    if (__sf_exp(b) == 2047) return __sf_double(sign);
    if ((b << 1) == 0) {
        if ((a << 1) == 0) return __sf_double(__sf_qnan);
        return __sf_double(sign + __sf_inf);
    }
    if ((a << 1) == 0) return __sf_double(sign);
    ma = __sf_unpack(a, &ea);
    mb = __sf_unpack(b, &eb);
    /* q = floor(ma / mb * 2^63) by long division */
    for (i = 0; i < 64; i = i + 1) {
        q = q << 1;
        if (ma >= mb) {
            ma = ma - mb;
            q = q | 1;
        }
        ma = ma << 1;
    }
    return __sf_norm_pack(sign, ea - eb + 1022, q | (ma != 0));
}

double __l2d(long x) {
    if (x < 0) return __sf_norm_pack(__sf_signbit, 1085, 0ul - (unsigned long)x);
    return __sf_norm_pack(0, 1085, (unsigned long)x);
}

double __ul2d(unsigned long x) {
    return __sf_norm_pack(0, 1085, x);
}

/* Truncates toward zero; the magnitude is returned, the sign in *neg. */
static unsigned long __sf_trunc(unsigned long b, int *neg) {
    int e = __sf_exp(b);
    unsigned long m = __sf_frac(b) + __sf_implicit;
    *neg = (b & __sf_signbit) != 0;
    if (e < 1023) return 0;
    if (e >= 1075) return m << (e - 1075);
    return m >> (1075 - e);
}

long __d2l(double x) {
    int neg;
    unsigned long m = __sf_trunc(__sf_bits(x), &neg);
    if (neg) return -(long)m;
    return (long)m;
}

unsigned long __d2ul(double x) {
    int neg;
    unsigned long m = __sf_trunc(__sf_bits(x), &neg);
    if (neg) return 0ul - m;
    return m;
}

int __deq(double x, double y) {
    unsigned long a = __sf_bits(x);
    unsigned long b = __sf_bits(y);
    if (__sf_isnan(a) || __sf_isnan(b)) return 0;
    return a == b || ((a | b) << 1) == 0;
}

int __dne(double x, double y) {
    return !__deq(x, y);
}

int __dlt(double x, double y) {
    unsigned long a = __sf_bits(x);
    unsigned long b = __sf_bits(y);
    if (__sf_isnan(a) || __sf_isnan(b)) return 0;
    if (((a | b) << 1) == 0) return 0;
    if ((a & __sf_signbit) != (b & __sf_signbit)) return (a & __sf_signbit) != 0;
    if (a & __sf_signbit) return a > b;
    return a < b;
}

int __dle(double x, double y) {
    return __dlt(x, y) || __deq(x, y);
}

double fmax(double x, double y) {
    if (__sf_isnan(__sf_bits(x))) return y;
    if (__sf_isnan(__sf_bits(y))) return x;
    return __dlt(x, y) ? y : x;
}

double copysign(double x, double y) {
    return __sf_double((__sf_bits(x) & __sf_magnitude) + (__sf_bits(y) & __sf_signbit));
}

double ldexp(double x, int exp) {
    unsigned long b = __sf_bits(x);
    int e;
    unsigned long m;
    if (__sf_exp(b) == 2047 || (b << 1) == 0) return x;
    m = __sf_unpack(b, &e);
    if (exp > 5000) exp = 5000;
    if (exp < -5000) exp = -5000;
    return __sf_norm_pack(b & __sf_signbit, e + exp, m << 10);
}

/* ---- 128-bit helpers for fma: a value is a pair hi:lo ---- */

static void __sf_shl128(unsigned long *hi, unsigned long *lo, int n) {
    while (n >= 64) {
        *hi = *lo;
        *lo = 0;
        n = n - 64;
    }
    if (n > 0) {
        *hi = (*hi << n) | (*lo >> (64 - n));
        *lo = *lo << n;
    }
}

/* shift right, folding lost bits into bit 0 */
static void __sf_shr128jam(unsigned long *hi, unsigned long *lo, int n) {
    unsigned long sticky = 0;
    if (n >= 128) {
        sticky = (*hi | *lo) != 0;
        *hi = 0;
        *lo = sticky;
        return;
    }
    while (n >= 64) {
        sticky = sticky | (*lo != 0);
        *lo = *hi;
        *hi = 0;
        n = n - 64;
    }
    if (n > 0) {
        sticky = sticky | ((*lo << (64 - n)) != 0);
        *lo = (*lo >> n) | (*hi << (64 - n));
        *hi = *hi >> n;
    }
    *lo = *lo | sticky;
}

double fma(double x, double y, double z) {
    unsigned long a = __sf_bits(x);
    unsigned long b = __sf_bits(y);
    unsigned long c = __sf_bits(z);
    unsigned long sp = (a >> 63) != (b >> 63) ? __sf_signbit : 0;
    unsigned long sc = c & __sf_signbit;
    unsigned long ma;
    unsigned long mb;
    unsigned long mc;
    unsigned long phi;
    unsigned long plo;
    unsigned long chi;
    unsigned long clo;
    unsigned long al;
    unsigned long ah;
    unsigned long bl;
    unsigned long bh;
    unsigned long mid;
    unsigned long mid2;
    unsigned long t;
    int ea;
    int eb;
    int ec;
    int ep;
    int ti;
    int shift;
    if (__sf_isnan(a) || __sf_isnan(b) || __sf_isnan(c)) return __sf_double(__sf_qnan);
    if (__sf_exp(a) == 2047 || __sf_exp(b) == 2047 || __sf_exp(c) == 2047 ||
        (a << 1) == 0 || (b << 1) == 0 || (c << 1) == 0)
        return __dadd(__dmul(x, y), z);
    ma = __sf_unpack(a, &ea);
    mb = __sf_unpack(b, &eb);
    mc = __sf_unpack(c, &ec);
    /* exact 106-bit product */
    al = ma & 4294967295ul;
    ah = ma >> 32;
    bl = mb & 4294967295ul;
    bh = mb >> 32;
    plo = al * bl;
    mid = al * bh;
    mid2 = ah * bl;
    phi = ah * bh;
    mid = mid + mid2;
    if (mid < mid2) phi = phi + (1ul << 32);
    phi = phi + (mid >> 32);
    mid = mid << 32;
    plo = plo + mid;
    if (plo < mid) phi = phi + 1;
    /* value = P * 2^ep; put the leading bit at 125 */
    ep = ea + eb - 2150;
    shift = (phi >> 41) ? 20 : 21;
    __sf_shl128(&phi, &plo, shift);
    ep = ep - shift;
    chi = 0;
    clo = mc;
    __sf_shl128(&chi, &clo, 73);
    ec = ec - 1075 - 73;
    /* make P the operand with the larger magnitude */
    if (ec > ep || (ec == ep && (chi > phi || (chi == phi && clo > plo)))) {
        t = phi; phi = chi; chi = t;
        t = plo; plo = clo; clo = t;
        ti = ep; ep = ec; ec = ti;
        t = sp; sp = sc; sc = t;
    }
    __sf_shr128jam(&chi, &clo, ep - ec);
    if (sp == sc) {
        plo = plo + clo;
        phi = phi + chi + (plo < clo);
    } else {
        t = plo;
        plo = plo - clo;
        phi = phi - chi - (t < clo);
        if (phi == 0 && plo == 0) return __sf_double(0);
    }
    /* bring the leading bit into the high word, then round from 64 bits */
    while (phi == 0) {
        phi = plo;
        plo = 0;
        ep = ep - 64;
    }
    return __sf_norm_pack(sp, ep + 64 + 1085, phi | (plo != 0));
}
