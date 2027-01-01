/* Test the rounding argument in docs/compiler.md independently of the host's
   floating-point operations. Inputs and results are binary64 words. The caller
   can discard the scratch space between attempts, even on a retry. */
#include <stdbool.h>
#include <stdint.h>
#include <string.h>

typedef uint64_t Word;
typedef __uint128_t Product;
typedef __int128 Scale; /* Even 1075 times the largest count fits in 75 bits. */

#define SIGN (UINT64_C(1) << 63)
#define ONE UINT64_C(0x3ff0000000000000)
#define FRAC UINT64_C(0x000fffffffffffff)
#define INF UINT64_C(0x7ff0000000000000)
#define QUIET UINT64_C(0x7ff8000000000000)

typedef struct { Word *data; size_t words; } Scratch;
typedef struct {
    enum { VALUE, RETRY, ADDRESS_LIMIT } kind;
    union { Word bits; size_t words; } as;
} Step;

/* An endpoint is m * 2^(e - (p-1)). Store m in n words, least significant
   first, with the top bit set, so p = 64*n. Rounding up can carry into e. */
static Scale increment(Scale e, Word *m, size_t n, bool up)
{
    if (!up) return e;
    for (size_t i = 0; i < n; ++i) if (++m[i]) return e;
    m[n - 1] = SIGN;
    return e + 1;
}

/* Replace a by the product. The caller supplies the sum of the scales.
   a and b may be the same. Keep the full product until the shift is known. */
static Scale multiply(Scale e, Word *a, const Word *b, size_t n, bool up, Word *work)
{
    memset(work, 0, 2 * n * sizeof(Word));
    for (size_t i = 0; i < n; ++i) {
        Word carry = 0;
        for (size_t j = 0; j < n; ++j) {
            Product v = (Product)a[i] * b[j] + work[i + j] + carry;
            work[i + j] = (Word)v;
            carry = (Word)(v >> 64);
        }
        work[i + n] = carry;
    }
    Word discarded;
    if (work[2 * n - 1] & SIGN) {
        ++e;
        memcpy(a, work + n, n * sizeof(Word));
        discarded = work[n - 1];
    } else {
        for (size_t i = 0; i < n; ++i)
            a[i] = (work[i + n] << 1) | (work[i + n - 1] >> 63);
        discarded = work[n - 1] << 1;
    }
    for (size_t i = 0; i + 1 < n; ++i) discarded |= work[i];
    return increment(e, a, n, up && discarded);
}

static void shift(Word *a, size_t n, unsigned by, Word low)
{
    for (size_t i = 0; i < n; ++i) {
        Word next = a[i] >> (64 - by);
        a[i] = (a[i] << by) | low;
        low = next;
    }
}

static bool subtract_if_possible(Word *a, const Word *b, size_t n)
{
    for (size_t i = n; i-- > 0;) {
        if (a[i] < b[i]) return false;
        if (a[i] > b[i]) break;
    }
    Word borrow = 0;
    for (size_t i = 0; i < n; ++i) {
        Product sub = (Product)b[i] + borrow;
        borrow = a[i] < sub;
        a[i] -= (Word)sub;
    }
    return true;
}

static Scale root(Scale e, Word *m, size_t n, bool up, Word *work)
{
    /* Make e even, including for negative odd e. The integer radicand
       is m shifted left by p-1 or p bits respectively. */
    int odd = (int)((Word)e & 1);
    e = (e - odd) / 2;
    memset(work, 0, n * sizeof(Word));
    if (odd) {
        memcpy(work + n, m, n * sizeof(Word));
    } else {
        for (size_t i = 0; i < n; ++i) {
            work[n + i - 1] |= m[i] << 63;
            work[n + i] = m[i] >> 1;
        }
    }

    /* Bring down two bits at a time. For partial root s, the next bit
       is one iff the remainder covers (2s+1)^2 - (2s)^2 = 4s+1. */
    Word *rem = work + 2 * n, *trial = rem + n + 1;
    memset(rem, 0, (n + 1) * sizeof(Word));
    memset(m, 0, n * sizeof(Word));
    for (size_t i = 2 * n; i-- > 0;) {
        for (int j = 62; j >= 0; j -= 2) {
            shift(rem, n + 1, 2, (work[i] >> j) & 3);
            shift(m, n, 1, 0);
            memcpy(trial, m, n * sizeof(Word));
            trial[n] = 0;
            shift(trial, n + 1, 1, 1);
            if (subtract_if_possible(rem, trial, n + 1)) ++m[0];
        }
    }
    Word discarded = 0;
    for (size_t i = 0; i <= n; ++i) discarded |= rem[i];
    return increment(e, m, n, up && discarded);
}

/* Round directly to the final grid. At e = -1075 the leading bit is
   the halfway bit. A carry can produce the least normal or infinity. */
static Word rounded(Scale e, const Word *m, size_t n)
{
    if (e > 1023) return INF;
    if (e < -1075) return 0;
    int drop = e < -1022 ? 11 + (-1022 - (int)e) : 11;
    Word leading = m[n - 1], half = UINT64_C(1) << (drop - 1);
    Word units = drop == 64 ? 0 : leading >> drop;
    Word tail = leading & (half - 1);
    for (size_t i = 0; i + 1 < n; ++i) tail |= m[i];
    if ((leading & half) && (tail || (units & 1))) ++units;
    return units + (e < -1022 ? 0 : (Word)(e + 1022) << 52);
}

static Word endpoint(Word x, Word k, unsigned roots, bool inverse,
                     Word *space, size_t n, bool up)
{
    Word *base = space, *acc = base + n, *work = acc + n;
    Word m = x & FRAC;
    Scale e = (int)(x >> 52) - 1023;
    if (x >> 52) {
        m = (m | (FRAC + 1)) << 11;
    } else {
        int shift = __builtin_clzll(m);
        m <<= shift;
        e = -1074 + 63 - shift;
    }
    if (!inverse || m == SIGN) {
        memset(base, 0, n * sizeof(Word));
        base[n - 1] = m;
        if (inverse) e = -e;
    } else {
        /* Only the original significand needs inverting. It fits in one
           word and is strictly greater than the initial remainder. */
        Word rem = SIGN;
        for (size_t i = n; i-- > 0;) {
            Product v = (Product)rem << 64;
            base[i] = (Word)(v / m);
            rem = (Word)(v % m);
        }
        e = increment(-1 - e, base, n, up && rem);
    }
    while (roots--) e = root(e, base, n, up, work);
    Scale start = e;
    memcpy(acc, base, n * sizeof(Word));
    /* The leading one of k is already in the accumulator. */
    for (int bit = 62 - __builtin_clzll(k); bit >= 0; --bit) {
        e = multiply(2 * e, acc, acc, n, up, work);
        if ((k >> bit) & 1) e = multiply(e + start, acc, base, n, up, work);
    }
    return rounded(e, acc, n);
}

static Step value(Word bits)
{
    return (Step){ VALUE, .as.bits = bits };
}

/* Two significands, a double-width radicand and two extended remainders. */
static Step request(size_t n)
{
    if (n > (SIZE_MAX / sizeof(Word) - 2) / 6) return (Step){ .kind = ADDRESS_LIMIT };
    return (Step){ RETRY, .as.words = 6 * n + 2 };
}

static Word limit(Word x, bool inverse)
{
    return (x > ONE) != inverse ? INF : 0;
}

/* The exponent is +/- k / 2^roots, k nonzero and odd if roots > 0. */
static Step evaluate(Word raw, Word k, unsigned roots, bool inverse, Scratch space)
{
    Word x = raw & ~SIGN, sign = !roots && (k & 1) ? raw & SIGN : 0;
    if (!x || x == INF) return value(sign | limit(x, inverse));
    if ((raw & SIGN) && roots) return value(QUIET);
    if (x == ONE) return value(sign | ONE);
    if (k == SIGN) return value(limit(x, inverse)); /* The count is -2^63. */

    if (space.words < 14) return request(2);
    size_t n = (space.words - 2) / 6;
    Word lo = endpoint(x, k, roots, inverse, space.data, n, false);
    Word hi = endpoint(x, k, roots, inverse, space.data, n, true);
    if (lo != hi) return request(2 * n);
    return value(sign | lo);
}

static Step try_power_int(Word x, int64_t n, Scratch space)
{
    if (!n) return value(ONE);
    if ((x & ~SIGN) > INF) return value(QUIET);
    Word k = n < 0 ? 0 - (Word)n : (Word)n;
    return evaluate(x, k, 0, n < 0, space);
}

static Step try_power(Word x, Word y, Scratch space)
{
    Word a = x & ~SIGN, b = y & ~SIGN;
    bool inverse = y & SIGN;
    if (!b || x == ONE) return value(ONE);
    if (a > INF || b > INF) return value(QUIET);
    /* At and above 2^63 all finite exponents are even and saturate
       non-unit magnitudes. Below 2^-64 the domain still matters. */
    if (b >= ONE + (UINT64_C(63) << 52)) return value(a == ONE ? ONE : limit(a, inverse));
    if (b < ONE - (UINT64_C(64) << 52)) {
        if (!a || a == INF) return value(limit(a, inverse));
        return value((x & SIGN) ? QUIET : ONE);
    }
    int e = (int)(b >> 52) - 1023;
    Word m = (b & FRAC) | (FRAC + 1);
    if (e >= 52) return evaluate(x, m << (e - 52), 0, inverse, space);
    unsigned roots = (unsigned)(52 - e), zeros = (unsigned)__builtin_ctzll(m);
    unsigned cut = zeros < roots ? zeros : roots;
    return evaluate(x, m >> cut, roots - cut, inverse, space);
}
