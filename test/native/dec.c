// A fixed-storage reference for Dec arithmetic. Inputs and answers are
// signed counts of ticks, except for exponents, places and binary64 words.
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef __int128 dec;
typedef unsigned __int128 magnitude;
static const dec unit = 1000000000000000000;
static const magnitude sign_bit = (magnitude)1 << 127;

typedef struct { dec value; const char *error; } result;
static const result overflow = {0, "Overflow"};
static const result zero_divisor = {0, "DivisionByZero"};

static result ok(dec n) { return (result){n, NULL}; }

static magnitude size(dec n) {
    return n < 0 ? -(magnitude)n : (magnitude)n;
}

typedef enum { EVEN, AWAY, DOWN, UP, TRUNCATE } rounding;

// Round a*b/d to a multiple of step. Accumulate the quotient and remainder
// one bit of b at a time. Two remainders fit in 128 unsigned bits, even
// with the most negative Dec as divisor.
static result ratio(dec a, dec b, dec d, magnitude step, rounding mode) {
    if (!d) return zero_divisor;
    bool negative = (a < 0) ^ (b < 0) ^ (d < 0);
    magnitude limit = negative ? sign_bit : sign_bit - 1;
    // The unrounded quotient can exceed the limit by less than a step.
    // A larger prefix cannot get back in range by appending more bits.
    magnitude bound = limit + step - 1;
    magnitude x = size(a), y = size(b), z = size(d);
    magnitude whole = x / z, part = x % z;
    magnitude q = 0, r = 0;
    for (magnitude bit = sign_bit; bit; bit >>= 1) {
        if (q > bound / 2) return overflow;
        q *= 2;
        r *= 2;
        if (r >= z) { q++; r -= z; }
        if (y & bit) {
            if (whole > bound || q > bound - whole) return overflow;
            q += whole;
            r += part;
            if (r >= z) { q++; r -= z; }
        }
    }
    // Discarded ticks are tail + r/z. Every step above one is even, so
    // the sub-tick remainder can break a tie but cannot cross a whole tick.
    magnitude tail = q % step;
    q /= step;
    if (mode == EVEN || mode == AWAY) {
        magnitude twice = step == 1 ? 2 * r : 2 * tail + (r != 0);
        magnitude full = step == 1 ? z : step;
        if (twice > full || (twice == full && (mode == AWAY || (q & 1)))) q++;
    } else if ((tail || r) && (negative ? mode == DOWN : mode == UP)) {
        q++;
    }
    if (q > limit / step) return overflow;
    q *= step;
    if (q == sign_bit) return ok(-(dec)(sign_bit - 1) - 1);
    return ok(negative ? -(dec)q : (dec)q);
}

static result power(dec base, dec exponent) {
    if (exponent < 0) {
        result inverse = ratio(unit, unit, base, 1, EVEN);
        if (inverse.error) return inverse;
        base = inverse.value;
    }
    result answer = ok(unit);
    for (magnitude e = size(exponent); e; e >>= 1) {
        if (e & 1) {
            answer = ratio(answer.value, base, unit, 1, EVEN);
            if (answer.error) return answer;
        }
        if (e > 1) {
            result square = ratio(base, base, unit, 1, EVEN);
            if (square.error) return square;
            base = square.value;
        }
    }
    return answer;
}

static result at_places(const char *op, dec a, dec b, dec d, dec places) {
    if (places < 0 || places > 18) return (result){0, "InvalidPlaces"};
    magnitude step = unit;
    while (places-- > 0) step /= 10;
    rounding mode;
    if (!strcmp(op, "floor")) mode = DOWN;
    else if (!strcmp(op, "ceiling")) mode = UP;
    else if (!strcmp(op, "truncate")) mode = TRUNCATE;
    else if (!strcmp(op, "round_away")) mode = AWAY;
    else { assert(!strcmp(op, "round")); mode = EVEN; }
    return ratio(a, b, d, step, mode);
}

static result from_float(const char *mode, uint64_t word, dec places) {
    const result none = {0, "None"};
    const uint64_t hidden = UINT64_C(1) << 52;
    int e = (int)((word >> 52) & 0x7ff) - 1023;
    if (e >= 68) return none; // Includes infinities and NaNs.
    dec m = word & (hidden - 1);
    if (e != -1023) m += hidden;

    // Below 2^-61 even the largest significand gives less than half a
    // tick. Keep the sign and any nonzero remainder for directed rounding.
    if (e < -61) e = -62;
    dec d = 1;
    if (e > 52) m <<= e - 52;
    else d <<= 52 - e;
    result answer = at_places(mode, word >> 63 ? -m : m, unit, d, places);
    return answer.error ? none : answer;
}

static result calculate(const char *op, dec a, dec b) {
    dec n;
    if (!strcmp(op, "add")) return __builtin_add_overflow(a, b, &n) ? overflow : ok(n);
    if (!strcmp(op, "subtract")) return __builtin_sub_overflow(a, b, &n) ? overflow : ok(n);
    if (!strcmp(op, "negate")) return __builtin_sub_overflow(0, a, &n) ? overflow : ok(n);
    if (!strcmp(op, "multiply")) return ratio(a, b, unit, 1, EVEN);
    if (!strcmp(op, "divide")) return ratio(a, unit, b, 1, EVEN);
    if (!strcmp(op, "power")) return power(a, b);
    return at_places(op, a, 1, 1, b);
}

// All operands supplied by the test driver are in range. Accumulate with
// the final sign so the most negative input never needs to be negated.
static dec read_ticks(const char *s) {
    int negative = *s == '-';
    if (negative) s++;
    dec n = 0;
    while (*s) {
        int digit = *s++ - '0';
        n = n * 10 + (negative ? -digit : digit);
    }
    return n;
}

int main(void) {
    char op[16], a[41], b[41];
    while (scanf("%15s %40s %40s", op, a, b) == 3) {
        result answer;
        if (!strcmp(op, "mul_div")) {
            char over[41], places[41], mode[16];
            if (scanf("%40s %40s %15s", over, places, mode) != 3) return 1;
            answer = at_places(mode, read_ticks(a), read_ticks(b),
                               read_ticks(over), read_ticks(places));
        } else if (!strcmp(op, "from_float")) {
            char mode[16];
            if (scanf("%15s", mode) != 1) return 1;
            answer = from_float(mode, (uint64_t)read_ticks(a), read_ticks(b));
        } else {
            answer = calculate(op, read_ticks(a), read_ticks(b));
        }
        if (answer.error) {
            puts(answer.error);
        } else {
            char digits[41], *p = digits + sizeof digits;
            *--p = '\0';
            magnitude n = size(answer.value);
            do { *--p = '0' + n % 10; n /= 10; } while (n);
            if (answer.value < 0) *--p = '-';
            puts(p);
        }
    }
}
