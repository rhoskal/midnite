// A fixed-storage reference for Dec arithmetic. Inputs and answers are
// signed counts of ticks, except for exponents and numbers of places.
#include <assert.h>
#include <stdbool.h>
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

// Round a*b/d once. Accumulate the quotient and remainder of the product
// one bit of b at a time. Two remainders fit in 128 unsigned bits, even
// with the most negative Dec as divisor. A prefix quotient already too
// large cannot get smaller by appending more bits.
static result ratio(dec a, dec b, dec d, bool ties_away) {
    if (!d) return zero_divisor;
    int negative = (a < 0) ^ (b < 0) ^ (d < 0);
    magnitude limit = negative ? sign_bit : sign_bit - 1;
    magnitude x = size(a), y = size(b), z = size(d);
    magnitude whole = x / z, part = x % z;
    magnitude q = 0, r = 0;
    for (magnitude bit = sign_bit; bit; bit >>= 1) {
        if (q > limit / 2) return overflow;
        q *= 2;
        r *= 2;
        if (r >= z) { q++; r -= z; }
        if (y & bit) {
            if (whole > limit || q > limit - whole) return overflow;
            q += whole;
            r += part;
            if (r >= z) { q++; r -= z; }
        }
    }
    if (r > z - r || (r == z - r && (ties_away || (q & 1)))) q++;
    if (q > limit) return overflow;
    if (q == sign_bit) return ok(-(dec)(sign_bit - 1) - 1);
    return ok(negative ? -(dec)q : (dec)q);
}

static result power(dec base, dec exponent) {
    if (exponent < 0) {
        result inverse = ratio(unit, unit, base, false);
        if (inverse.error) return inverse;
        base = inverse.value;
    }
    result answer = ok(unit);
    for (magnitude e = size(exponent); e; e >>= 1) {
        if (e & 1) {
            answer = ratio(answer.value, base, unit, false);
            if (answer.error) return answer;
        }
        if (e > 1) {
            result square = ratio(base, base, unit, false);
            if (square.error) return square;
            base = square.value;
        }
    }
    return answer;
}

static result calculate(const char *op, dec a, dec b) {
    dec n;
    if (!strcmp(op, "add")) return __builtin_add_overflow(a, b, &n) ? overflow : ok(n);
    if (!strcmp(op, "subtract")) return __builtin_sub_overflow(a, b, &n) ? overflow : ok(n);
    if (!strcmp(op, "negate")) return __builtin_sub_overflow(0, a, &n) ? overflow : ok(n);
    if (!strcmp(op, "multiply")) return ratio(a, b, unit, false);
    if (!strcmp(op, "divide")) return ratio(a, unit, b, false);
    if (!strcmp(op, "power")) return power(a, b);
    if (b < 0 || b > 18) return (result){0, "InvalidPlaces"};
    dec step = unit;
    while (b-- > 0) step /= 10;
    dec remainder = a % step, truncated = a - remainder;
    if (!strcmp(op, "truncate")) return ok(truncated);
    if (!strcmp(op, "floor")) {
        if (remainder >= 0) return ok(truncated);
        return __builtin_sub_overflow(truncated, step, &n) ? overflow : ok(n);
    }
    if (!strcmp(op, "ceiling")) {
        if (remainder <= 0) return ok(truncated);
        return __builtin_add_overflow(truncated, step, &n) ? overflow : ok(n);
    }
    bool ties_away = !strcmp(op, "round_away");
    assert(ties_away || !strcmp(op, "round"));
    result rounded = ratio(a, 1, step, ties_away);
    return __builtin_mul_overflow(rounded.value, step, &n) ? overflow : ok(n);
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
        result answer = calculate(op, read_ticks(a), read_ticks(b));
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
