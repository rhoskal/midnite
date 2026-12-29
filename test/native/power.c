/* Same rounding cases as Language.PowerTest, with exact hexadecimal inputs.
   The driver uses double only to spell binary64 words. */
#include <inttypes.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include "power.h"

static Word bits(double x)
{
    _Static_assert(sizeof(double) == sizeof(Word), "expected binary64");
    Word u;
    memcpy(&u, &x, sizeof u);
    return (u & ~SIGN) > INF ? QUIET : u;
}

static unsigned direct, first, refined;

static void check(int line, double x, bool integer, int64_t n, double y, double expected)
{
    Word storage[64]; /* Limit the test caller, not the precision of a power. */
    Scratch scratch = { 0 };
    for (;;) {
        Step step = integer ? try_power_int(bits(x), n, scratch)
                            : try_power(bits(x), bits(y), scratch);
        if (step.kind == VALUE) {
            if (step.as.bits != bits(expected)) {
                fprintf(stderr, "%s:%d: expected %016" PRIx64 ", got %016" PRIx64 "\n",
                        __FILE__, line, bits(expected), step.as.bits);
                exit(1);
            }
            if (!scratch.words) ++direct;
            else if (scratch.words == 14) ++first;
            else ++refined;
            return;
        }
        if (step.kind != RETRY || step.as.words <= scratch.words ||
            step.as.words > sizeof storage / sizeof *storage) {
            fprintf(stderr, "%s:%d: unexpected scratch request\n", __FILE__, line);
            exit(1);
        }
        scratch = (Scratch){ storage, step.as.words };
        memset(storage, line + (int)scratch.words, sizeof storage);
    }
}

#define REAL(x, y, expected) check(__LINE__, x, false, 0, y, expected)
#define COUNT(x, n, expected) check(__LINE__, x, true, n, 0, expected)
#define CHECK(test) do { if (!(test)) { \
    fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #test); exit(1); \
} } while (0)

/* At 128 bits the step above one is d = 2^-127. Check upper bounds
   that differ from lower bounds by much less than a binary64 step. */
static void upper_bounds(void)
{
    /* (1+d)^2 = 1+2d+d^2. Only the lowest product word holds d^2. */
    Word work[10], square[] = { 1, SIGN };
    CHECK(multiply(0, square, square, 2, true, work) == 0);
    CHECK(square[0] == 3 && square[1] == SIGN);

    /* Both roots lie strictly between 1 and 1+d. The single bit of
       the remainder falls on opposite sides of a word boundary. */
    for (Word i = 1; i <= 2; ++i) {
        Word m[] = { i, SIGN };
        CHECK(root(0, m, 2, true, work) == 0);
        CHECK(m[0] == 1 && m[1] == SIGN);
    }

    /* The root of 4-2d rounds up to 2, carrying into the exponent. */
    Word almost_four[] = { UINT64_MAX, UINT64_MAX };
    CHECK(root(1, almost_four, 2, true, work) == 1);
    CHECK(almost_four[0] == 0 && almost_four[1] == SIGN);
}

int main(void)
{
    upper_bounds();
    size_t last = (SIZE_MAX / sizeof(Word) - 2) / 6;
    CHECK(request(last).kind == RETRY);
    CHECK(request(last + 1).kind == ADDRESS_LIMIT);

    double below = 0x1.fffffffffffffp-1, above = 0x1.0000000000001p0;
    REAL(NAN, -0.0, 1);
    REAL(1, NAN, 1);
    REAL(-1, NAN, NAN);
    REAL(-1, -INFINITY, 1);
    REAL(-0.0, -3, -INFINITY);
    REAL(-0.0, 0.5, 0.0);
    REAL(-INFINITY, -3, -0.0);
    REAL(-INFINITY, 0.5, INFINITY);
    REAL(-8, 0x1.5555555555555p-2, NAN);
    REAL(-1, 0x1p-1074, NAN);
    REAL(0x1p-1074, 0x1p-1074, 1);
    REAL(0x1p-1074, 0x1.fp-64, below);
    REAL(below, 0x1p62, 0x1.44109edb2088fp-739);
    REAL(below, 0x1p63, 0.0);
    REAL(above, 0x1p63, INFINITY);
    COUNT(-1, INT64_MIN, 1);
    COUNT(-0.0, INT64_MAX, -0.0);
    COUNT(-2, INT64_MIN, 0.0);
    COUNT(-2, INT64_MAX, -INFINITY);

    /* Exact ties in both directions, underflow and overflow. */
    REAL(25, 11.5, 0x1.52d02c7e14af6p53);
    REAL(7, 19, 0x1.43f9e0d2d93ecp53);
    REAL(-2, -1075, -0.0);
    REAL(3, -678, 0x1p-1074);
    REAL(10, 308.5, INFINITY);
    COUNT(2, -1074, 0x1p-1074);
    COUNT(2, -1024, 0x1p-1024);
    REAL(0x1p-1074, 0.5, 0x1p-537);

    /* Rounding the square first changes both results. */
    REAL(0x1.028f5c28f5c29p0, 3, 0x1.07c1ce6c093dap0);
    COUNT(0x1.051eb851eb852p0, -2, 0x1.ec1e5082b4e71p-1);

    /* One step in the exponent crosses the midpoint below one. */
    REAL(below, 0x1.fffffffffffffp-2, 1);
    REAL(below, 0.5, below);
    COUNT(below, -1, above);
    REAL(below, 2.5, 0x1.ffffffffffffep-1);
    REAL(above, 0x1p53, 0x1.d8e64b8d4ddacp2);
    COUNT(above, INT64_C(9007199254740993), 0x1.d8e64b8d4ddaep2);
    COUNT(below, -INT64_C(1443539356675194305), 0x1.28daba74aa4f9p231);
    COUNT(above, -INT64_C(3167642000000000000), 0x1.34822ab209ab0p-1015);

    /* The two CORE-MATH cases in near_midpoints. */
    REAL(0x1.a04e1a39a0d6bp-330, 0x1.1f1eef4626c21p-62, below);
    REAL(0x1.60c104cc20400p-822, 1.25, 0x0.0871fefe6711bp-1022);
    printf("powers: %u direct, %u at 128 bits, %u refined\n", direct, first, refined);
    return 0;
}
