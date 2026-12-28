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

int main(void)
{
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
    REAL(below, 0x1p63, 0.0);
    REAL(above, 0x1p63, INFINITY);
    COUNT(-1, INT64_MIN, 1);
    COUNT(-0.0, INT64_MAX, -0.0);
    COUNT(-2, INT64_MIN, 0.0);
    COUNT(-2, INT64_MAX, -INFINITY);

    /* Exact midpoints, subnormals and single rounding of a cube. */
    REAL(25, 11.5, 0x1.52d02c7e14af6p53);
    REAL(-2, -1075, -0.0);
    COUNT(2, -1074, 0x1p-1074);
    COUNT(2, -1024, 0x1p-1024);
    REAL(0x1p-1074, 0.5, 0x1p-537);
    REAL(0x1.028f5c28f5c29p0, 3, 0x1.07c1ce6c093dap0);

    /* One step in the exponent crosses the midpoint below one. */
    REAL(below, 0x1.fffffffffffffp-2, 1);
    REAL(below, 0.5, below);
    COUNT(below, -1, above);
    REAL(below, 2.5, 0x1.ffffffffffffep-1);
    REAL(above, 0x1p53, 0x1.d8e64b8d4ddacp2);
    COUNT(above, INT64_C(9007199254740993), 0x1.d8e64b8d4ddaep2);
    COUNT(below, -INT64_C(1443539356675194305), 0x1.28daba74aa4f9p231);

    /* The two CORE-MATH cases in near_midpoints. */
    REAL(0x1.a04e1a39a0d6bp-330, 0x1.1f1eef4626c21p-62, below);
    REAL(0x1.60c104cc20400p-822, 1.25, 0x0.0871fefe6711bp-1022);
    printf("powers: %u direct, %u at 128 bits, %u refined\n", direct, first, refined);
    return 0;
}
