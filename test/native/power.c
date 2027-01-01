/* Check the compiled powers against an integer reference. A base and a
   Float exponent are hexadecimal binary64 words, an Int exponent is signed
   decimal. Always return a binary64 word, including the sign of zero. */
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include "power.h"

static Word power(Word x, bool integer, int64_t n, Word y)
{
    Word storage[64]; /* Limit the test caller, not the precision of a power. */
    Scratch scratch = { 0 };
    for (;;) {
        Step step = integer ? try_power_int(x, n, scratch) : try_power(x, y, scratch);
        if (step.kind == VALUE) return step.as.bits;
        if (step.kind != RETRY || step.as.words <= scratch.words ||
            step.as.words > sizeof storage / sizeof *storage) {
            fprintf(stderr, "unexpected power scratch request\n");
            exit(1);
        }
        scratch = (Scratch){ storage, step.as.words };
        /* A new attempt must not depend on any earlier contents. */
        memset(storage, (int)scratch.words, sizeof storage);
    }
}

int main(void)
{
    char kind;
    Word x;
    while (scanf(" %c %" SCNx64, &kind, &x) == 2) {
        Word y = 0;
        int64_t n = 0;
        if (kind == 'i') {
            if (scanf("%" SCNd64, &n) != 1) return 1;
        } else if (kind != 'f' || scanf("%" SCNx64, &y) != 1) {
            return 1;
        }
        printf("%016" PRIx64 "\n", power(x, kind == 'i', n, y));
    }
    return ferror(stdin) != 0;
}
