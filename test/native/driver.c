/* Test driver for one generated function, not a Midnite runtime. */
#include <errno.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

int64_t sum_to(int64_t, int64_t);

_Noreturn void overflow(void)
{
    fputs("native fixture: result outside int64_t\n", stderr);
    exit(1);
}

static int64_t argument(const char *text)
{
    char *end;
    errno = 0;
    intmax_t n = strtoimax(text, &end, 10);
    if (errno || end == text || *end || n < INT64_MIN || n > INT64_MAX) exit(2);
    return (int64_t)n;
}

int main(int argc, char **argv)
{
    if (argc != 3) return 2;
    int64_t n = argument(argv[1]);
    int64_t total = argument(argv[2]);
    printf("%" PRId64 "\n", sum_to(n, total));
    return 0;
}
