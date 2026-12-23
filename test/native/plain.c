/* No handler parameter on this entry. The two calls inside still go through
   the general convention, which in turn must accept a plain callback. */
#include "calls.h"
#include "plain.inc"

int main(void)
{
    Run run = {0};
    Value arg = number(1);
    Value answer = entry_plain(&run, NULL, &arg);
    CHECK(answer.kind == NUMBER && run.turn == 0 && run.frames.count == 0);
    printf("%" PRId64 "\n", answer.number);
    return 0;
}
