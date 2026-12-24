/* The Int instance of sample. */
#include "calls.h"
#include "sample.inc"

static Value observe(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    CHECK(args[0].kind == NUMBER);
    printf("observe(%" PRId64 ")\n", args[0].number);
    return handlers ? number(*(int64_t *)handlers) : park(run);
}

static Value sample(Run *run, int64_t n, int64_t *now)
{
    const Value args[] = {number(n), general(observe, NULL)};
    return launch(run, entry_sample, args, now);
}

static void show(Value pair)
{
    CHECK(pair.kind == PAIR);
    CHECK(pair.fields[0].kind == NUMBER && pair.fields[1].kind == NUMBER);
    printf("Pair(%" PRId64 ", %" PRId64 ")\n", pair.fields[0].number, pair.fields[1].number);
}

static Ticket start(Run *run, int64_t n)
{
    Value result = sample(run, n, NULL);
    Frame *frame = run->frames.first;
    CHECK(result.kind == WAIT && frame && !frame->caller);
    const Value *input;
    CHECK(inspect(frame, &input, 1) == 1 && input->kind == NUMBER);
    CHECK(input->number == n + 1);
    return result.ticket;
}

int main(int argc, char **argv)
{
    (void)argv;
    Run immediate = {0}, first = {0}, second = {0};
    int64_t now = 43;
    if (argc > 1) {
        sample(&immediate, INT64_MAX, &now);
        return 2;
    }
    show(sample(&immediate, 41, &now));
    CHECK(!immediate.frames.first && !immediate.frames.last && !immediate.allocated);

    Ticket a = start(&first, 41);
    Ticket b = start(&second, INT64_MAX - 1);
    Value result;
    CHECK(resume(b, number(-7), &result));
    show(result);
    CHECK(resume(a, number(43), &result));
    show(result);
    CHECK(first.allocated == first.released && second.allocated == second.released);
    return 0;
}
