#include "calls.h"
#include "storage.inc"

typedef struct { int64_t level; bool wait; } Stack;

static Value start(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    Stack *stack = handlers;
    CHECK(args[0].kind == NUMBER && args[0].number == stack->level);
    return park(run);
}

static Value enter(Run *, const Value *, const Value *, void *);

static Value child(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    Stack *stack = handlers;
    stack->level--;
    CHECK(args[0].kind == NUMBER && args[0].number == stack->level);
    return stack->level == 0 ? number(0) : enter(run, NULL, NULL, stack);
}

static int64_t sum(int64_t n) { return n * (n + 1) / 2; }

static Value finish(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    Stack *stack = handlers;
    CHECK(args[0].kind == NUMBER && args[0].number == sum(stack->level));
    stack->level++;
    return stack->wait ? park(run) : args[0];
}

static Value enter(Run *run, const Value *env, const Value *unused, void *handlers)
{
    (void)env;
    (void)unused;
    Stack *stack = handlers;
    const Value args[] = {
        general(start, NULL), general(child, NULL), general(finish, NULL), number(stack->level)
    };
    return entry_layer(run, NULL, args, stack);
}

/* Each reply can add another unfinished caller ahead of the old ones.
   Drain them all on one reply, wait again at every finish, or cancel. */
typedef enum { DRAIN, WAIT_AGAIN, CANCEL } Mode;

static void depth(int64_t n, Mode mode)
{
    Run run = {0};
    Stack stack = {n, mode == WAIT_AGAIN};
    Value v = launch(&run, enter, NULL, &stack);
    for (int64_t i = n; i > 0; --i) {
        CHECK(v.kind == WAIT && run.frames.first && stack.level == i);
        if (mode == CANCEL && i == 1) {
            CHECK(cancel(v.ticket) && !run.frames.first && !run.frames.last);
            CHECK(!resume(v.ticket, number(0), &v));
            CHECK(run.allocated == (size_t)n && run.allocated == run.released);
            return;
        }
        Frame *top = run.frames.first;
        CHECK(resume(v.ticket, number(i - 1), &v));
        if (i > 1) CHECK(run.frames.first && run.frames.first->caller == top);
    }
    if (stack.wait) {
        for (int64_t i = 1; i <= n; ++i) {
            CHECK(v.kind == WAIT && stack.level == i);
            CHECK(resume(v.ticket, number(sum(i - 1)), &v));
        }
    }
    CHECK(run.phase == COMPLETE && !run.frames.first && !run.frames.last);
    CHECK(v.kind == NUMBER && v.number == sum(n));
    CHECK(run.allocated == (size_t)n && run.allocated == run.released);
    CHECK(run.copied == 3 * (size_t)n);
}

typedef struct { int64_t input, answer; } Call;
typedef struct { const Call *calls; unsigned length, index, waits; } Script;

static Value step(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    Script *s = handlers;
    unsigned i = s->index++;
    CHECK(i < s->length && args[0].kind == NUMBER && args[0].number == s->calls[i].input);
    if (!(s->waits & (1u << i))) return number(s->calls[i].answer);
    Value wait = park(run), out = number(-1);
    /* Neither the initial call nor a resumed call has unwound yet. */
    CHECK(!resume(wait.ticket, number(0), &out) && !cancel(wait.ticket));
    CHECK(out.kind == NUMBER && out.number == -1);
    return wait;
}

static void schedules(General entry, const Call *calls, unsigned length, int64_t expected)
{
    for (unsigned waits = 0; waits < (1u << length); ++waits) {
        Run run = {0};
        Script script = {calls, length, 0, waits};
        const Value args[] = {general(step, NULL), number(10), number(20)};
        Value v = launch(&run, entry, args, &script);
        for (unsigned i = 0; i < length; ++i) {
            if (!(waits & (1u << i))) continue;
            CHECK(script.index == i + 1 && v.kind == WAIT);
            CHECK(resume(v.ticket, number(calls[i].answer), &v));
        }
        CHECK(script.index == length && v.kind == NUMBER && v.number == expected);
        CHECK(run.phase == COMPLETE && !run.frames.first && !run.frames.last);
        CHECK(run.allocated == run.released);
    }
}

typedef struct { General entry; int calls, stop; } Chain;
enum { MIXED = -2, EVERY = -1, NEVER = 0 };

/* Answer with the call index, not the input. Check the argument before
   deciding whether to answer immediately. */
static Value index_of_call(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    Chain *c = handlers;
    int i = ++c->calls;
    int64_t expected = i - 1;
    if (c->entry == entry_rolling && i >= 3) expected = 2 * i - 3;
    if (c->entry == entry_taper && i == STEPS + 1) expected = sum(STEPS);
    if (c->entry == entry_holes && i > 2 * STEPS) {
        int j = i - 2 * STEPS;
        expected = 2 * j - 1 + (j == 1 ? 0 : i - 1);
    }
    CHECK(args[0].kind == NUMBER && args[0].number == expected);
    bool delay = c->stop == MIXED ? i % 7 == 3 : c->stop == EVERY || c->stop == i;
    return delay ? park(run) : number(i);
}

/* Deliberately destroy everything the site doesn't report. This full scan
   is a test, not part of resumption. */
static void poison(Frame *frame, size_t expected)
{
    const Value *inputs[2 * STEPS + 1];
    bool keep[LENGTH(inputs)] = {0};
    CHECK(frame && !frame->caller && frame->capacity <= LENGTH(inputs));
    CHECK(inspect(frame, inputs, LENGTH(inputs)) == expected);
    for (size_t j = 0; j < expected; ++j) {
        size_t slot = inputs[j] - frame->slots;
        CHECK(slot < frame->capacity && !keep[slot]);
        keep[slot] = true;
    }
    for (size_t j = 0; j < frame->capacity; ++j) {
        if (!keep[j]) frame->slots[j] = (Value){.kind = ERR};
    }
}

/* loop starts at 3. The first answer controls the number of further turns.
   Each turn needs both old arguments and the callback captured at entry. */
typedef struct { int n, more; unsigned calls, waits; int answer; } Loop;

static Value note(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    Loop *loop = handlers;
    unsigned i = loop->calls++;
    int arg = loop->n - (i % 2 == 0);
    CHECK(args[0].kind == NUMBER && args[0].number == arg);
    loop->answer = i == 0 ? loop->more : arg;
    if (i % 2 == 1) loop->n = i == 1 ? loop->more : loop->n - 1;
    return (loop->waits & (1u << (i % 6))) ? park(run) : number(loop->answer);
}

static void turns(int more, unsigned waits)
{
    Run run = {0};
    Loop loop = {3, more, 0, waits, 0};
    const Value arg = general(note, NULL);
    Value v = launch(&run, entry_loop, &arg, &loop);
    while (v.kind == WAIT) {
        poison(run.frames.first, 3);
        CHECK(resume(v.ticket, number(loop.answer), &v));
    }
    CHECK(loop.calls == 2u * (more + 1) && v.kind == NUMBER && v.number == 3 + sum(more));
    CHECK(run.allocated == (waits != 0) && run.released == run.allocated);
    CHECK(run.copied == 3 * run.allocated);
}

static size_t inputs_at(General entry, int i)
{
    if (entry == entry_last) return i < STEPS;
    if (entry == entry_rolling) return i == 1 || i == STEPS ? 1 : 2;
    if (entry == entry_sum) return i < STEPS ? i : i - 1;
    if (entry == entry_taper) return i <= STEPS ? i : i < 2 * STEPS;
    if (i <= 2 * STEPS) return i;
    return 4 * STEPS - i + (i < 3 * STEPS);
}

static void chains(General entry, int length, int64_t expected)
{
    const Value args[] = {general(index_of_call, NULL), number(0)};
    /* A mix, every call, no calls, then each first wait in isolation. */
    for (int stop = MIXED; stop <= length; ++stop) {
        Run run = {0};
        Chain c = {entry, 0, stop};
        Value v = launch(&run, entry, args, &c);
        while (v.kind == WAIT) {
            Frame *frame = run.frames.first;
            poison(frame, inputs_at(entry, c.calls));
            if (entry == entry_last) CHECK(frame->capacity <= 1);
            if (entry == entry_rolling) CHECK(frame->capacity <= 3);
            if (entry == entry_taper && c.calls > STEPS) CHECK(frame->capacity <= 1);
            CHECK(resume(v.ticket, number(c.calls), &v));
        }
        CHECK(c.calls == length && v.kind == NUMBER && v.number == expected);
        CHECK(!run.frames.first && !run.frames.last && run.allocated == run.released);
        /* A late first wait and a shrink can both skip long dead prefixes. */
        if (entry == entry_rolling || (entry == entry_taper && (stop <= 0 || stop > STEPS))) {
            CHECK(run.examined < STEPS / 2);
        }
        if (stop == NEVER) CHECK(!run.allocated && !run.examined && !run.turn);
        else if (stop > 0) CHECK(run.allocated == 1 && run.copied == inputs_at(entry, stop));
        else {
            int first = stop == EVERY ? 1 : 3;
            bool shrink = entry == entry_taper;
            CHECK(run.turn == (uint64_t)(stop == EVERY ? length : (length + 4) / 7));
            CHECK(run.allocated == (shrink ? 2u : 1u));
            CHECK(run.copied == inputs_at(entry, first) + shrink);
            if (!shrink) CHECK(run.examined <= (size_t)first + 1);
        }
    }
}

int main(void)
{
    const Call window[] = {{0, 10}, {1, 11}, {10, 20}};
    const Call left[] = {{0, 0}, {1, 101}, {111, 211}};
    const Call right[] = {{0, 7}, {2, 102}, {3, 103}, {225, 325}, {325, 425}};
    const Call swap[] = {{10, 1}, {20, 1}, {10, 1}, {20, 0}};
    schedules(entry_window, window, LENGTH(window), 31);
    schedules(entry_exchange, swap, LENGTH(swap), 10);
    schedules(entry_split, left, LENGTH(left), 322);
    schedules(entry_split, right, LENGTH(right), 750);
    const Call returning[] = {{0, 10}, {1, 11}, {3, 13}, {6, 16}};
    const Call across[] = {{3, 13}, {2, 12}, {1, 11}, {0, 10}};
    const Call mixed[] = {{3, 13}, {3, 23}, {2, 12}, {2, 22}, {1, 11}, {1, 21}};
    schedules(entry_returning, returning, LENGTH(returning), 50);
    schedules(entry_across, across, LENGTH(across), 46);
    schedules(entry_mixed, mixed, LENGTH(mixed), 102);
    puts("local recursion: on return, across waits, across turns");
    chains(entry_last, STEPS, STEPS);
    chains(entry_sum, STEPS, sum(STEPS));
    chains(entry_rolling, STEPS, 2 * STEPS - 1);
    chains(entry_taper, 2 * STEPS, 2 * STEPS);
    chains(entry_holes, 3 * STEPS, STEPS * (STEPS + 1) + 3 * STEPS);
    puts("five chains: immediate, every wait, each first wait, mixed");
    for (unsigned mask = 0; mask < 64; ++mask) turns(2, mask);
    turns(50000, 0);
    turns(50000, 63);
    puts("loop: 64 schedules, 50001 immediate or waiting turns");
    depth(50000, DRAIN);
    depth(50000, WAIT_AGAIN);
    depth(50000, CANCEL);
    puts("50000 callers: drained, waited again, cancelled");
    return 0;
}
