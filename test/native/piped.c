/* The String instance of piped_values. The host decides independently at
   each of the three calls whether to answer now or keep the ticket. */
#include <string.h>
#include "calls.h"
#include "piped_values.inc"

static const char *const prompts[] = {"first", "input", "extra"};
static const char *const a[] = {"first!", "input!", "extra!"};
static const char *const b[] = {"red", "green", "blue"};

typedef struct {
    const char *const *answers;
    unsigned waits;
    size_t calls;
} Notes;

typedef struct { Run run; Notes notes; Value result; } Example;

static Value note(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    CHECK(handlers != NULL);
    Notes *notes = handlers;
    size_t i = notes->calls++;
    CHECK(i < LENGTH(prompts) && args[0].kind == TEXT);
    CHECK(strcmp(args[0].text, prompts[i]) == 0);
    return notes->waits & (1u << i) ? park(run) : text(notes->answers[i]);
}

static void start(Example *example, const char *const *answers, unsigned waits)
{
    CHECK(example->run.phase == IDLE && !example->run.used);
    example->notes = (Notes){answers, waits, 0};
    Value callback = general(note, NULL);
    example->result = launch(&example->run, entry_piped_values, &callback, &example->notes);
}

static Ticket pending(Example *example, size_t i)
{
    CHECK(example->notes.calls == i + 1 && example->result.kind == WAIT);
    const Frame *first = example->run.frames.first;
    const Value *inputs[2];
    CHECK(first);
    if (i == 0) {
        /* select must make the closure. Its caller still needs note. */
        CHECK(inspect(first, NULL, 0) == 0 && first->caller && !first->caller->caller);
        CHECK(inspect(first->caller, inputs, 2) == 1 && inputs[0]->kind == GENERAL);
    } else {
        /* First note and the closure, then the closure and the input. */
        CHECK(!first->caller && inspect(first, inputs, 2) == 2);
        Kind a = inputs[0]->kind, b = inputs[1]->kind;
        Kind other = i == 1 ? GENERAL : TEXT;
        CHECK((a == GENERAL && b == other) || (a == other && b == GENERAL));
    }
    return example->result.ticket;
}

static Ticket answer(Example *example, size_t i)
{
    Ticket ticket = pending(example, i);
    CHECK(resume(ticket, text(example->notes.answers[i]), &example->result));
    /* Even if this invocation is already waiting again. */
    CHECK(!resume(ticket, text("duplicate"), &example->result));
    CHECK(!cancel(ticket));
    return ticket;
}

static void done(Example *example, bool print)
{
    CHECK(example->notes.calls == 3 && example->run.phase == COMPLETE);
    CHECK(example->run.used > 0); /* The answer still borrows its fields. */
    CHECK(example->run.allocated == example->run.released);
    CHECK(!example->run.frames.first && !example->run.frames.last && example->result.kind == PAIR);
    const Value *pair = example->result.fields;
    CHECK(pair[1].kind == PAIR);
    Value values[] = {pair[0], pair[1].fields[0], pair[1].fields[1]};
    for (size_t i = 0; i < LENGTH(values); ++i) {
        CHECK(values[i].kind == TEXT);
        CHECK(strcmp(values[i].text, example->notes.answers[i]) == 0);
    }
    if (print) printf("Pair(%s, Pair(%s, %s))\n", values[0].text, values[1].text, values[2].text);
    discard_result(&example->run);
}

static void cancel_at(size_t stop)
{
    Example first = {0}, second = {0};
    start(&first, a, 7);
    start(&second, b, 7);
    for (size_t i = 0; i < stop; ++i) answer(&first, i);
    Ticket ticket = pending(&first, stop);
    CHECK(cancel(ticket));
    CHECK(!first.run.frames.first && !first.run.frames.last && first.run.used == 0);
    CHECK(!resume(ticket, text("late"), &first.result));
    CHECK(first.notes.calls == stop + 1);

    /* The host still has the old ticket when the same Run is reused. */
    start(&first, a, 7);
    for (size_t i = 0; i < 3; ++i) {
        CHECK(!resume(ticket, text("late"), &first.result));
        CHECK(!cancel(ticket));
        answer(&first, i);
        answer(&second, i);
    }
    done(&first, false);
    done(&second, false);
}

int main(void)
{
    /* Reuse the cells after each result, but never reuse a ticket. */
    Example example = {0};
    Ticket previous = {0};
    for (unsigned waits = 0; waits < 8; ++waits) {
        start(&example, waits & 1 ? b : a, waits);
        if (previous.run) {
            CHECK(!resume(previous, text("late"), &example.result));
            CHECK(!cancel(previous));
        }
        for (size_t i = 0; i < 3; ++i) {
            if (waits & (1u << i)) previous = answer(&example, i);
        }
        done(&example, false);
    }
    puts("8 combinations of immediate and delayed answers on one Run");

    Example first = {0}, second = {0};
    start(&first, a, 7);
    start(&second, b, 7);
    for (size_t i = 0; i < 3; ++i) {
        answer(&second, i);
        answer(&first, i);
    }
    done(&second, true);
    done(&first, true);

    for (size_t stop = 0; stop < 3; ++stop) cancel_at(stop);
    puts("cancelled at each wait; late replies rejected even after reuse");
    return 0;
}
