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
    CHECK(!example->run.waiting && !example->run.used);
    example->notes = (Notes){answers, waits, 0};
    Value callback = general(note, NULL);
    example->result = entry_piped_values(&example->run, NULL, &callback, &example->notes);
}

static Ticket pending(Example *example, size_t i)
{
    CHECK(example->notes.calls == i + 1 && example->result.kind == WAIT);
    Frames *frames = &example->run.frames;
    if (i == 0) {
        /* select must make the closure. Its caller still needs note. */
        CHECK(frames->count == 2 && frames->items[0].count == 0);
        CHECK(frames->items[1].count == 1);
        CHECK(frames->items[1].saved[0].kind == GENERAL);
    } else {
        /* First note and the closure, then the closure and the input. */
        CHECK(frames->count == 1 && frames->items[0].count == 2);
        CHECK(frames->items[0].saved[0].kind == GENERAL);
        CHECK(frames->items[0].saved[1].kind == (i == 1 ? GENERAL : TEXT));
    }
    return example->result.ticket;
}

static void answer(Example *example, size_t i)
{
    Ticket ticket = pending(example, i);
    CHECK(resume(ticket, text(example->notes.answers[i]), &example->result));
    /* Even if this invocation is already waiting again. */
    CHECK(!resume(ticket, text("duplicate"), &example->result));
    CHECK(!cancel(ticket));
}

static void done(const Example *example, bool print)
{
    CHECK(example->notes.calls == 3 && !example->run.waiting);
    CHECK(example->run.frames.count == 0 && example->result.kind == PAIR);
    const Value *pair = example->result.fields;
    CHECK(pair[1].kind == PAIR);
    Value values[] = {pair[0], pair[1].fields[0], pair[1].fields[1]};
    for (size_t i = 0; i < LENGTH(values); ++i) {
        CHECK(values[i].kind == TEXT);
        CHECK(strcmp(values[i].text, example->notes.answers[i]) == 0);
    }
    if (print) printf("Pair(%s, Pair(%s, %s))\n", values[0].text, values[1].text, values[2].text);
}

static void cancel_at(size_t stop)
{
    Example first = {0}, second = {0};
    start(&first, a, 7);
    start(&second, b, 7);
    for (size_t i = 0; i < stop; ++i) answer(&first, i);
    Ticket ticket = pending(&first, stop);
    CHECK(cancel(ticket));
    CHECK(first.run.frames.count == 0 && first.run.used == 0);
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
    for (unsigned waits = 0; waits < 8; ++waits) {
        Example example = {0};
        start(&example, a, waits);
        for (size_t i = 0; i < 3; ++i) {
            if (waits & (1u << i)) answer(&example, i);
        }
        done(&example, false);
    }
    puts("8 combinations of immediate and delayed answers");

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
