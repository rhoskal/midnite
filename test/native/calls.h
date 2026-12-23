/* Bounded storage for one invocation at a time. A Run stays at one address
   and keeps its ticket counter until the driver has disposed of all replies,
   even late ones. Strings belong to the driver. No scheduler or heap. */
#include <inttypes.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>

#define CHECK(test) do { if (!(test)) { \
    fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #test); exit(2); \
} } while (0)

typedef struct Run Run;
typedef struct Value Value;
typedef Value (*Plain)(Run *, const Value *, const Value *);
typedef Value (*General)(Run *, const Value *, const Value *, void *);
typedef struct { Run *run; uint64_t turn; } Ticket;

struct Value {
    enum { NUMBER, TEXT, PAIR, PLAIN, GENERAL, WAIT } kind;
    const Value *fields; /* Pair fields or a function's lexical captures. */
    union {
        int64_t number;
        const char *text;
        Plain plain;
        General general;
        Ticket ticket;
    };
};

typedef struct {
    General next;
    void *handlers;
    size_t count;
    Value saved[2];
} Frame;

typedef struct { size_t count; Frame items[2]; } Frames;

struct Run {
    uint64_t turn;
    bool waiting;
    Frames frames;
    size_t used;
    Value cells[8];
};

#define LENGTH(xs) (sizeof(xs) / sizeof((xs)[0]))

static inline const Value *store(Run *run, size_t count, const Value *values)
{
    CHECK(count <= LENGTH(run->cells) - run->used);
    Value *start = run->cells + run->used;
    for (size_t i = 0; i < count; ++i) start[i] = values[i];
    run->used += count;
    return start;
}

static inline Value number(int64_t n)
{
    return (Value){ .kind = NUMBER, .number = n };
}

static inline Value text(const char *s)
{
    return (Value){ .kind = TEXT, .text = s };
}

static inline Value pair(Run *run, Value a, Value b)
{
    return (Value){ .kind = PAIR, .fields = store(run, 2, (Value[]){a, b}) };
}

static inline Value add(Value a, Value b)
{
    CHECK(a.kind == NUMBER && b.kind == NUMBER);
    int64_t result;
    if (__builtin_add_overflow(a.number, b.number, &result)) {
        fputs("runtime error: integer overflow\n", stderr);
        exit(1);
    }
    return number(result);
}

static inline Value plain(Plain code, const Value *env)
{
    return (Value){ .kind = PLAIN, .plain = code, .fields = env };
}

static inline Value general(General code, const Value *env)
{
    return (Value){ .kind = GENERAL, .general = code, .fields = env };
}

static inline Value ready(Value answer)
{
    CHECK(answer.kind != WAIT);
    return answer;
}

static inline Value direct(Run *run, Value fn, const Value *args)
{
    CHECK(fn.kind == PLAIN);
    return fn.plain(run, fn.fields, args);
}

static inline Value invoke(Run *run, Value fn, const Value *args, void *handlers)
{
    if (fn.kind == PLAIN) return direct(run, fn, args);
    CHECK(fn.kind == GENERAL);
    return fn.general(run, fn.fields, args, handlers);
}

static inline Value park(Run *run)
{
    CHECK(!run->waiting && run->turn != UINT64_MAX);
    run->waiting = true;
    return (Value){ .kind = WAIT, .ticket = {run, ++run->turn} };
}

/* Continue immediately or attach the caller after the callee's frames.
   A zero-input continuation still has a next instruction. */
static inline Value after(Run *run, Value answer, General next, void *handlers,
                          size_t count, const Value *saved)
{
    if (answer.kind != WAIT) return next(run, saved, &answer, handlers);
    CHECK(answer.ticket.run == run && run->frames.count < LENGTH(run->frames.items));
    Frame *frame = &run->frames.items[run->frames.count++];
    CHECK(count <= LENGTH(frame->saved));
    frame->next = next;
    frame->handlers = handlers;
    frame->count = count;
    for (size_t i = 0; i < count; ++i) frame->saved[i] = saved[i];
    return answer;
}

static inline bool current(Ticket ticket)
{
    return ticket.run->waiting && ticket.run->turn == ticket.turn;
}

static inline bool resume(Ticket ticket, Value answer, Value *result)
{
    if (!current(ticket)) return false;
    Run *run = ticket.run;
    run->waiting = false;
    Frames pending = run->frames;
    run->frames = (Frames){0};
    /* A fresh wait takes the remaining outer callers along with it. */
    for (size_t i = 0; i < pending.count; ++i) {
        Frame *f = &pending.items[i];
        answer = after(run, answer, f->next, f->handlers, f->count, f->saved);
    }
    *result = answer;
    return true;
}

static inline bool cancel(Ticket ticket)
{
    if (!current(ticket)) return false;
    *ticket.run = (Run){ .turn = ticket.turn };
    return true;
}
