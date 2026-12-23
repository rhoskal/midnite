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
/* Site zero takes captures and arguments. At a resume site those two
   pointers supply just the saved locals and the answer. */
typedef Value (*Resume)(Run *, const Value *, const Value *, void *, unsigned);
typedef struct { Run *run; uint64_t turn; } Ticket;

typedef enum { NUMBER, BOOLEAN, TEXT, PAIR, OK, ERR, PLAIN, GENERAL, WAIT } Kind;

struct Value {
    Kind kind;
    const Value *fields; /* Constructor fields or lexical captures. */
    union {
        int64_t number;
        bool boolean;
        const char *text;
        Plain plain;
        General general;
        Ticket ticket;
    };
};

typedef struct {
    Resume next;
    unsigned site;
    void *handlers;
    size_t count;
    Value saved[3];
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

static inline Value equal_numbers(Value a, Value b)
{
    CHECK(a.kind == NUMBER && b.kind == NUMBER);
    return (Value){ .kind = BOOLEAN, .boolean = a.number == b.number };
}

static inline bool truth(Value test)
{
    CHECK(test.kind == BOOLEAN);
    return test.boolean;
}

static inline Value text(const char *s)
{
    return (Value){ .kind = TEXT, .text = s };
}

static inline Value pair(Run *run, Value a, Value b)
{
    return (Value){ .kind = PAIR, .fields = store(run, 2, (Value[]){a, b}) };
}

static inline Value make_result(Run *run, Kind kind, Value payload)
{
    CHECK(kind == OK || kind == ERR);
    return (Value){ .kind = kind, .fields = store(run, 1, &payload) };
}

static inline bool is_ok(Value result)
{
    CHECK(result.kind == OK || result.kind == ERR);
    return result.kind == OK;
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

static inline bool current(Ticket ticket)
{
    return ticket.run->waiting && ticket.run->turn == ticket.turn;
}

/* Attach the caller after the callee's frames, only on an actual wait. */
static inline Frame *append(Run *run, Value wait)
{
    CHECK(wait.kind == WAIT && wait.ticket.run == run && current(wait.ticket));
    CHECK(run->frames.count < LENGTH(run->frames.items));
    return &run->frames.items[run->frames.count++];
}

static inline Value suspend(Run *run, Value wait, Resume next, unsigned site,
                            void *handlers, size_t count, const Value *saved)
{
    Frame *frame = append(run, wait);
    CHECK(site != 0 && count <= LENGTH(frame->saved));
    frame->next = next;
    frame->site = site;
    frame->handlers = handlers;
    frame->count = count;
    for (size_t i = 0; i < count; ++i) frame->saved[i] = saved[i];
    return wait;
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
        const Frame *f = &pending.items[i];
        if (answer.kind == WAIT) *append(run, answer) = *f;
        else answer = f->next(run, f->saved, &answer, f->handlers, f->site);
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
