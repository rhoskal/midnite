/* A Run stays at one address and keeps its ticket counter through the last
   possible reply. Tickets never point at the shorter-lived frames. Constructor
   fields and captures use a bounded store; strings belong to the driver. */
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
typedef struct Frame Frame;
/* The arguments and scratch slots are borrowed; their addresses must not
   escape. A local function's environment lives in the Run and can be shared.
   Resumption takes an answer, no environment, and the frame's slots. */
typedef Value (*Resume)(Run *, const Value *, const Value *, void *, Frame *, Value *);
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

typedef struct { unsigned slot, first, last, group_end; } Range;
typedef struct {
    Resume next;
    size_t width, count;
    const Range *ranges;
} Layout;

struct Frame {
    Frame *caller;
    const Layout *layout;
    void *handlers;
    unsigned site, capacity;
    Value slots[];
};

typedef struct { Frame *first, *last; } Frames;

typedef enum { IDLE, RUNNING, UNWINDING, PARKED, COMPLETE } Phase;

struct Run {
    uint64_t turn;
    Phase phase;
    Frames frames;
    size_t allocated, released; /* Frames. */
    size_t examined, copied; /* Ranges examined and inputs copied when moving storage. */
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

/* Keep arithmetic scalar even if this helper isn't inlined. Passing and
   returning whole test Values here can cost a stack slot per addition. */
typedef enum { ADD, SUB } Arithmetic;

static inline int64_t checked(Arithmetic op, Kind left, int64_t a, Kind right, int64_t b)
{
    CHECK(left == NUMBER && right == NUMBER);
    int64_t result;
    if (op == ADD ? __builtin_add_overflow(a, b, &result)
                  : __builtin_sub_overflow(a, b, &result)) {
        fputs("native fixture: result outside int64_t\n", stderr);
        exit(1);
    }
    return result;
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

static inline Value direct(Run *run, const Value *fn, const Value *args)
{
    CHECK(fn->kind == PLAIN);
    return fn->plain(run, fn->fields, args);
}

static inline Value invoke(Run *run, const Value *fn, const Value *args, void *handlers)
{
    if (fn->kind == PLAIN) return direct(run, fn, args);
    CHECK(fn->kind == GENERAL);
    return fn->general(run, fn->fields, args, handlers);
}

static inline Value park(Run *run)
{
    CHECK(run->phase == RUNNING && run->turn != UINT64_MAX);
    run->phase = UNWINDING;
    return (Value){ .kind = WAIT, .ticket = {run, ++run->turn} };
}

static inline bool current(Ticket ticket)
{
    return ticket.run->phase == PARKED && ticket.run->turn == ticket.turn;
}

static inline bool unwinding(Run *run, Value wait)
{
    return run->phase == UNWINDING && wait.kind == WAIT &&
           wait.ticket.run == run && wait.ticket.turn == run->turn;
}

/* Only the outermost return to the driver makes a ticket usable. An
   immediate answer must be returned, not delivered by re-entering resume. */
static inline Value publish(Run *run, Value answer)
{
    if (answer.kind == WAIT) {
        CHECK(unwinding(run, answer));
        run->phase = PARKED;
    } else {
        CHECK(run->phase == RUNNING && !run->frames.first && !run->frames.last);
        run->phase = COMPLETE;
    }
    return answer;
}

/* A completed answer can still refer to cells in this Run. Discard it
   before preparing another invocation. Late tickets keep their identity. */
static inline void discard_result(Run *run)
{
    CHECK(run->phase == COMPLETE);
    run->used = 0;
    run->phase = IDLE;
}

static inline Value launch(Run *run, General entry, const Value *args, void *handlers)
{
    CHECK(run->phase == IDLE);
    run->phase = RUNNING;
    return publish(run, entry(run, NULL, args, handlers));
}

/* Attach one caller or a whole suffix after a new wait, innermost first. */
static inline void attach(Run *run, Value wait, Frame *first, Frame *last)
{
    CHECK(unwinding(run, wait));
    if (run->frames.last) run->frames.last->caller = first;
    else run->frames.first = first;
    run->frames.last = last;
}

static inline bool live(Range r, unsigned site)
{
    return r.first <= site && site <= r.last;
}

/* Test observation only. Unused capacity can contain stale or uninitialised
   bits. Only the slots described at this site are suspended inputs. */
static inline size_t inspect(const Frame *f, const Value **inputs, size_t limit)
{
    size_t n = 0;
    for (size_t i = 0; i < f->layout->count; ++i) {
        Range r = f->layout->ranges[i];
        if (!live(r, f->site)) continue;
        CHECK(r.slot < f->capacity);
        if (inputs) {
            CHECK(n < limit);
            inputs[n] = &f->slots[r.slot];
        }
        ++n;
    }
    return n;
}

/* Promote on the first wait. Only shrink if the entire remaining computation
   fits in less than half the slots. Total values copied, including promotion,
   never exceed twice the initial capacity. */
static inline Value suspend(Run *run, Value wait, Frame *f, const Layout *layout,
                            void *handlers, unsigned site, unsigned capacity, const Value *slots)
{
    if (f) CHECK(f->layout == layout && capacity <= f->capacity);
    if (!f || capacity < f->capacity / 2) {
        CHECK(capacity <= layout->width);
        CHECK(layout->width <= (SIZE_MAX - sizeof(Frame)) / sizeof(Value));
        f = malloc(sizeof(Frame) + capacity * sizeof(Value));
        CHECK(f);
        ++run->allocated;
        f->layout = layout;
        f->capacity = capacity;
        for (size_t i = 1; i <= layout->count;) {
            Range r = layout->ranges[i - 1];
            ++run->examined;
            if (r.first > site) break;
            if (r.group_end < site) {
                i += i & -i; /* Skip this expired group. See group_ends. */
                continue;
            }
            ++i;
            if (r.last < site) continue;
            CHECK(r.slot < capacity);
            f->slots[r.slot] = slots[r.slot];
            ++run->copied;
        }
    }
    f->caller = NULL;
    f->site = site;
    f->handlers = handlers; /* Dynamic context can change within one invocation. */
    attach(run, wait, f, f);
    return wait;
}

static inline bool resume(Ticket ticket, Value answer, Value *result)
{
    if (!current(ticket)) return false;
    CHECK(answer.kind != WAIT);
    Run *run = ticket.run;
    run->phase = RUNNING;
    Frames pending = run->frames;
    run->frames = (Frames){0};
    while (pending.first) {
        Frame *f = pending.first;
        pending.first = f->caller;
        answer = f->layout->next(run, NULL, &answer, f->handlers, f, f->slots);
        /* A reused frame just attached itself last. Otherwise it finished,
           forwarded a wait or was replaced by a smaller frame. */
        if (run->frames.last != f) {
            free(f);
            ++run->released;
        }
        if (answer.kind == WAIT) {
            if (pending.first) attach(run, answer, pending.first, pending.last);
            break;
        }
    }
    *result = publish(run, answer);
    return true;
}

/* Cancel one published wait, not a running job. */
static inline bool cancel(Ticket ticket)
{
    if (!current(ticket)) return false;
    Run *run = ticket.run;
    Frame *f = run->frames.first;
    while (f) {
        Frame *next = f->caller;
        free(f);
        ++run->released;
        f = next;
    }
    run->frames = (Frames){0};
    run->phase = IDLE;
    run->used = 0;
    return true;
}
