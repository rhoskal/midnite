/* Supply answers, not the arguments that led to them. The cram test checks
   both the observed calls and the final value for every schedule. */
#include <string.h>
#include "calls.h"
#include "nested_choices.inc"
#include "nested_argument.inc"
#include "pending_caller.inc"
#include "request.inc"

typedef struct {
    Kind kind; /* NUMBER for note, OK or ERR for step. */
    int64_t answer;
    size_t frames;
    size_t live[2]; /* Locals per unfinished caller, innermost first. */
} Reply;

typedef struct {
    const Reply *replies;
    size_t length, calls;
    unsigned waits;
} Script;

static Value reply(Run *run, Reply r)
{
    Value n = number(r.answer);
    return r.kind == NUMBER ? n : make_result(run, r.kind, n);
}

static Value request(Run *run, Script *script, Value arg, bool step)
{
    CHECK(script != NULL);
    size_t i = script->calls++;
    CHECK(i < script->length && arg.kind == NUMBER);
    Reply r = script->replies[i];
    CHECK(step ? (r.kind == OK || r.kind == ERR) : r.kind == NUMBER);
    printf("%s%" PRId64, i ? ", " : "[", arg.number);
    return script->waits & (1u << i) ? park(run) : reply(run, r);
}

static Value note(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    return request(run, handlers, args[0], false);
}

static Value step(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    return request(run, handlers, args[0], true);
}

static void show(Value v)
{
    switch (v.kind) {
    case NUMBER: printf("%" PRId64, v.number); break;
    case BOOLEAN: fputs(v.boolean ? "True" : "False", stdout); break;
    case PAIR:
        fputs("Pair(", stdout);
        show(v.fields[0]);
        fputs(", ", stdout);
        show(v.fields[1]);
        putchar(')');
        break;
    case OK: case ERR:
        fputs(v.kind == OK ? "Ok(" : "Err(", stdout);
        show(v.fields[0]);
        putchar(')');
        break;
    default: CHECK(false);
    }
}

static void path(General entry, const Value *args, const Reply *replies, size_t length)
{
    CHECK(length > 0 && length <= 5);
    for (unsigned waits = 0; waits < (1u << length); ++waits) {
        Run run = {0};
        Script script = {replies, length, 0, waits};
        Value result = launch(&run, entry, args, &script);
        for (size_t i = 0; i < length; ++i) {
            if (!(waits & (1u << i))) continue;
            CHECK(script.calls == i + 1 && result.kind == WAIT);
            const Frame *frame = run.frames.first;
            for (size_t j = 0; j < replies[i].frames; ++j) {
                CHECK(frame && inspect(frame, NULL, 0) == replies[i].live[j]);
                CHECK(frame->handlers == &script);
                frame = frame->caller;
            }
            CHECK(!frame);
            CHECK(resume(result.ticket, reply(&run, replies[i]), &result));
        }
        CHECK(script.calls == length && run.phase == COMPLETE);
        CHECK(!run.frames.first && !run.frames.last && run.allocated == run.released);
        fputs("] -> ", stdout);
        show(result);
        putchar('\n');
    }
}

/* Change one answer. The last call can drop note but needs both x and y.
   Neither block adds a frame. */
static void choices(void)
{
    const Value args[] = {general(note, NULL), number(5), number(6)};
    const Reply outer[] = {{NUMBER, 10, 1, {3}}};
    const Reply inner[] = {{NUMBER, 0, 1, {3}}, {NUMBER, 11, 1, {3}}};
    const Reply both[] = {
        {NUMBER, 0, 1, {3}}, {NUMBER, 1, 1, {3}}, {NUMBER, 12, 1, {2}}
    };
    path(entry_nested_choices, args, outer, LENGTH(outer));
    path(entry_nested_choices, args, inner, LENGTH(inner));
    path(entry_nested_choices, args, both, LENGTH(both));
}

/* A failed step ends only its own let. The first argument always survives
   note(5), even when it is an error. */
static void argument(void)
{
    const Value args[] = {general(step, NULL), general(note, NULL)};
    const Reply outer[] = {{ERR, 1, 1, {2}}, {NUMBER, 5, 1, {1}}};
    const Reply inner[] = {
        {OK, 1, 1, {2}}, {ERR, 2, 1, {2}}, {NUMBER, 4, 1, {2}}, {NUMBER, 5, 1, {1}}
    };
    const Reply success[] = {
        {OK, 1, 1, {2}}, {OK, 2, 1, {2}}, {NUMBER, 3, 1, {2}},
        {NUMBER, 4, 1, {2}}, {NUMBER, 5, 1, {1}}
    };
    const Reply shifted[] = {
        {OK, 11, 1, {2}}, {OK, 12, 1, {2}}, {NUMBER, 23, 1, {2}},
        {NUMBER, 24, 1, {2}}, {NUMBER, 15, 1, {1}}
    };
    path(entry_nested_argument, args, outer, LENGTH(outer));
    path(entry_nested_argument, args, inner, LENGTH(inner));
    path(entry_nested_argument, args, success, LENGTH(success));
    path(entry_nested_argument, args, shifted, LENGTH(shifted));
}

/* pick can park again before the caller runs. The addition needs a frame
   with no locals; forwarding does not. Both keep the caller's frame. */
static void pending(void)
{
    const Value args[] = {general(note, NULL), number(17)};
    const Reply add[] = {{NUMBER, 1, 2, {1, 1}}, {NUMBER, 2, 2, {0, 1}}};
    const Reply forward[] = {{NUMBER, 11, 2, {1, 1}}, {NUMBER, 13, 1, {1}}};
    path(entry_pending_caller, args, add, LENGTH(add));
    path(entry_pending_caller, args, forward, LENGTH(forward));
}

/* Enter the same function twice, with distinct contexts. Both calls wait
   at the same site. Each finish must see its own context on resumption. */
typedef struct Context { int64_t tag; struct Context *inner; } Context;

static Value finish(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    const Context *context = handlers;
    CHECK(context != NULL);
    return pair(run, number(context->tag), args[0]);
}

static Value start(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    const Context *context = handlers;
    CHECK(context != NULL);
    CHECK(args[0].kind == TEXT && strcmp(args[0].text, "what?" "?/") == 0);
    if (!context->inner) return park(run);
    const Value inner[] = {general(start, NULL), general(finish, NULL)};
    Value wait = entry_request(run, NULL, inner, context->inner);
    /* The inner frame is present but its caller hasn't attached yet. */
    CHECK(wait.kind == WAIT && run->frames.first);
    Value ignored;
    CHECK(!resume(wait.ticket, number(0), &ignored) && !cancel(wait.ticket));
    return wait;
}

static void contexts(void)
{
    Run run = {0};
    Context inner = {2, NULL}, outer = {1, &inner};
    const Value args[] = {general(start, NULL), general(finish, NULL)};
    Value result = launch(&run, entry_request, args, &outer);
    CHECK(result.kind == WAIT && run.frames.first && run.frames.first->caller);
    CHECK(run.frames.first->caller == run.frames.last && !run.frames.last->caller);
    CHECK(resume(result.ticket, number(3), &result));
    CHECK(run.phase == COMPLETE && !run.frames.first && !run.frames.last);
    CHECK(run.allocated == run.released);
    fputs("contexts: ", stdout);
    show(result);
    putchar('\n');
}

/* Two contexts in one activation. Model the transition directly, without
   assuming a representation for Midnite's handle. */
static Value again(Run *run, const Value *env, const Value *args, void *handlers,
                   Frame *frame, Value *slots)
{
    const Context *context = handlers;
    if (frame->site == 1) {
        CHECK(context->tag == 1 && context->inner);
        return suspend(run, park(run), frame, frame->layout, context->inner, 2, 0, slots);
    }
    CHECK(frame->site == 2 && context->tag == 2);
    return finish(run, env, args, handlers);
}

static Value first_wait(Run *run, const Value *env, const Value *args, void *handlers)
{
    (void)env;
    (void)args;
    static const Layout layout = {again, 0, 0, NULL};
    return suspend(run, park(run), NULL, &layout, handlers, 1, 0, NULL);
}

static void change_context(void)
{
    Run run = {0};
    Context inner = {2, NULL}, outer = {1, &inner};
    Value v = launch(&run, first_wait, NULL, &outer);
    CHECK(v.kind == WAIT && resume(v.ticket, number(0), &v));
    CHECK(v.kind == WAIT && run.allocated == 1 && run.frames.first);
    CHECK(run.frames.first->handlers == &inner);
    CHECK(resume(v.ticket, number(3), &v));
    CHECK(v.kind == PAIR && v.fields[0].number == 2 && v.fields[1].number == 3);
    CHECK(run.phase == COMPLETE && run.released == 1);
}

int main(void)
{
    choices();
    argument();
    pending();
    contexts();
    change_context();
    return 0;
}
