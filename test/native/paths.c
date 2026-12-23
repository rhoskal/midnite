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
        Value result = entry(&run, NULL, args, &script);
        for (size_t i = 0; i < length; ++i) {
            if (!(waits & (1u << i))) continue;
            CHECK(script.calls == i + 1 && result.kind == WAIT);
            CHECK(run.frames.count == replies[i].frames);
            for (size_t j = 0; j < run.frames.count; ++j) {
                const Frame *frame = &run.frames.items[j];
                CHECK(frame->count == replies[i].live[j]);
                CHECK(frame->handlers == &script);
            }
            CHECK(resume(result.ticket, reply(&run, replies[i]), &result));
        }
        CHECK(script.calls == length && !run.waiting && run.frames.count == 0);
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
    return entry_request(run, NULL, inner, context->inner);
}

static void contexts(void)
{
    Run run = {0};
    Context inner = {2, NULL}, outer = {1, &inner};
    const Value args[] = {general(start, NULL), general(finish, NULL)};
    Value result = entry_request(&run, NULL, args, &outer);
    CHECK(result.kind == WAIT && run.frames.count == 2);
    CHECK(resume(result.ticket, number(3), &result));
    CHECK(!run.waiting && run.frames.count == 0);
    fputs("contexts: ", stdout);
    show(result);
    putchar('\n');
}

int main(void)
{
    choices();
    argument();
    pending();
    contexts();
    return 0;
}
