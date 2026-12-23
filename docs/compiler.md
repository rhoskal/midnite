# Compiling Midnite

Can we take one function, explain what it does without mentioning JavaScript,
then follow it through the compiler and explain what it costs on each target?

**Standalone native CLIs and servers come first.** Copy one executable to
a compatible machine and run it without Node.js, the compiler or a separately
installed language runtime. The binary can include runtime support. This
doesn't decide which tools build it, whether to link system libraries
statically or who emits instructions.

JavaScript got Midnite running quickly. It's useful for trying compiler
changes against working programs today. Whether to keep targeting Node.js
long term and how to support browsers are separate questions for later.

These are working notes, not a release plan. Keep settled behaviour in the
[language reference](language.md) and tests. Use this page to find the
example that distinguishes two designs:

- [One call, from source to execution](#one-call) · [Where to start](#small-experiments)
- [Control flow](#intermediate-representations) · [Inspect typed Core](#what-should-survive-checking) · [Next: ordering computations](#from-a-resolved-call-to-a-running-program)
- [Generics, evidence and layout](#generic-code) · [Numbers, equality and text](#portable-values)
- [Tail calls, memory and ownership](#predictable-space) · [Handlers, suspension and cancellation](#effects-and-jobs)
- [Host permissions and HTTP](#hosts) · [Native code generation and performance](#native-code)

## One call

In [the evaluation examples](../test/Language/Evaluation.nite), `note` records a
string and returns it. `choose` records the name of the function it makes.
The returned function ignores **both** arguments and records its call.

```midnite
fun piped(note) =
    note("input") |> choose(note, "first")(note("extra"))
```

What has to happen? We can write the answer in Midnite:

```midnite
fun ordered(note) =
    let
        selected = choose(note, "first")
        input = note("input")
        extra = note("extra")
    in
    selected(input, extra)
```

A pipe supplies an argument. It doesn't move that argument ahead of the
function. The [order](language.md#evaluation-order) is observable:

```text
direct:  first, input, extra, call first
piped:   first, input, extra, call first
ordered: first, input, extra, call first
bound:   input, first, extra, call first
```

`bound` puts `let input = note("input")` before the pipe. If `note("input")`
waits in `piped`, we still need the selected function afterwards.
We mustn't run `choose` again. Nothing here requires a particular closure
layout, a generator or even a temporary variable in the output.

That's an independent execution model in miniature: a rule, a program that
can tell if we broke it, and a way to express the decision **once** before
generating code. Some rules, like how a job is cancelled, also need a
contract between generated code and the runtime. Backends can honour the
same contract without sharing a runtime or running a virtual machine.

## Small experiments

Every significant compiler transformation should earn its place by making
something easier to explain, verify or optimise.

1. **Can Midnite detect a change in order across a wait?** Run
   `midnite test test/Language`. [Each test](../test/Language/EvaluationTest.nite)
   checks both immediate answers and a yield at every operation against a
   fixed trace and result. Both runs could agree on a wrong order. The
   [CLI test](../test/cli.t/run.t) separately checks JavaScript callbacks.
2. **Where does execution continue?** Compare `direct`, `piped` and `bound`
   with the steps in `ordered`. Then try `fallible_argument`: the failed
   [`<-`](language.md#fallible-bindings) skips the rest of the nearest `let`,
   but the next argument still runs. The trace `[1, 3]` alone wouldn't tell
   us whether `Pair` got the right error. The answer is `Pair(Err(1), 3)`.
3. **What does a second target actually need?** `dune runtest test/native`
   takes just `sum_to` from [the loop tests](../test/cli.t/loop.nite) through
   [C to a native executable](#native-code). Check overflow as well as ten
   million turns. This needn't decide how to represent a list or run a job.
4. **Which calls might wait?** [Inspect `sample`](#what-should-survive-checking)
   before generating code. Where might `sample` have to save its place?
   Which result must still be there when it resumes?
5. **Can the same model run an application?** Try shared data and closures,
   then waiting and cancellation under [simulated time](language.md#simulated-time).
   Run `midnite test test/http.t --filter ConcurrencyTest` before taking on
   sockets. Real I/O needs lifetime tests, not identical wall-clock traces.

## Intermediate representations

A [checked file](../lib/semantics/type_checker.mli) keeps the source tree.
[Core](../lib/semantics/core.mli) gives its nodes types and resolves their
names. For a pipe, [`Ast.children`](../lib/frontend/ast.mli) visits the input
first as written. `Ast.call_inputs` gives the callee first as evaluated.
Both views use the same nodes, so both see the same resolutions.

[`Control`](../lib/semantics/control.mli) follows just the paths that give
an answer to **the same place**. In `fallible_argument` both exits from
the first argument lead to `note(3)`, not to the caller. We can make
that explicit in Midnite:

```midnite
let
    first =
        match Err(note(1)) with
        | Err(e) -> Err(e)
        | Ok(n) -> let next = note(n + 1) in Ok(note(next + 1))
        end
in
Pair(first, note(3))
```

Keep `note(3)` in one place. A backend can use a block that produces a
value (today's JavaScript uses a local function) or name the point where
the paths meet and pass `first` to it. A final call after `in` can start
another turn of the enclosing loop only if that `let` itself gives the
function's answer. A call on the right of `<-` still needs testing. The
[control tests](../test/test_control.ml) inspect this distinction before
generating code.

`Control` is a read-only analysis, not a second program. At a tail call
it compares the callee's **binding ID** with the enclosing function's.
A match means another turn, even if the type arguments or the implementations
passed to the function change. See [`nested` and `swap`](#generic-code).

### What should survive checking?

Try this [evaluation example](../test/Language/Evaluation.nite):

```midnite
fun sample(n, observe) =
    let
        fun inc(x) =
            x + 1
    in
    Pair(inc(n), observe(n))
```

Ask the compiler about the calls without choosing a backend:

```sh
dune exec test/core/calls.exe -- test/Language/Evaluation.nite sample
dune exec test/core/calls.exe -- test/Language/Evaluation.nite piped
dune exec test/core/calls.exe -- test/cli.t/evidence/functions.nite swap
```

The [inspector](../test/core/calls.ml) takes a top-level function or value.
It shows the location of each callee, what it refers to (`@` points to a
definition in this file), the type at that use and the invocation contract.
It lists the calls **in** a callee and its arguments before the call itself.
It's not a trace: it includes both branches and the bodies of closures. `#`
numbers identify implicit arguments. In `swap`, compare the ones on `recur`
with the one the `fn` keeps.

The JavaScript backend used to emit `function inc(x)` but also
`yield inc(n, $handlers)`. Now the definition and use agree: `Pair` gets
`inc(n)` and `(yield observe(n, $handlers))`. Separate three questions:

- **Which function?** This particular `inc`, not another local with the
  same name. See the two `advance` definitions in the [invocation tests](../test/test_codegen.ml).
- **Can it suspend the caller?** `inc` cannot. `observe` might. Keep this
  separate from which handlers a call requires. An operation can answer
  immediately; `Task.simulate` can run waiting jobs without parking its caller.
- **Can it fail?** At the largest `Int`, `inc` stops the program before
  `observe` runs. Otherwise the result of `inc` must survive any wait in
  `observe`.

Keep [failure order](language.md#failures-at-run-time) predictable, even
for unused values. The [CLI regression](../test/cli.t/run.t)
`(1 div 0) |> add(2 ^ -1)()` stops at the negative exponent. Moving the
input first gives division by zero. This doesn't make every addition a
barrier: `n + 0` can't overflow, and a range proof can justify removing
other checks. Look for a real missed optimisation before weakening the rule.

The [Core tests](../test/test_core.ml) distinguish three types: the one at
**the definition**, the instance at **this use** and **the result** of
calling it. The result can itself be a function. Its [requirements](effects.md)
needn't be those of the call that returned it. And a pure instance of a
[generic helper](../test/core/run.t) doesn't make its implementation pure.

```midnite
fun apply(g, x) = g(x) + 1
fun inc(n) = n + 1
general : ((Int) -> Int, Int) -> Int = apply
fun one() = general(inc, 1)
```

The annotation restricts what `general` can accept. It doesn't change the
entry point of `apply`. Use the general calling convention through a value.
Can we still prove that this particular call won't wait?

Test any such proof against `runners` in the [inspector tests](../test/core/run.t).
`Task.simulate` doesn't park its caller, but the `job()` inside it can wait.
The allowance inferred for the list of functions must reach that inner call.
Look for the proof in the checker, not in displayed effect variables: a
local function's own input and a capture can both appear as `e`.

After inference, Core keeps immutable types, including those of intermediate
results. Aliases refer to the defining module's bindings, types and groups.
The checker records which constructor a pattern matches, which field a dot
selects, which slot an operation occupies and which evidence a call needs.
The backend decides how to represent those things. For example, JavaScript
chooses its equality operation from the checked operand type.

Core indexes **original nodes**, not source spans. Two comparisons at the
same location can still need different orders. When lowering a node, carry
its resolved facts forward. Give a copied binding a fresh identity but keep
its location for diagnostics.

### From a resolved call to a running program

Today both JavaScript and the native experiment read Core and `Control`
directly. The next question is whether to make the order of computations
explicit before choosing a target:

```text
source + typed Core → ordered computations
                       ├─ JavaScript expressions and statements
                       └─ native layouts, calls and control flow
```

1. **Ordered computations.** Try **A-normal form (ANF)** for the calls in
   `piped` and a local join point for `fallible_argument`. Keep a separate
   pass only if it simplifies consumers. Once this form tells us which calls
   are final, retire `Control` rather than maintaining two analyses. Compare
   JavaScript behaviour against the existing compiler while migrating.
   Inspect `piped` before and after each change. If the closure disappears,
   where is the call that records `first`?
   See [Lean's LCNF](https://github.com/leanprover/lean4/blob/master/src/Lean/Compiler/LCNF/Basic.lean)
   and [GHC on join points](https://www.microsoft.com/en-us/research/publication/compiling-without-continuations/).
2. **Native calls.** Start with one calling convention for indirect calls.
   Caller and callee must agree on the closure environment, evidence,
   arguments, handlers and how a wait is returned. JavaScript ignoring extra
   arguments isn't a convention we can reuse. Try `one` above, then leaner
   direct entries where the target is known and the savings justify an adapter.
3. **Liveness.** Test captures and generic equality with `adders` and
   `contains`, changing evidence with `swap`, then a call that waits. Use
   these to check what is still needed at each point, including on resumption,
   before choosing how to manage memory. Try **static single assignment
   (SSA)** with block parameters only if native control flow needs it.
   JavaScript needn't go through native layouts or memory management.

## Generic code

[`nested` and `swap`](../test/cli.t/evidence/functions.nite) are the tests
for specialisation and closure conversion. `nested` calls itself at a new
list depth on every turn. No finite set of concrete copies suffices.
`swap` changes the [evidence](../lib/semantics/evidence.mli) it passes but a
closure must keep the previous turn's selection. Keep a general way to run
every definition; specialise and eliminate boxes or closures when profitable.
Compare [Go's static dictionaries](https://github.com/golang/proposal/blob/master/design/generics-implementation-dictionaries-go1.18.md#non-monomorphisable-functions)
with [Midnite's polymorphic recursion](decisions.md#inference-at-the-definition).

## Portable values

- Check [every `Int` intermediate](language.md#numbers) against the signed
  64-bit range, even when a later operation would bring it back in range.
  See [integer limits](../test/cli.t/integer_limits.mjs).
- Aim for binary64 `Float`. Specify rounding, powers and printing where
  differences matter; binary64 alone doesn't settle them. An ordering tie
  doesn't imply [structural equality](language.md#comparing), even for two
  references to the same [reading containing `NaN`](../test/Library/OrderingTest.nite).
  JavaScript can inspect a generic value; native code may need an equality
  function or layout information.
- Keep [Unicode scalar semantics](decisions.md#equality-numbers-and-text).
  Check construction costs separately. Copying the whole UTF-8 prefix at
  every append in [`Json.quoted`](../stdlib/Json.nite) would copy about 20 GB
  for the CLI test's 100,000 moons, just 400 KB of text.

## Predictable space

Strict evaluation tells us **when work happens**. For memory, ask **what
still needs this value?** Aim for space that follows live work, not elapsed
work. Don't promise a collection time or expose ownership in source types.

- Make [today's direct self-tail calls](language.md#backend-limits) a portable
  constant-stack target. In [the loop tests](../test/cli.t/loop.nite), `sum_to`
  needs only its current arguments; `adders` deliberately builds a list of
  functions remembering different turns. Both are loops. Only one should
  keep more data as it goes. General tail calls are a separate question.
- [Fifty thousand parked additions](../test/cli.t/tasks/long.nite) really do
  have work left. Resume them and cancel deeply nested groups without a
  machine stack frame per step. Check what remains **after** joining.
- Compare [million-element collections](../test/cli.t/library/million.nite)
  with repeated requests against a fixed store. Measure allocation, peak live
  bytes, retention after cleanup and long pauses separately. A reservation
  may outlive a request; that doesn't justify retaining its transport buffers.

Choose a collector when we have layouts and workloads to measure. Compare
[Perceus](https://www.microsoft.com/en-us/research/publication/perceus-garbage-free-reference-counting-with-reuse/)
and [Lean](https://arxiv.org/abs/1908.05647) on reference counting and reuse
with [Go's tracing GC cost model](https://go.dev/doc/gc-guide). Dropping the
last reference to a large list can also pause a program. Check for cycles
in job and handler queues before assuming reference counting suffices.

## Effects and jobs

Separate **who answers**, **what has to survive a wait** and **who runs
next**. An operation can answer immediately. A pure `Task.simulate` can
run jobs that wait. See [invocation requirements](effects.md#handlers-jobs-and-lifetimes)
and today's [`Perform`, `Step` and `Scheduler`](../lib/backend/runtime.mli).

- A closure keeps lexical values but uses [handlers at the call](language.md#handlers).
  An answer runs under the answering handler's parent. A stateful handler
  takes one turn at a time across all its groups, even while waiting. Only
  the complete pair commits. An `Err` can commit; an interrupted, incomplete
  turn cannot. See [snapshots and forwarding](../test/cli.t/tasks/state.nite).
- [Cancellation](language.md#waiting-and-cancellation) isn't an `Err` or a
  runtime defect. Join children and protected cleanup before returning.
  In [the reservations tests](../test/http.t/test/ConcurrencyTest.nite),
  `cancel_before_commit` and `cancel_after_commit` both see `None` and
  finish cleanup before retry. Only the latter leaves Ada's claim in place.
  Testing the timeout result alone misses the difference.

Midnite doesn't hand the caller's continuation to the programmer. Investigate
[direct dispatch like Koka's](https://koka-lang.github.io/koka/doc/book.html#sec-opfun)
before converting every call to continuation-passing style (CPS). For actual
waits compare [Rust's resumable frames](https://doc.rust-lang.org/stable/nightly-rustc/rustc_mir_transform/coroutine/index.html)
with [OCaml's managed stacks](https://arxiv.org/abs/2104.00250).

## Hosts

A standalone program still needs an authority to grant access. Decide how
it receives grants before porting [the managed host](../bin/request_host.ml);
[requiring an operation isn't permission](decisions.md#managed-programs).
Keep [server policy](../stdlib/Http.Server.nite), [exchange ownership](../lib/backend/serving.mjs)
and [HTTP framing](../lib/backend/http1.mjs) separate. The [slot tests](../test/http.t/slots.mjs)
ask when a slot can be reused, not which socket library to use. Resource
release mustn't depend on garbage collection.

## Native code

The [test emitter](../test/native/emit.ml) checks the whole loop fixture but
compiles just `sum_to`. The executable starts in a [C driver](../test/native/driver.c),
not the fixture's `main`. This isn't a `midnite build` target. Inspect
`_build/default/test/native/sum_to.c` after the test, or run the executable:

```sh
dune runtest test/native
_build/default/test/native/sum_to 10000000 0      # 50000005000000
_build/default/test/native/sum_to_opt 10000000 0  # 50000005000000
```

The emitter uses Core to check the function's type and identify the parameters.
`Control` identifies the next turn. Both arguments read the **old** `n`,
so compute `n - 1` and `total + n` in that order before assigning either
parameter. The [same tests](../test/native/run.t) run at `-O0` with
sibling-call elimination disabled and at `-O2`. The first build must loop
without help from the C optimiser; the second must still catch overflow.
Both use Clang/GCC overflow builtins. This tests one loop decision, not a
calling convention. Keep the emitter small; try harder programs from Core
rather than teaching a second backend to interpret source syntax.

Generated C is one inexpensive way to try the model. Compare [Cranelift](https://cranelift.dev/)
or [QBE](https://c9x.me/compile/) for fast builds,
[LLVM](https://llvm.org/docs/CodeGenerator.html) for optimisation and
[direct code generation](https://ziglang.org/download/0.15.1/release-notes.html#x86-Backend)
if the benefit warrants maintaining platform backends.

Measure check time, build and link time, startup, throughput and executable
size separately. Keep the [compiler scaling tests](../test/test_codegen.ml)
(`long_chain`, `long_else_if`, `many_comparisons`). Measure peak compiler
memory as well: the syntax and its types coexist. In
[`many_instances`](../test/test_type_checker.ml), 40,000 uses of `id([])`
need distinct element types even though the unknowns look alike. Hashing
them by their contents made freezing types quadratic. In `wide_instances`,
only the last parameter varies. Hashing a fixed prefix misses it.

Measure what a checked file retains separately from what checking allocates.
At each level of `Pair(v, v)` the two parts can [share one frozen type](../test/test_core.ml).
Keeping separate copies doubles the space at every level. Sharing the final
result doesn't stop inference from visiting both parts again.

Can we explain why a [small arithmetic program](../test/cli.t/math.nite)
doesn't need HTTP, a scheduler or case tables? Account for
[initialisation](language.md#main-in-a-module):
even an unused top-level value can stop the program.
