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
- [Control flow](#intermediate-representations) · [Inspect typed Core](#what-should-survive-checking) · [Inspect waits](#from-a-resolved-call-to-a-running-program)
- [Generics, evidence and layout](#generic-code) · [Numbers, equality and text](#portable-values)
- [Tail calls, memory and ownership](#predictable-space) · [Handlers, suspension and cancellation](#effects-and-jobs)
- [Host permissions and HTTP](#hosts) · [Native code](#native-code) · [Storage across a wait](#storage-across-a-wait) · [Measuring costs](#measuring-costs)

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
   `midnite test test/Language`. The [trace tests](../test/Language/EvaluationTest.nite)
   check both immediate answers and a yield at every operation against a
   fixed trace and result. Both runs could agree on a wrong order. The
   [CLI test](../test/cli.t/run.t) separately checks JavaScript callbacks.
2. **Where does execution continue?** Compare `direct`, `piped` and `bound`
   with the steps in `ordered`. Then try `fallible_argument`: the failed
   [`<-`](language.md#fallible-bindings) skips the rest of the nearest `let`,
   but the next argument still runs. The trace `[1, 3]` alone wouldn't tell
   us whether `Pair` got the right error. The answer is `Pair(Err(1), 3)`.
3. **Which calls might wait?** [Inspect `sample`](#what-should-survive-checking)
   before generating code. Then add [`--ordered`](#from-a-resolved-call-to-a-running-program).
   Which result must still be there when `sample` resumes?
4. **What does a second target actually need?** `dune runtest test/native`
   takes a loop and several callbacks through [C to native code](#native-code).
   Try ten million turns, checked arithmetic and two outstanding calls.
   Interrupt one while the other still needs its closure. In `nested_choices`,
   what must survive if the innermost call waits?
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
- **Can it fail?** At the largest `Int`, `inc` overflows before `observe`
  runs. Otherwise the result of `inc` must survive any wait in `observe`.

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
entry point of `apply`. `one` uses the general calling convention, with an
empty handler context. Yet `one` itself has a **plain entry**. As with a
top-level initializer, the checker has ruled out a wait escaping this
invocation. The ordered inspector reports `handlers, immediate` for the
call, even when [there's another call still to make](../test/core/run.t).
Other callers of `apply` can supply a `g` that parks, so the addition in
`apply` still needs a continuation.

Don't propagate the caller's proof into functions **made** here. In the
[`runners` example](../test/core/run.t), `Task.simulate` doesn't park its
caller, but the `job()` inside the supplied function can wait. Give each
function its own entry. Look for a proof in the checker, not in displayed
effect variables: a local function's own input and a capture can both
appear as `e`.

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

[Ordered](../lib/semantics/ordered.mli) takes one checked definition and
its local functions at a time. It uses `Control` for destinations and loop
turns. It tries the idea behind **A-normal form (ANF)**: when we reach an
operation, **all its operands are ready**. The native experiment no longer
has to find the calls inside an argument or decide which one to run first.
JavaScript still reads Core and `Control` directly, so we can compare the
two routes.

```sh
dune exec test/core/calls.exe -- --ordered test/Language/Evaluation.nite piped
```

```text
fun piped(note)  (handlers, may suspend)  captures []
  %1 = choose(note, "first")  (handlers, resume [note])
  %2 = note("input")  (handlers, resume [note, %1])
  %3 = note("extra")  (handlers, resume [%1, %2])
  return %1(%2, %3)  (handlers, forward)
```

Suppose `note("input")` waits. `%1` is the function we've already made.
We need `note` again for the next argument. We don't have `%2` yet: that's
what we'll get when this call answers. [Liveness](../lib/semantics/liveness.mli)
works backwards from the remaining work, removing the name of the answer
**before** recording what must survive. The last call can `forward` a wait:
there's nothing left to do here. Compare `resume []` in [the `parked` example](../test/core/run.t).
No locals need saving, but there's still a checked addition to perform.

Try `nested_argument`. A `give` answers a local block, not the caller.
Failing the inner `<-` supplies an error at `Result<Bool, e>` and still runs
`note(x + 3)`. Failing the outer one skips that call. Both paths reach the
**same** `note(5)`. Even a final call in an argument block must resume if
it waits. So the experiment needs a place where paths meet, but so far a
block that produces one value suffices. Compare [Lean's LCNF](https://github.com/leanprover/lean4/blob/master/src/Lean/Compiler/LCNF/Basic.lean)
and [GHC on join points](https://www.microsoft.com/en-us/research/publication/compiling-without-continuations/).

A closure's `captures` are its lexical inputs, not its arguments or the
handlers at a future call. In `loop`, the last call to `note` before `recur`
still has to keep `note` for the next turn. In `swap`, a closure keeps an
old argument **and its old evidence**. These are logical values, not a count
of machine words. A handler frame, for example, holds its answers and state
separately from the locals needed to finish the target. A final call under a
stateless handler can forward a wait. With state, the caller must still pair
the target's answer with the final state. The answer to an operation must
itself come back to commit the update.

Two tests ask different questions:

- The [verifier](../test/test_ordered.ml) walks forwards. It enters a closure
  with only its captures and inputs, discards everything but the reported
  locals at each possible wait, then checks every subsequent read. It checks
  both arms of a choice, even in examples that never take one of them.
  That's a check for missing inputs, not unnecessary ones. In [the `before` example](../test/core/run.t)
  we also check that neither the list nor its head survives the wait in `find`.
- Can those inputs produce the **right answer**? A [test interpreter](../test/ordered_eval.ml)
  runs the same evaluation tests directly from Ordered. It rebuilds the
  environment from the reported inputs before entering every call that
  might wait. All blocks in an invocation share that environment. Dropping
  `y` in the inner choice of `nested_choices` breaks the outer pair. Reversing
  the order of two calls can leave every name available but change the trace.
  These are single-job tests: `pause` answers immediately here, not on a
  scheduler.

In `nested_choices`, `note(2)` finishes the inner block. If it waits,
we need `x` for the inner pair and `y` for the outer one. We don't need
`note` or either test again. The [native experiment](#native-code) emits the
outer pair once. It names the point where the paths meet in C, without
needing explicit jumps or **static single assignment (SSA)** with block
parameters in Ordered.

## Generic code

[`nested` and `swap`](../test/cli.t/evidence/functions.nite) are the tests
for specialisation and closure conversion. `nested` calls itself at a new
list depth on every turn. No finite set of concrete copies suffices.
`swap` changes the [evidence](../lib/semantics/evidence.mli) it passes but a
closure must keep the previous turn's selection. Keep a general way to run
every definition; specialise and eliminate boxes or closures when profitable.
Compare [Go's static dictionaries](https://github.com/golang/proposal/blob/master/design/generics-implementation-dictionaries-go1.18.md#non-monomorphisable-functions)
with [Midnite's polymorphic recursion](decisions.md#inference-at-the-definition).

`Eq` supplies one comparison. `Comparable` supplies the order and that
same equality. A comparison operator uses just its own operation. A function
call supplies everything the signature promises, even when the current
body uses only part of it. In [the equality tests](../test/Language/EqualityTest.nite)
`later?` recurs on `Some(x)` and `Some(y)`: the next turn needs a new
comparison, not a new copy of `later?`. [Structural providers](../lib/semantics/equality.mli)
work the same way. Their field comparisons can transfer control even through
another module's type parameter. This needs no run-time inspection of the
representation of an unknown type.

For an [opaque type](language.md#giving-an-opaque-type-equality), use the
owner's `Eq` declaration even in the owner's own code. Pass just the
operations requested by that declaration. How a parameter occurs in
function fields matters for [invocation variance](effects.md#which-type-arguments-can-widen),
not for selecting that comparison. In [this filter](../test/equality.t/Filter.nite), one
field holds a function and needs no comparisons on either parameter. The
other needs an order even for equality. The importing client needs neither
field's layout to pass the right operations. See [the inference argument](constraints.md).

These are source contracts, not a stable object format. A client compiled
against `a : Lower, a : Upper` can't just link against positional arguments
in the opposite order. Today we rebuild the modules together. Before reusing
compiled callers, identify operation slots by parameter and qualified name,
fix a canonical order or invalidate callers when the calling convention
changes. The same applies to generated provider names.

## Portable values

- Check [each `Int` operator](language.md#numbers) against the signed 64-bit
  range, even when a later operation would bring it back in range. A call
  to `Int.checked_sum` or `Int.mul_div` is one operation. Don't reject a
  partial sum or narrow the product before division. The product of two
  `Int`s fits in a signed 128-bit temporary. Keep the remainder even on
  quotient overflow: if the remainder is nonzero, `Rounding.Exact` reports
  `Inexact` first.
  See [integer limits](../test/cli.t/integer_limits.mjs).
- [`Int.Wide`](../test/Library/Int/WideTest.nite) bounds the magnitude
  of each result, not the size of a machine word or a decimal precision
  to round to. A product of two inputs of at most `d` digits needs at most
  `2d` digits before checking the result. `Int.Wide.compare_products`
  compares the full products, even when neither could be returned as a
  `Wide`. Bound the input spelling and the exponent of a power of ten
  **before** constructing the integer. The private
  quotient truncates towards zero and its remainder has the dividend's sign
  when nonzero, unlike `div` and `mod`.
- A [qualified formula](../test/Language/ArithmeticTest.nite) evaluates
  operands once, left to right. In `D.(read() + a * b)`, evaluate `read()`
  **before** trying the product. In `D.(a * b + read())`, a failed product
  skips `read()` and returns the error as the value of the formula.
  `Int.(read() ^ (n + 1))` reads the base before checking the exponent.
  Each `Int` step gives the same result as its `Int.checked_` function;
  a formula doesn't catch failures in functions it calls.
- A dotted operator and its named function, such as `x +. y` and
  `Float64.add(x, y)`, are the same [operation](../test/Language/Float64Test.nite).
  Round each separately at binary64 precision, nearest with ties to even.
  Preserve subnormals, signed zeros and infinities. Expose one NaN, not its
  payload. Don't reassociate, replace a division with multiplication by a
  rounded reciprocal or contract a multiply and an addition into one rounding.
  Check the destination range **before** a native conversion to `Int`.
  Test [integer conversions](../test/Library/Float64Test.nite) independently
  of arithmetic. `ln`, `log10`, `sin`, `cos` and `hypot` allow platform
  variation in the last bits, unlike basic arithmetic, square root and power.
- Round [an exact fraction](../test/Library/Float64/ConvertTest.nite) to
  binary64 once. For `1 / (2^53 + 1)` the nearest value is one step below
  `2^-53`. Converting the denominator first loses that step.
- Test [reading and writing numbers](language.md#reading-a-number) separately.
  The JavaScript backend relies on `Number` and `String` for more than a
  round trip. ECMAScript leaves a choice when [reading more than 20 significant
  digits](https://tc39.es/ecma262/2025/multipage/abstract-operations.html#sec-roundmvresult)
  and only recommends [choosing the nearest shortest decimal, ties to even](https://tc39.es/ecma262/2025/multipage/ecmascript-data-types-and-values.html#sec-numeric-types-number-tostring).
  Midnite requires nearest with ties to even in both directions.
- [Numerical predicates and data keys](language.md#comparing) make
  different choices about zeros and NaN. Don't infer an implementation
  of `Eq` from the representation, or skip a [selected comparison](../test/Language/BytesTest.nite)
  on the strength of sharing storage.
- Keep [Unicode scalar semantics](decisions.md#equality-numbers-and-text).
  Check construction costs separately. Copying the whole UTF-8 prefix at
  every append in [`Json.quoted`](../stdlib/Json.nite) would copy about 20 GB
  for the CLI test's 100,000 moons, just 400 KB of text.

### Rounding a power

[`^.` and `Float64.power`](library/Float64.md#power) take the exact values
of two binary64 operands. `Float64.power_int` takes the exact signed count
instead. Handle zeros, infinities, NaN and the domain and sign of a negative
base **before** approximating a magnitude. For example, replacing a half
power by a square root changes the answer on negative zero and negative
infinity. Check [powers](../test/Language/PowerTest.nite) independently of
other arithmetic and of the host's `pow`.

One way to get a portable result needs only integer arithmetic:

1. For finite nonzero magnitudes `x` other than one, `|ln x|` is at least
   `2^-53` (consider the two neighbours of one). At `|y| >= 2^63` the
   exponent is even and `|y ln x| >= 1024`: the magnitude rounds to zero or
   infinity. At `0 < |y| < 2^-64`, `|y ln x| <= 1074 ln(2) * 2^-64`, so
   the answer rounds to one. This doesn't make a fractional power of a
   negative finite base valid.
2. Write the remaining exponent as `±k / 2^r` in lowest terms. Then
   `k < 2^63` and `r <= 116`. Invert for a negative exponent, take `r`
   square roots and raise to `k` by squaring. Keep the binary exponent
   separate from the significand: it can exceed 64 bits but never needs
   to make a shift or an allocation that large.
3. Compute a lower and an upper bound, rounding outwards at every step.
   A division remainder, an exact integer square root and the discarded
   bits of a product suffice. Round both bounds directly to the final
   binary64 spacing, including subnormals. If they disagree, start again
   from the inputs with twice as many bits. Don't return a guess if the
   runtime runs out of work space.

For fixed inputs each pass encloses the same finite sequence of arithmetic
operations. Reciprocals, roots and products are continuous on positive
inputs and their rounding errors tend to zero. Away from a midpoint both
bounds eventually round to the same number.

At a midpoint, including half the least subnormal and the overflow boundary,
the exact magnitude `z` is an odd integer of at most 54 bits times a power
of two. Compare prime exponents in `z^(2^r) = x^(±k)`. Since `k` and `2^r`
are coprime, every prime exponent of `x` is divisible by `2^r`. For a
negative power, `x` must itself be a power of two: any odd prime factor
would remain in the denominator of `z`.

So each root is exact: taking a root cannot increase the odd part, which
starts at no more than 53 bits. In the squaring step every product is a
power with exponent at most `k`, so its odd part is no larger than the
odd part of `z`, at most 54 bits. Thus the initial 128 bits resolve exact
ties. That isn't a bound on the precision needed **near** a tie.

This can be expensive in [generated JavaScript](../lib/backend/runtime.ml).
The stored value of `2.4f64` is `5404319552844595 / 2^51`. For an ordinary
positive base, `x ^. 2.4f64` takes 51 integer square roots **per bound**
before the multiplications. A fast path must fall back to refinement
whenever its error bound allows more than one rounded result.

The [native reference](../test/native/power.h) uses 64-bit words and the
Clang/GCC 128-bit integer types. It takes one root bit at a time and reads
the count from the high end. The [driver](../test/native/power.c) starts
with no scratch space, then supplies the requested number of words on
each retry. The kernel never allocates. Exceeding the host's address range
is a resource failure, not a numerical answer. This is a test of the
rounding rule, not a choice of native runtime or fast path.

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

A resume payload isn't a list of GC roots. For example, a large argument
might be needed while entering the callee but dead when it answers. Neither
allocation points nor ownership transfers are described by `resume`.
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
- An arithmetic failure closes enclosing groups up to the nearest HTTP
  request, or the root if there isn't one. Stop peers as soon as the
  failure is known, but [wait for cleanup](../test/http.t/lifecycle.mjs)
  before replying. A [host fault during cleanup](../test/http.t/faults.mjs)
  must still reach the root, even if the same groups are already closing.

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

The [test emitter](../test/native/emit.ml) consumes one ordered definition
at a time. The executables start in C drivers, not Midnite's `main`. This
isn't a `midnite build` target. Inspect `sum_to.c` and the generated `.inc`
files in `_build/default/test/native/` after the test:

```sh
dune runtest test/native
_build/default/test/native/sum_to 10000000 0      # 50000005000000
_build/default/test/native/sum_to_opt 10000000 0  # 50000005000000
_build/default/test/native/plain                  # 8
_build/default/test/native/sample
_build/default/test/native/sample_opt overflow    # no call to observe
_build/default/test/native/piped_values
_build/default/test/native/paths | uniq -c        # schedules per trace and answer
_build/default/test/native/storage                # long chains and deep waits
_build/default/test/native/power                  # standalone arithmetic reference
```

In [`sum_to`](../test/cli.t/loop.nite) both arguments read the **old** `n`.
The ordered steps compute `n - 1` and `total + n` before `recur` transfers
either result. The [driver](../test/native/driver.c) tests the loop even at
`-O0` with sibling-call elimination disabled. The [same tests](../test/native/run.t)
run at `-O2`, including overflow checks with Clang/GCC builtins.

The [callback emitter](../test/native/emit_calls.ml) keeps entry and
resumption in the same C body. It uses local labels:

- **At a choice**: skip the first arm if the test is false. Lay out the two
  arms one after the other. A long chain of choices can nest in either arm
  without hitting the C compiler's nesting limit.
- **After a call with work left**: an immediate answer falls through. Only
  a wait adds a frame behind the callee's frames. A delayed answer jumps
  straight to the same assignment, even inside a branch.
- **After a block**: every exit assigns the block's result. An early exit
  jumps to the code the last exit falls into. There's no new invocation,
  no frame for the block and no need to nest the rest of a long `let` one
  level deeper for each `<-`.
- **At `recur`**: compute all the new arguments before replacing any old
  ones. Jump back **after** loading the captures. In `loop`, `count` can
  wait twice per turn and still needs `note` on the next turn. Compare
  [`exchange`](../test/native/storage.nite), which swaps two parameters.

Compare these [evaluation examples](../test/Language/Evaluation.nite):

- `plain` passes a plain callback to a general entry twice. C can't rely on
  JavaScript ignoring extra arguments. The two entries have different
  signatures even though neither of these calls can park.
- In `sample` let `observe` answer with an `Int`. The only saved local is
  the result of `inc`. The [driver](../test/native/observe.c) resumes two
  invocations in reverse order. Overflow in `inc` must prevent `observe`.
- In `piped_values` let `note` answer with a `String`. On the first wait
  `select` needs no locals but still has to make a closure. Its caller needs
  `note`. That new closure then survives both argument calls. The
  [driver](../test/native/piped.c) tries all eight combinations of immediate
  and delayed answers, interleaves two invocations and cancels at each wait.
  An old ticket must do nothing, even when a new invocation is waiting in
  the same storage after cancellation.
- The [branch tests](../test/native/paths.c) try every combination on each
  path. In `nested_choices` there's just one unfinished caller even inside
  both blocks. In `nested_argument` both failures and success reach one
  copy of `note(5)`. The success types differ, but this tagged `Err` has
  the same representation at both destinations.
- In `pending_caller`, let `pick` wait **again** before its caller can run.
  `note(2) + 10` needs a continuation with no locals. The other arm can
  forward the wait in `note(3)`. Both must keep the outer caller with `x`.

A local function can need **itself** without capturing itself. In
[`across`](../test/native/storage.nite), `go` captures `f`. But if `f(n)`
waits in `f(n) + go(n - 1)`, the caller needs `n` and `go`, not `f`.
Build `go` from its code and existing environment on entry. In `mixed`,
`go` also starts another turn. The answer to `go(0, f(n))` can't overwrite
`go`: the next turn will call it again.

In the [nested request test](../test/native/request.nite), two callers wait
at the same site in the same function. The driver supplies a different
handler context to each. The inner `finish` must see the inner context,
then the outer `finish` must see the outer one. Even one invocation can
wait under two different contexts. The driver tests that change directly,
without installing a Midnite `handle` in native code.

### Storage across a wait

Try `x1 = f(x0)`, `x2 = f(x1)` and so on. Return the last answer and at
most `f` needs saving across a call. Sum **all** the answers at the end
and almost every call needs one more value than the last. With 256 calls,
writing out each save and restore means 32,895 pairs. Making a table with
one entry per pair has the same problem. So does copying those values if
every call waits.

```sh
dune exec test/native/emit.exe -- --chains 256
```

The [experiment](../test/native/slots.mli) gives a stable slot only to a
value that crosses a possible wait. Ask two different questions:

- **When can we reuse the slot?** In [`window`](../test/native/storage.nite),
  `a = f(0)` and `b = f(1)` never have to survive the same wait. But `b`
  arrives **before** we read `a` to make the third call, `c = f(a)`. They
  need different places while running. Conversely, consider a chain of
  guards, each testing a new `x` and using it only on that guard's exit.
  On the path to the next guard its slot is free. All 256 guards in the
  [layout test](../test/native/test_slots.ml) need just two slots together:
  one for `f` and one for the current `x`.
- **Which slots are valid at this wait?** Describe a slot by ranges of
  resume points. The sum needs just 256 ranges. Check membership in the
  logical live set where it can change: at definitions, reads and branch
  boundaries. Even taking differences of successive large sets can cost
  quadratic space. Number the larger arm first: visiting a short exit first
  at each nested choice can split every long-lived input into many ranges.
  This numbering decides neither code order nor which names can share a slot.

Start with scratch slots on the running stack. Callees can borrow their
contents, not keep their addresses. On the first actual wait allocate a
frame and copy just the valid inputs. Index the ranges so that a late first
wait can skip an entire unused arm. Resume **in place**. A second wait can
reuse the storage but must save the new resume point, handler context and
caller link. The [driver](../test/native/storage.c) overwrites unreported
slots to check that stale values can't affect the answer.

Measure **reserved space** too. The sum can reserve 256 slots at the first
wait even though only `f` is live. In `taper` the sum feeds another long
chain that needs only `f`. Assign reusable slots going forwards along each
path, then **renumber** them by last use, putting the final survivors at
the start. Even a value defined at peak width can end up in slot zero.
Move to a smaller frame only when the remaining work fits in less than half
the space. That bounds total copying without a check at every write.

The gap can grow even if **no wait** needs more than one input. Compute
128 different values before choosing between 128 arms. Arm `i` returns
`f(xi) + xi`. All the values coexist before the choice, but only `xi`
survives the wait. Depending on the arm, the experiment can reserve one
slot or all 128. A packed copy would need only one in either case.

The callback experiment supports one back edge per resumable loop and
reserves the full width: a late wait on this turn can precede an early one
on the next. Compare [`filter_onto` and `partition_onto`](../stdlib/List.nite),
which each have two back edges. Neither the capacity nor the suspended
inputs tell us the [GC roots while running](#predictable-space).

In `layer` the driver builds 50,000 unfinished callers **one reply at a
time**. When the inner call waits again, link the new frames ahead of the
pending callers without walking them. Drain or cancel the chain iteratively.

A ticket identifies a turn of a [run](../test/native/calls.h), not a frame
address. Keep the run at a stable address through the last possible reply.
Only the outermost return to the driver makes the ticket usable: while
unwinding, some callers may still be missing. Return an immediate answer
directly or queue a reply for later. This single-threaded test can cancel a
published wait, not interrupt a running job or unwind protected cleanup.
Constructor fields and captures still use a small fixed store. A completed
answer can refer to it. [Read and discard the answer](../test/native/piped.c)
before reusing the store, **without** resetting the ticket counter.

### Measuring costs

Compare a caller that **can't** park with one that **never does**. Both
should avoid frame allocation. But scratch slots, the representation of
answers and how we deliver them can change the machine stack and throughput.
For example, with the test's 32-byte values, loading a reply before choosing
its destination made Clang on arm64 at `-O2` spill hundreds of copies on
every resume of a long chain. Loading it after dispatch avoided that work.
Check the instructions and `-fstack-usage`, not just the emitted source.

The long chains test growth, not how common wide waits are. Counting once
per source file in the standard library and the `.nite` files under `test/`
that passed checking, 464 of 507 `resume` sites needed at most two logical
inputs. Only two functions exceeded 16 inputs summed over all their sites.
These are **static** counts, not bytes or execution frequencies.

- Try packing just the live inputs on the waiting path for small functions.
  Compare with stable slots on the same programs. Bound the work to decide
  which to use: counting every input at every site can itself be quadratic.
- [`List.fold`](../stdlib/List.nite) has one such site, keeping the tail and
  the callback. Can they stay in registers when the callback is pure? What
  if that one site waits on **every element**?
- Measure a first wait followed by cancellation separately from running to
  completion. Copying a whole prefix can be cheap when it's full. Move `x1`
  to the end of the sum: even two live inputs can now span the whole frame.
- Compare explicit frames with switched stacks on many parked requests. Vary
  depth independently of the number of waits. Include pooled storage on
  both sides, distinguish reserved bytes from touched pages, and charge both
  for releasing references and completing cleanup on cancellation.

Generated C is one inexpensive way to try the model, not a choice of
backend or calling convention. Compare [Cranelift](https://cranelift.dev/)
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

For [a list of conditional calls](../test/test_ordered.ml), every element
already computed is live across both arms of the next choice. Even if the
code after the choice occurs only once, copying its live set at every join
costs quadratic space. Nor should we rebuild the union at every wait:
try keeping even-numbered locals for the outer computation and consuming
odd-numbered ones inside the block. Extend the full live set incrementally
for waits, and track the inputs of the arms separately for joins. Try
nesting the growing computation in the `then` arm as well as the `else`
arm: always rebuilding the same side can reintroduce the quadratic cost.

Measure what a checked file retains separately from what checking allocates.
At each level of `Pair(v, v)` the two parts can [share one frozen type](../test/test_core.ml).
Keeping separate copies doubles the space at every level. Sharing the final
result doesn't stop inference from visiting both parts again.

Can we explain why a [small arithmetic program](../test/cli.t/math.nite)
doesn't need HTTP, a scheduler or case tables? Account for
[initialisation](language.md#main-in-a-module):
even an unused top-level value can stop the program.
