# Why invocation requirements work this way

For writing Midnite, see [invocation requirements](language.md#invocation-requirements),
[handlers](language.md#handlers) and [structured concurrency](language.md#structured-concurrency).
These are the counterexamples behind the design and the argument for the
constraint model. The argument is about a fixed graph, not a proof of type
soundness or principal types for the language.

## Why not unify effect rows?

Suppose `fixed` runs its argument under a clock handler:

```midnite
fun sample(run) = Pair(fixed(run), run())
```

The **same** callback runs inside and outside the handler. A simple equality
model with duplicate labels can end up asking for `r = <Time | r>`, with
no finite solution. For sets the answer is `(r ∖ {Time}) ∪ r`, just `r`.
The set describes what the caller must supply, not how deep the stack is.
This is a counterexample to that simple model, not to row polymorphism in
general.

Direction matters too. A pure callback can be used where a clock is allowed.
A function that *demands* a pure callback cannot replace one that accepts a
clock-reading callback. The direction reverses at each function parameter.

## Why `fits`?

There are three relationships a signature needs to preserve:

- **A cap.** A callback can be allowed at most `Time` while the call needs
  only what the callback actually uses. Writing `uses Time` on both arrows
  charges even a pure caller for a clock. `uses e` on both, with
  `where e fits (Time)`, preserves the pure call.
- **Different needs now and later.** `Pair(fixed(step), step)` can cover
  the clock now without taking it away from the returned callback. If
  `step` needs `e`, the call needs `rest` where `e fits (Time, rest)`.
  The returned callback still needs `e`. Subtracting groups from the whole
  call fails when a second callback needs a clock that only the first has
  covered.
- **One allowance must fit another.** Consider an adapter whose type argument
  occurs in both directions:

```midnite
type Adapter<a> = Adapter(wrap : (a) -> a)
fun preview(adapter, job) = Pair(job(), adapter.wrap(job))
```

For `Adapter<() uses Time -> Int>` and a pure job, `preview` is pure, but the
wrapped job may need `Time`. A job needing `Dice` doesn't fit. One shared
variable overcharges the call; two independent variables miss the check at
`wrap(job)`. A bound expresses exactly the missing relationship:

```midnite
fun preview(adapter : Adapter<() uses allowed -> a>, job : () uses needs -> a)
  uses needs : Pair<a, () uses allowed -> a>
  where needs fits (allowed)
```

We also tried writing a cap and a separate exclusion per contribution.
That worked for independent callbacks but couldn't express `preview`. All three cases
are inclusions of the form `x ∖ M ⊆ y`, with a fixed set of groups `M` and
an empty `y` for a cap.

Why only one variable on the right? In `e fits (h, k)`, a group in `e` could
belong to either `h` or `k`. There is no least choice, and the caller might
need `h` now and `k` later. Combining known contributions in `uses h, k`
doesn't require making that choice.

## Why projection works

A module can be used with a group that didn't exist when it was checked.
Enumerating the known groups in its interface would give a wrong answer for
that client. Instead consider just one arbitrary group `L`:

- A required group forces membership. A maximum excluding `L` forbids it.
- A path from `x` to `y` carries membership by implication, except on edges
  whose mask `M` contains `L`. Remove those edges.
- Propagate from forced sources. Reaching a forbidden node is a contradiction;
  otherwise the reached nodes are the least solution. Groups are independent.

This gives a finite summary for **all** groups, including fresh ones. Masks
combine by **union along a path** (one handler anywhere suffices) and
**intersection across paths** (every way through must cover the group).
No path is different from a path with an empty mask. After first reach a
mask can only shrink, so even cycles stabilise.

Send requirements forwards and maxima backwards. A maximum `U` reached
through mask `M` permits `U ∪ M` at the source; intersect competing maxima.
Check for contradictions before hiding internal nodes. Keep only facts,
maxima and paths among visible nodes.

To see why nothing was lost, pin any visible sets satisfying that summary
and propagate again in the original graph. A hidden contradiction would
have been internal or would have reached a visible maximum. An unwanted
addition to a pinned set would violate a visible fact or path. The least
hidden assignment is therefore a witness extending the visible one.
The [solver tests](../test/test_requirements.ml) compare
[`Requirements.project`](../lib/semantics/requirements.mli) with exhaustive
search, including a group mentioned nowhere in the graph.

Two consequences are easy to miss:

- When checking a definition, a declared `e` means **every** choice meeting
  the *written* bounds. The body can't supply an extra assumption to justify
  itself. The empty choice tests mandatory groups; a single group, possibly
  fresh, can witness a failing implication. At a call the least sufficient
  choice works instead.
- If `x ⊆ U`, then `x ∖ M = x ∖ (M ∩ U)`. A pure callback can't leak a private
  clock through a mask. Removing irrelevant groups only when printing would
  let a definition fail a visibility check yet pass with its own printed
  signature copied onto it.

## What is shared?

```midnite
fun stage(flag, x, y) =
  let chosen = if flag then x else y in
  Pair(x(), fn () -> chosen())

fun keep(flag, x, y) = Pair(if flag then x else y, x)
```

In `stage` the ordinary types of `x` and `y` agree before either is known
to be a function. Sharing one invocation variable as well would charge
`x()` for `y`. Only the returned function can call `y`. Moving `x()` above
the choice shouldn't affect that. Even a local `fun get() = x` can be
complete before a later `get()()` reveals that `x` is callable.

In `keep` the shape is *still* unknown at generalisation. The ordinary
`(Bool, a, a) -> Pair<a, a>` can unnecessarily give the second component a
clock. A trial that kept directional relationships even between abstract
types avoided this, but required richer signatures for ordinary library
helpers. That is the precision we gave up to avoid general subtyping.

## Which type arguments can widen?

`Key<job>` can store a job and an unrelated `() -> Int` cache. Making
`job` invariant just because the key now stores a function breaks a
[client](../test/equality.t/callbacks.nite) comparing jobs with different
callback allowances. Treating *all* parameters as covariant lets a
`Consumer<() -> Int>` masquerade as a `Consumer<() uses Time -> Int>`.
It could then call a clock without a handler.

Follow each parameter through the fields. A function input reverses the
direction, a result preserves it. A parameter reached in the reverse
direction needs both ways: we don't offer a separate contravariant mode
for named types. Passing through such a position in another named type
also needs both ways. Propagate that fact until no more positions change.
At most one change per parameter is possible, even for types that swap
parameters when they recur. These positions, not the private fields, are
part of an opaque type's contract. Making a parameter invariant can break
clients, whether or not the type implements `Eq`.

## Handlers, jobs and lifetimes

**Why not pass the state in the result type?** A translation returning
`Pair<answer, w>` changed the hidden state to `Pair<local, w>` at each
handler. Calling a monomorphic function value at two different depths then
failed: its first use fixed `w`. Passing handlers at invocation instead
lets a closure retain its data without retaining a handler that has ended.

**Why is scheduling a requirement even for pure jobs?** A race can reveal
a host choice. An ordinary operation asking permission could be answered
with `Unit`, making that choice look pure. Running the jobs *in* a handler
answer would instead give them the handler's parent, not the handlers at the
call. A simulated scheduler can discharge this requirement because it also
controls time and excludes competing external I/O.

**Why own the whole group?** An opaque job handle could still escape hidden
in a closure. Joining before return avoids lifetime parameters. Copying
handler state per job would need a merge rule even for functions; retrying
a conflicting answer could repeat a write. Taking turns for whole answers
avoids both. Cancellation must also wait for cleanup: registering cleanup
*after* acquiring a host resource leaves a gap in which the answer can be
lost. This is why file descriptors never travel in Midnite answers.

## Further reading

- [Koka: effect polymorphism](https://koka-lang.github.io/koka/doc/book.html#sec-polymorphic-effects)
  and [tail-resumptive operations](https://koka-lang.github.io/koka/doc/book.html#sec-opfun).
- Tate and Leijen, [Convenient Explicit Effects using Type Inference with
  Subeffects](https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/effects-techreport-2010.pdf),
  §§4.8–4.9; Pretnar, [Inferring Algebraic Effects](https://doi.org/10.2168/LMCS-10%283%3A21%292014),
  §§2.3, 4–6.
- [Structured Asynchrony with Algebraic Effects](https://www.microsoft.com/en-us/research/wp-content/uploads/2017/05/asynceffects-msr-tr-2017-21.pdf),
  [Trio nurseries and cancellation](https://trio.readthedocs.io/en/stable/reference-core.html)
  and [asynchronous timeouts and resources in Kotlin](https://kotlinlang.org/docs/cancellation-and-timeouts.html#asynchronous-timeout-and-resources).
