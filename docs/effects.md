# Fallible bindings and managed effects

**Status.** [`Unit` and `Unit = …`](language.md#unit) and
[fallible bindings](language.md#fallible-bindings) are built. [Managed
effects](language.md#failures-and-effects) are a design, not syntax the
compiler accepts today. The [inference algorithm](#an-inference-proposal) is
a proposal, not a commitment to one implementation. See the
[milestones](#implementation-plan) for where to start.

A function can need a filesystem and it can fail. Those are two different
facts. A caller can supply the filesystem, deal with the failure, do both or
leave both to its own caller.

```midnite
fun load_all(paths) =
  List.map(paths, File.read)
```

The aim is for that to be the whole definition. The compiler infers:

```midnite
fun load_all(paths : List<String>) uses File.Read : List<Result<String, File.Error>>
```

`List.map` is the same function that maps `Int.to_string`. It calls its
argument for each element. An `Err` is one of the answers in the list, not
an instruction to stop. If a program wants to stop, it says so.

## Fallible bindings

**`=` binds a value. `<-` binds a success. If there is no success, that
`let` already has its answer.** This works in pure code, before there is
anything to handle.

```midnite
fun pair_results(first, second) =
  let
    Ok(left) <- first
    Ok(right) <- second
  in
  Ok(Pair(left, right))
```

This means:

```midnite
fun pair_results(first, second) =
  match first with
  | Err(problem) -> Err(problem)
  | Ok(left) ->
      match second with
      | Err(reason) -> Err(reason)
      | Ok(right) -> Ok(Pair(left, right))
      end
  end
```

The inferred type is `fun pair_results(first : Result<a, b>, second :
Result<c, b>) : Result<Pair<a, c>, b>`. Notice why the failure branch builds
`Err(problem)` again: `first` itself has the wrong success type.

| Binding in a `let` | What happens when it is reached |
|---|---|
| `answer = read()` | Bind the whole answer, including an `Err`. |
| `Unit = note()` | Require the whole answer to be `Unit`. Bind no name. |
| `Ok(x) <- read()` | Bind the payload to `x`, or give this block `Err(error)`. |
| `Ok(Unit) <- write()` | Require a `Unit` payload, or give this block `Err(error)`. |
| `Ok(_) <- write()` | Require success, ignore any payload. Still pass on `Err(error)`. |
| `Some(x) <- parse()` | Bind the payload to `x`, or give this block `None`. |

- Work out each right side exactly once when reached, in declaration order.
  On failure skip the remaining bindings **and** the expression after `in`.
  There is no function-level return and no rollback.
- The expression after `in` gives the answer on success. No automatic `Ok`
  or `Some`. It must allow the same failure as each step: the same outer
  type and, for `Result`, the same error type. Use `Result.map_error` or a
  `match` where the caller has to choose what a failure means.
- The outer constructor is the standard `Ok` or `Some`. Its pattern must
  cover **every success**. `Ok(Pair(x, Unit))` can do that; `Ok(Some(x))`
  leaves out `Ok(None)`. Names obey the ordinary scope and no-shadowing
  rules. Ordinary `Ok(x) = …` could fail, and `_ = …` would discard the whole
  answer. Neither is legal.
- These are bindings, not an expression operator. Only look for adjacent
  `<` and `-` where a binding delimiter can stand. `n<-1` in an expression
  still means `n < -1`. Newlines must not be needed to find the next step.
- A helper like `pair_results(read(), read())` receives **two evaluated
  arguments**. To avoid the second read on failure, put the calls on the
  right of two successive `<-` bindings instead.

Here is how this will work with the proposed console operations. `ask`
prompts, reads and trims a name. A blank name falls back to `Guest`. Failure
to read a name skips the final write. Extracting the inner block into a pure
function changes neither case.

```midnite
fun badge() =
  let
    Ok(first) <- ask("First name?")
    Ok(last) <- ask("Last name?")
    initials =
      let
        Some(a) <- String.at(first, ~index = 0)
        Some(b) <- String.at(last, ~index = 0)
      in
      Some(Char.to_string(a) <> Char.to_string(b))
  in
  initials
  |> Option.with_default(~fallback = "Guest")
  |> Console.write_line()
```

The scope is the reason not to use a function-level `try`. Nor is this a
way to pass the rest of the block as a callback. An arbitrary function can
call a callback zero, one or many times. A `List.map` could keep writing
after a failed write. Here the two missing branches have fixed meanings.
`and_then` and a pipeline are still useful for a chain that only needs the
last answer.

## What a call needs

An `effect` names a **group**. The author puts together operations that a
caller would normally grant together and a handler would normally implement
together. For example, in `File`:

```midnite
effect Read =
  fun list(directory : String) : Result<List<String>, Error>
  fun read(path : String) : Result<String, Error>
end

effect Write =
  fun write(path : String, ~contents : String) : Result<Unit, Error>
  fun remove(path : String) : Result<Unit, Error>
end
```

The operation is `File.read`, the group is `File.Read`. The declaration
specifies the answer; it is not a `foreign fun` or a grant of access.
The operations can be passed as values. Calls, including named arguments
and pipes, look like ordinary calls. There is no `!`, `async` or `await`.

```midnite
fun echo() =
  let
    Unit = Trace.note("waiting")
    Ok(line) <- Console.read_line()
    Ok(Unit) <- Console.write_line(line)
    Unit = Trace.note("sent")
  in
  Ok(Unit)
```

Inferred, given the indicated groups and a common console error type:

```midnite
fun echo() uses Console.Read, Console.Write, Trace.Log : Result<Unit, Console.Error>
```

### An annotation is a promise

- `uses` follows the parameter list of **the invocation it describes**. It
  is not part of the return value. A written return type without `uses`
  promises no escaping operations. On a written function type, the same
  rule applies at each arrow.
- With neither a return annotation nor a written effect bound, infer the
  requirements from the definition. Annotating a parameter alone doesn't
  close the enclosing function. A `?` promises a `Bool`, not purity.
- The proposed interpretation of `uses` is an **upper bound**. A pure
  callback fits where a clock-reading callback is allowed, not conversely.
  Check a body against its written contract; give callers that contract,
  even if this particular body would have inferred a smaller one. Purity
  means no escaping operation, not termination or freedom from arithmetic
  errors.

```midnite
fun snapshot() uses Clock.Time : (Int) -> Bool =
  let now = Clock.now() in
  fn (deadline) -> deadline <= now

fun live() : (Int) uses Clock.Time -> Bool =
  fn (deadline) -> deadline <= Clock.now()
```

`List.map([], snapshot())` reads the clock once. `List.map([], live())`
reads it zero times. Both calls need a clock under the static contracts:
the checker does not prove that a list is empty. A function taking a pure
predicate can take the result of `snapshot()` but not the result of `live()`.

### One higher-order function

```midnite
fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>

fun both(left, right) = Pair(left(), right())
fun later(left, right) = fn () -> both(left, right)
```

The first line is a signature. The other two definitions need no annotation
and know nothing of any specific operation. Their short signatures are:

```midnite
fun both(left : () uses e -> a, right : () uses e -> b) uses e : Pair<a, b>
fun later(left : () uses e -> a, right : () uses e -> b) : () uses e -> Pair<a, b>
```

A shared `e` does **not** require two callbacks to need identical groups.
Both have to fit the allowance. The smallest sufficient allowance is their
union. `both(Clock.now, Dice.roll)` needs both groups now. The expression
`later(Clock.now, Dice.roll)` is pure now and its answer needs both when
called. Two callbacks returned side by side can keep independent bounds.

A type like `Plan<Bool>` in place of `Bool` would have required another
`List.find` to wait for the predicate. Explicit provider arguments work but
make every intervening function take and forward them. Keep the ordinary
answer and the ordinary higher-order function. Let the compiler arrange for
the providers, and the checker say which ones must be there.

## Handlers

A handler interprets operations in one expression. A reusable handler is
an ordinary function. Here the clock has a single operation:

```midnite
fun fixed(run : () uses Clock.Time, e -> a) uses e : a =
  handle run() with
  | Clock.now() -> 42
  end
```

`fixed(Clock.now)` is pure. So is `fixed(fn () -> 0)`: a computation need
not use all the groups offered. `fixed(Dice.roll)` still needs `Dice.Random`.

- Each group selected by the branches must be covered in full, each
  operation exactly once. Unselected groups pass through. There is no
  catch-all forwarding clause. Adding an operation to a group must expose
  every handler that needs a decision about it.
- The nearest handler of a group answers its operation. **Answers run in
  the enclosing environment**, outside the entire answering handler.
  `Clock.now() -> Clock.now()` in a branch delegates to the outer clock;
  `Clock.now() -> Dice.roll()` introduces a need for dice. Neither recurses
  into the new handler. A branch supplies one answer; there is no operation
  for capturing, abandoning or resuming the caller's continuation.
- A branch binds the operation's arguments in declaration order. An actual
  call, including a forwarding call, follows the usual named-argument rule.

```midnite
fun with_draft(draft : Draft, run) =
  handle run() with
  | File.list(dir) -> File.list(dir)
  | File.read(path) ->
      if path == draft.path then
        Ok(draft.text)
      else
        File.read(path)
  end
```

This still needs `File.Read`. Answering both operations from a list of
sources instead gives a handler with this contract:

```midnite
fun with_sources(files : List<Source>, run : () uses File.Read, e -> a) uses e : a
```

An index generator's `with_sources(sample, render)` is pure. Supplying
`update` instead still needs `File.Write`. Splitting listing into a third
group saves one forwarding branch here, but every function that both lists
and reads must then say so. Group boundaries are a library decision, as is
whether removal belongs with writing.

### State without a reference

```midnite
fun count_writes(run) =
  handle run() with count = 0
  | File.write(path, contents) ->
      Pair(File.write(path, ~contents), count + 1)
  | File.remove(path) -> Pair(File.remove(path), count)
  end
```

Think of a fold over the operations. Work out the initializer once, outside
the new handler, before running the target. `count` names the current state
in the branches only. Each branch returns `Pair(answer, next_state)`.
The operation's caller gets only `answer`. The whole expression gives
`Pair(result_of_run, final_state)`. The initial and subsequent states have
one type. Without a state binding there are no extra pairs.

This counts attempted writes, including ones the outer handler denies. It
forwards both operations, so it still needs `File.Write`. A handler that
records proposed edits and does not forward them removes that requirement.
A handler for both groups can make a change visible to the next read:

```midnite
fun with_files(initial, run) =
  handle run() with files = initial
  | File.list(dir) -> Pair(Memory.list(files, ~directory = dir), files)
  | File.read(path) -> Pair(Memory.read(files, ~path), files)
  | File.write(path, contents) ->
      Pair(Ok(Unit), Memory.put(files, ~path, ~contents))
  | File.remove(path) -> Memory.remove(files, ~path)
  end
```

Here `Memory` is ordinary pure code over a list of files. The groups share
one state. Nested handlers have independent states, even for the same group.
An `Err` does not rewind either one. A caller can choose the original
immutable snapshot instead of the final one on error. That cannot undo a
real write.

### A function can outlive a handler

```midnite
fun watch(path) =
  let original = File.read(path) in
  fn () -> File.read(path) /= original

fun watch_in(files, path) : () uses File.Read -> Bool =
  Pair.first(with_files(files, fn () -> watch(path)))
```

`watch` reads now and again later. `watch_in` handles the first read only.
The function captures `path` and `original`, **not the ambient handlers**.
It uses the caller's handlers when invoked. This also makes the final state
of a finished handler final. To pin an interpretation, capture the ordinary
immutable data and install a handler *inside* the returned function.

This rule includes functions in lists, pairs, operation answers and handler
state. A handler around the creation of a function that only writes later
may do nothing. That is a lint question. Claiming the returned function is
pure is a type error. **The compiler enforces promises; the linter questions
intentions.**

## Managed programs

Every top-level initializer, including `main`, must be pure. A function
requiring an effect can be stored there. It cannot be invoked there unless
its requirements are handled. Importing a module still computes its values,
including its `main`; it does not launch an application.

```midnite
import Cli
import File
import Index

fun start() uses File.Read : Cli.Exit =
  match Index.check() with
  | Ok(True) -> Cli.Success
  | Ok(False) -> Cli.Failure("The library index is out of date.")
  | Err(problem) -> Cli.Failure(Index.describe(problem))
  end

main = Cli.program(start)
```

- `midnite run` prints an ordinary `main` as today. Even a bare
  `Cli.Failure("stale")` is just data. Only the checked standard `Cli.Program`
  of the selected entry requests invocation. Do not dispatch on a runtime
  tag named `Program`, or by trying to call whatever the value holds.
- A CLI action must return **`Cli.Exit`**. It is the application's decision
  that `Ok(False)` means an unsuccessful command. There is no runner rule
  for `Bool`, `Int`, `Option` or `Result`. Proposed first exits: silent
  `Cli.Success` with status 0, `Cli.Failure(message)` on stderr with status 1.
  Other statuses and reporting are open.
- The host is the outermost provider. Check that the action's remaining
  groups are supported **before starting**. That is different from a
  supported write returning `Err(File.Denied(path))`. A type promising to
  use only `File.Write` is not permission to write every path. The host's
  policy and any sandbox are separate from effect inference.

## An inference proposal

Keep [Midnite's ordinary inference](language.md#type-inference). Borrow the
separation of invocation effects from results from Koka, and use directional
constraints from work on subeffects. This section describes a rank-1 model
tried in an independent checker. It is not a soundness or principal-typing
proof for the language.

### Immediate and latent requirements

An expression has a value type and an immediate requirement. Each function
type inside the value type has its own invocation requirement. These are
finite sets of nominal group identities in an open universe: a new client
module can declare groups that a library has never heard of. Aliases change
the spelling, not the identity. A set does not encode stack depth.

- Looking up an operation is pure. Calling it needs its group. Constructing
  a function is pure; its body determines its invocation requirement.
- A call needs evaluation of the callee and each argument, plus invocation
  of the callee. Do not charge it for invoking every function inside its
  arguments or answer. A conditional covers its condition and both possible
  branches even though only one runs. Likewise for `match` and `<-`.
- For a handler covering groups `M`, with target requirements `T`, initial
  requirements `I` and branch requirements `Bᵢ`, the immediate requirement
  is `I ∪ (T ∖ M) ∪ B₁ ∪ … ∪ Bₙ`. Never subtract `M` from a returned
  function's type, the initializer or the answers.
- Check actual functions against expected functions **directionally**:
  ordinary shapes agree, parameters reverse direction, results preserve it,
  and actual invocation requirements must fit the expected allowance.
  A function demanding a pure callback is not a substitute for one that
  accepts a clock-reading callback. Preserve direction in known covariant
  immutable data parameters; treat other parameters as invariant for now.
  There is no conversion between nominal types or between `Int` and `Float`.

### A small constraint language

For variables `x`, `y`, group `L` and fixed finite sets `U`, `M`:

```text
Has(x, L)       L ∈ x             a required group
Max(x, U)       x ⊆ U             an upper bound
Edge(x, M, y)   x ∖ M ⊆ y         what flows from x to y past a handler
```

An ordinary flow has an empty mask. Several incoming edges yield a union
in the least solution. For a fixed written allowance, check the body against
its maximum and expose the declared set to callers. For `uses A, e` with
fixed labels `A`, express `r = A ∪ e` as `A ⊆ r`, `e ⊆ r`, `r ∖ A ⊆ e`.
There is no disjointness requirement.

This does **not** solve arbitrary set equations. In particular, requiring
`x ⊆ e₁ ∪ e₂` for two unknowns can force a choice of which one must contain
a label, with no unique least solution. Two flows *into* one answer are not
that problem. The trial notation allowed at most one variable per written
bound, not one variable per function.

**Why not just unify rows?** Consider `fun sample(run) = Pair(fixed(run),
run())`. The same monomorphic callback is used inside and outside a handler.
A direct translation using equality on open rows with duplicate labels can
ask for `r = <Clock.Time | r>`. No finite row solves that. Here the answer
is `(r ∖ {Clock.Time}) ∪ r`, simply `r`. The same distinction matters under
two different handlers and in recursion. This is a limitation of a small
equality control, not a result about the full Koka compiler.

### Solving and exporting a fixed graph

For one label, remove edges that mask it. Each remaining edge is a Boolean
implication. `Has` forces true and an excluding `Max` forces false. Propagate
from forced sources. Reaching a forced false is a contradiction; otherwise
exactly the reached nodes give the least solution. Labels are independent,
and a finite graph forces only finitely many of them.

A symbolic implementation can summarize paths for labels not known yet:

1. Start each node with an unmasked path to itself. Combine masks by **union**
   along a path and **intersection** across alternative paths. Distinguish
   an unreachable node from one reached with an empty mask. After first
   reach, revisit a pair only when its finite mask shrinks. This terminates
   even on cycles.
2. Send required labels forward unless blocked. Send a maximum `U` backward
   through a path with mask `M` as `U ∪ M`. Intersect competing maxima.
3. Check contradictions even at nodes about to be hidden. Keep the bounds
   and paths among visible nodes. This projection is exact for this graph:
   pin the visible sets and propagate from them and the original facts. Any
   hidden conflict would have reached a visible maximum or been found
   internally. Any unwanted addition to a pinned set would violate a visible
   fact or path. The least hidden assignment therefore supplies a witness.

For a fixed ordinary type shape, this suggests an interface and a test
oracle. Start positive, flip at function arguments, preserve at results
and covariant data, check invariant positions both ways. At negative arrow
occurrences the client supplies requirements `Xᵢ` with caps `Uᵢ`; at positive
ones it supplies allowances `Yⱼ`. With mandatory labels `Bⱼ` and masks
`Mᵢⱼ`, accept precisely when:

```text
Xᵢ ⊆ Uᵢ                                       for every capped input i
Bⱼ ∪ ⋃ᵢ (Xᵢ ∖ Mᵢⱼ) ⊆ Yⱼ                     for every output j, reachable i only
```

Keep occurrences distinct. To compare contracts with the same ordinary
shape and sharing, ignore contributions already mandatory at an output or
excluded at their input. The remaining domain of each contribution is
finite or the complement of a finite set. Empty and singleton inputs witness
differences. Compare these profiles, not just printed signatures.

### Quantification

Generalize `fun` declarations, not ordinary values or parameters. Keep
levels, the occurs check, and Midnite's rules for mutually recursive groups
and completely annotated recursion. Generalize only a local function's own
variables, not those of a captured value. Instantiate the projected contract
freshly at each generic use, including across files.

A declared `e` means **for every choice of `e`**. It is not a hole to fill
with a convenient group. After closure a forced label on a rigid parameter
fails for the empty choice; a finite cap fails for a fresh label; a path
between distinct independent rigid parameters fails for a fresh unmasked
label in the first and not the second. In the closed graph these checks
suffice by the projection argument. For a local declaration, send bounds
on captured rows back to the enclosing scope. A flow from a captured row
to a fresh rigid parameter caps the capture at the mask. A flow the other
way would make one finite capture cover arbitrary fresh labels: reject it.

### What is still open

**What can a programmer write?** Keep exact information between modules.
The shortest reasonable signature need not describe all of it. For example:

```midnite
fun split(run) = Pair(fixed(run), run)
```

| `run` needs | `split` needs now | Returned function needs |
|---|---|---|
| nothing | nothing | nothing |
| clock | nothing | clock |
| dice | dice | dice |
| clock and dice | dice | clock and dice |

One shared `e` everywhere asks for the clock too early. Giving both the
input and returned callback `Clock.Time, e` adds a clock even to a returned
pure function. Likewise a function that runs `f` now and returns a function
calling both `f` and `g` needs just `f` now, both later. A callback can also
be capped at a clock but contribute nothing when pure. Decide how `check`
and `docs` show masks, multiple sources and caps, and whether every inferred
contract must be writable. Do not re-import a lossy rendering as a type.

**What if an ordinary type variable becomes a function later?** In
`fun keep(flag, x, y) = Pair(if flag then x else y, x)`, ordinary sharing
can give `(Bool, a, a) -> Pair<a, a>`. With a pure `x` and clock-reading `y`
this can unnecessarily assign a clock to the second component. An optional
experiment kept the directed paths between abstract slots until their
shapes became known. It preserved the purity of `x`, but needed richer
signatures for two private library helpers. This is a separate trade-off,
not a decision to introduce general subtyping.

**What has not been proved?** The graph argument assumes the constraints
are correct. A language proof still needs the typing and evaluation rules,
substitution, generalization, typed handler stacks and correspondence to a
runtime. The checker tried fixed operation signatures, including arguments
and results containing functions. Generic operations would require checking
an answer for every instantiation. Record updates, full variance, ambiguous
higher-order top-level values and the interaction with all existing checks
need production work. The all-pairs closure was for clarity, not a performance
target.

## Implementation plan

1. **`Unit` (built).** Ordinary library declaration and default import. Check
   `Unit = …` as a constructor pattern, without giving a name or skipping the
   expression. See [the CLI example](../test/cli.t/library/unit.nite).
2. **Fallible bindings (built).** `Frontend.Ast.Fallible` keeps the pattern,
   right side and location of `<-`. The pattern has to cover every success
   and the rest of the block has to allow the same failure. The checker
   reuses the coverage check of `match`. The JavaScript backend tests the outer
   constructor and returns the failure unchanged, without a callback. See
   [the CLI example](../test/cli.t/library/fallible.nite) for nested blocks
   and a final self-call.
3. **Invocation requirements.** Start with small group declarations and
   checker tests, no host I/O. Integrate ordinary and effect inference,
   pure initialization, recursion, aliases, interfaces, annotations and
   diagnostics. Preserve `Eq`, `Comparable`, named arguments, fields and
   module visibility. Migrate callback contracts, not function bodies.
   Decide on signature display and evaluate the precision trade-offs above.
4. **Handlers.** Settle evaluation order and the calling convention. Start
   with stateless, exhaustive handlers and explicit forwarding. Add state,
   nesting, then tests of escaping functions at different handler depths.
   Fully handled programs should need no external permissions.
5. **Real applications.** Introduce `Cli`, `Console`, `File`, host providers
   and managed `midnite run`. Settle library names and exports, supported
   groups and how the program type carries the action's requirements.
   Run a greeting and the index generator without a translator.
6. **Structured concurrency later.** Suspension, scheduling, cancellation,
   resource lifetimes and how child tasks inherit handlers are not settled.
   Neither concurrency nor a type class mechanism is a prerequisite here.

### Two decisions before executing effects

- **Order.** The order of a `let` is settled. Specify the order for operands,
  constructors, list elements, updates, callees and arguments across all
  backends. Test `Pair(read(), read())`, `[update(), update()]` and
  `read() |> choose()()`. The [pipe rule](language.md#the-pipe-operator)
  says the last one means `choose()(read())`. If the callee is evaluated
  first, `choose()` runs before `read()`. Do not silently assume both
  textual pipeline order and callee-first equivalence. Effect sets settle
  neither timing nor order.
- **Runtime representation.** A reference translation passed dictionaries
  and state `w` and returned `Pair<answer, w>`. A handler added a frame
  `Pair<local, w>`. This works until a monomorphic local function value is
  called on two different stack shapes: its first use fixes the hidden
  type. Separating captured data from a generic invocation function worked
  for a limited set of closures. Compare a uniform hidden environment,
  evidence passing, specialization and hybrids. Do not generalize ordinary
  values just to fix a backend translation. Keep pure calls inexpensive,
  avoid process-global handler state and leave room for suspension.

## Regression cases and evidence

The [CLI tests](../test/cli.t/run.t) cover the pure sequencing cases and the
compiler tests cover the corresponding errors. The cases involving effects
are still targets for production tests. The evidence below came from separate
experiments, not a single compiler. The execution probes translated limited
source forms to pure Midnite or used handwritten JavaScript. The independent
inference checker did not execute programs.

- **Sequencing.** Test the pure `pair_results` above with different success
  types, first and second failures, a pure `Option` block inside a `Result`
  block, repeated `Unit`, and a final self-call for 100,000 steps. On a
  failed prompt in an inner `let`, a following outer trace must still run.
  A pure test of the same scope rule: in `let Some(n) <- String.to_int(text)
  in Some(n div divisor)`, use invalid text and a zero divisor. An outer
  `Option.with_default` must supply its fallback without dividing.
  The direct match translation kept the loop. Among six alternatives only
  function-level propagation skipped the outer trace. The permissive
  `_ = …` control silently lost a failed write.
- **Errors.** At `<-`, say e.g. “this step has error type `Console.Error`,
  but the rest of this `let` has error type `Problem`”; suggest
  `Result.map_error` or `match`. At `Ok(Some(x))` show `Ok(None)` as the
  missing success. Reject `let Some(n) <- String.to_int(text) in n`, mixed
  failure kinds, shadowing and `Unit = Ok(Unit)`. For effects, point to both
  the promise and the operation or callback that exceeds it. Name the
  missing operation of an incomplete group and the expected next state of
  a stateful answer.
- **Filesystem.** Make the Markdown index from the sorted `.nite` filenames
  and each module's `## ` summary. Compare to the generated library index,
  not a hard-coded byte count. Test absent, stale, unchanged, malformed and
  denied inputs. A missing target is recoverable by `match`. A draft
  replaces one read and never writes. With an initially missing index,
  `check`, two updates under `count_writes` and `check` again gave
  `Ok(False)`, `[Ok(Updated), Ok(Unchanged)]`, one write and `Ok(True)`.
  Replaying from the same immutable input gave the same answer.
- **Escapes.** Call one `watch_in` result under original, edited and restored
  files, with an extra counter around the middle call. Expect `False`,
  `True`, `False`. Invoke one staged write first under a denying provider,
  then a writable one. Only the second destination changes. A handler
  around creation alone cannot remove the write requirement.
- **Entry.** Import a writable program from a read-only one. Loading both
  must perform zero operations. Launch just the selected one. Test an
  unsupported group separately from a denied path. Check child-process
  status and both output streams, including ordinary `main` values.
- **Inference.** Before `Unit`, all eight library modules checked with
  ordinary function annotations erased and with 15 callback signatures
  changed to pass on `e`. The ordinary shapes and effect profiles agreed
  for all 53 non-foreign definitions in the ordinary sharing mode. The
  unchanged, explicitly pure `List.map` correctly rejected `File.read`-like
  callbacks. Test both public and private helpers in `List`, `Option` and
  `Result`.
- **Independent checks.** For every ordered pair of subsets of three
  groups, one new to the client, compare the inferred requirements of the
  combinators and handlers with explicit sets. The probe matched 1,064
  signatures per configuration across two library variants and two sharing
  modes. It rejected 60 negative examples. Brute-force Boolean models of
  7,096 small graphs agreed on 604,827 projected assignments, 129,072
  boundary checks and 80,768 universal checks. These are small model checks,
  not counts of programs or a proof about the whole compiler.

## Reading

- [Koka: effect polymorphism](https://koka-lang.github.io/koka/doc/book.html#sec-polymorphic-effects),
  [tail-resumptive operations](https://koka-lang.github.io/koka/doc/book.html#sec-opfun)
  and [Zig: I/O as an interface](https://ziglang.org/download/0.16.0/release-notes.html#IO-as-an-Interface).
- Tate and Leijen, [Convenient Explicit Effects using Type Inference with
  Subeffects](https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/effects-techreport-2010.pdf),
  especially §§4.8–4.9; Pretnar, [Inferring Algebraic Effects](https://doi.org/10.2168/LMCS-10%283%3A21%292014),
  §§2.3, 4–6.
- Leijen, [Koka: Programming with Row-polymorphic Effect Types](https://doi.org/10.4204/EPTCS.153.8),
  §§2.3–2.4; Ikemori et al., [Sound and Complete Type Inference for Closed
  Effect Rows](https://doi.org/10.1007/978-3-031-21314-4_8); the
  [Koka type checker](https://github.com/koka-lang/koka/tree/facb7932ce6871fdb063f762a304bd8238f35fba/src/Type).
- Compare [Zig `try`](https://ziglang.org/documentation/0.15.2/#try),
  [Rust `?`](https://doc.rust-lang.org/reference/expressions/operator-expr.html#the-try-propagation-expression),
  [Gleam `use`](https://tour.gleam.run/advanced-features/use/),
  [OCaml binding operators](https://ocaml.org/manual/5.3/bindingops.html) and
  [Elixir `with`](https://hexdocs.pm/elixir/Kernel.SpecialForms.html#with/1).
