# Fallible bindings and managed effects

**Status.** [`Unit` and `Unit = …`](language.md#unit) and
[fallible bindings](language.md#fallible-bindings) are built. `midnite check`
checks [invocation requirements](language.md#invocation-requirements),
including effect groups, operation signatures, `uses` and
[`fits` bounds](language.md#bounds-on-effect-variables) across modules.
`check` and `docs` [write these contracts](#writing-the-contract) as signatures.
[Handlers](#handlers), including [state](#state-without-a-reference), are
built. The JavaScript backend compiles operations and passes
[the caller's handlers](#calling-convention). `midnite run` launches
[managed programs](#managed-programs) and supplies
[console input and output](language.md#the-console),
[file operations](language.md#files-and-permissions), timers and
[a scheduler](#structured-concurrency). File access is denied by default.
[`midnite test`](language.md#tests-and-examples) runs pure tests of the
same programs under explicit handlers. See the [milestones](#implementation-plan).

A function can need a filesystem and it can fail. Those are two different
facts. A caller can supply the filesystem, deal with the failure, do both or
leave both to its own caller.

```midnite
fun load_all(paths) =
  List.map(paths, File.read)
```

With `import File` that is the whole definition. The compiler infers:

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

Here is how this works with the [console](language.md#the-console). `ask`
prompts, reads and trims a name. A blank name falls back to `Guest`. Failure
to read a name skips the final write. Extracting the inner block into a pure
function changes neither case.

```midnite
import Console

fun ask(prompt) =
  let
    Ok(Unit) <- Console.write_line(prompt)
    Ok(line) <- Console.read_line()
  in
  Ok(String.trim(line))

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
end
```

Inside the file these are `read` and `Read`. A header can expose
`Read(..)` and `Write(..)`. With `import File`, a caller writes `File.read`
for the operation and `File.Read` for its group. An [import](language.md#imports)
can list either or both. The declaration specifies the answer; it is not a
`foreign fun` or a grant of access.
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
- With neither a return annotation nor a `uses` on the function, infer its
  requirements from the definition. A parameter annotation or a `fits`
  bound alone doesn't close the enclosing function. A `?` promises a
  `Bool`, not purity.
- `uses` gives an **upper bound**, even without a return type. A pure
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

A [handler](language.md#handlers) interprets operations in one expression.
A reusable handler is an ordinary function. Here the clock has a single
operation:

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
and reads must then say so. Group boundaries are a library decision. There
is no operation for deleting a file.

### State without a reference

A [state binding](language.md#handler-state) lets the answers share one
value.

```midnite
fun count_writes(run) =
  handle run() with count = 0
  | File.write(path, contents) ->
      Pair(File.write(path, ~contents), count + 1)
  end
```

Think of a fold over the operations. Work out the initializer once, outside
the new handler, before running the target. `count` names the current state
in the branches only. Each branch returns `Pair(answer, next_state)`.
The operation's caller gets only `answer`. The whole expression gives
`Pair(result_of_run, final_state)`. The initial and subsequent states have
one type. Without a state binding there are no extra pairs.

This counts attempted writes, including ones the outer handler denies. It
forwards the write, so it still needs `File.Write`. A handler that
records proposed edits and does not forward them removes that requirement.
A handler for both groups can make a change visible to the next read:

```midnite
fun with_files(initial, run) =
  handle run() with files = initial
  | File.list(dir) -> Pair(Memory.list(files, ~directory = dir), files)
  | File.read(path) -> Pair(Memory.read(files, ~path), files)
  | File.write(path, contents) ->
      Pair(Ok(Unit), Memory.put(files, ~path, ~contents))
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

Every top-level initializer, including `main`, must be pure. This is checked
today. A function requiring an effect can be stored there, but cannot be
invoked there unless its requirements are handled. Importing a module still
computes its values, including its `main`; it does not launch an application.

[`Cli.program`](library/Cli.md) stores an action. The action's type is
an ordinary type argument, so `Cli.Program<() uses Console.Write -> Cli.Exit>`
keeps the [greeting's](../test/cli.t/command/Greeting.nite) write requirement
until invocation. `Cli.run` calls the action
with the caller's handlers and returns its `Cli.Exit` as a value. This
lets a [test](../test/cli.t/command/Verify.nite) supply a handler for a
[program](../test/cli.t/command/Check.nite) the host cannot run on its own.

Here is the [read-only command](../test/cli.t/index/Check.nite) for the
[indexer](../test/cli.t/index/Indexer.nite):

```midnite
import Cli
import File
import Task
import Indexer as Index

fun start() uses File.Read, Task.Concurrent : Cli.Exit =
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
  for `Bool`, `Int`, `Option` or `Result`. `Cli.Success` is silent with
  status 0. `Cli.Failure(message)` writes one message to stderr with a
  newline and gives status 1. An interrupt gives status 130.
- The host is the outermost provider. Check that the action's remaining
  groups are supported **before starting**. That is different from a
  supported write returning `Err(File.Denied(path))`. A type promising to
  use only `File.Write` is not permission to write every path. The host's
  policy and any sandbox are separate from effect inference.

### File permissions

`File.Read` groups listing a directory with reading a file. `File.Write`
lets a program create or replace the contents of a file. Neither grants
access to a path. `midnite run` accepts `--allow-read=PATH` and
`--allow-write=PATH` independently, each repeatable and each empty by
default. A program that checks an index needs to read both the sources and
the old index. Updating it needs a separate write grant for the index,
not for the sources. From the root of this repository:

```sh
midnite run test/cli.t/index/Check.nite \
  --allow-read=stdlib --allow-read=docs/library/index.md
midnite run test/cli.t/index/Update.nite \
  --allow-read=stdlib --allow-read=docs/library/index.md \
  --allow-write=docs/library/index.md
```

The [update](../test/cli.t/index/Update.nite) has no `uses` annotation.
The compiler infers `File.Read, File.Write, Task.Concurrent`. When the
index is current, the command succeeds even without the last grant: it
never attempts a write. When it is stale, the same command without that grant reports
`Cannot write docs/library/index.md: permission denied.` The check cannot
write, even with that grant: its action promises `uses File.Read, Task.Concurrent`.

The [host](../lib/host/files.ml) holds each granted directory open. A
file grant holds the parent and a single name. The file need not exist yet:
a permitted read can report `Missing` and a permitted write can create it.
This must not become a directory grant if a directory of that name later
appears. Match whole components before doing any lookup for a request.
A path outside the grants gives `Denied` whether it exists or not.

The [runner](../lib/backend/runtime.ml) sends the operation and its arguments
on a private connection to the [command](../bin/file_host.ml). Only the
command needs the [directory operations](../lib/host/file_stubs.c) that let
it look up one name at a time without following symbolic links. Neither the
granted directories nor their names go into the generated program. With no
grants for the groups the action needs, there is no connection: the runner
can answer `Denied` itself.

This policy is for the operations of a managed program. It is not an OS
sandbox for untrusted code. It does not restrict how the compiler reads
sources, where Node.js loads a module, or what the user connects to the
standard streams. A grant trusts the mounted filesystem and its contents.

## Structured concurrency

[The language reference](language.md#structured-concurrency) gives the
rules and [Task](library/Task.md) the signatures. Three things are separate:

1. **Suspension.** A job can wait for an answer without holding up other
   jobs. The function and its caller keep their ordinary types. In particular
   `File.read` still needs just `File.Read`. A handler might have the answer
   already. `List.map` still makes its calls one at a time.
2. **Concurrency.** A call of `Task.both`, `Task.map`, `Task.race` or
   `Task.timeout` owns all the jobs it starts. The caller waits for the
   whole group, including cleanup. There is no detached work or handle to
   a pending answer.
3. **Parallel execution.** The language does not require more than one
   processor. A backend can overlap I/O without running user code in parallel.

### What a job needs

```midnite
import Task

fun later(x, y) = fn () -> Task.both(x, y)
fun split(x, y) = Pair(Task.both(x, y), x)
```

The inferred contracts are:

```midnite
fun later(x : () uses e -> a, y : () uses e -> b) : () uses Task.Concurrent, e -> Pair<a, b>
fun split(x : () uses e -> a, y : () uses h -> b) uses Task.Concurrent, e, h : Pair<Pair<a, b>, () uses e -> a>
```

`later` starts nothing. Its result needs a scheduler and the union of
both callbacks' requirements. `split` needs the same now but passes on
`x` separately. It must not charge a later caller of `x` for running `y`.
No change to [inference](#invocation-inference) or `fits` is needed.

`Task.Wait` is an ordinary group with one operation, `sleep`. A timeout
is a race against that operation, not a private clock read. In contrast,
`Task.Concurrent` names a service supplied by the runtime. It has no
operation whose answer a handler could replace. `Task.simulate` supplies
both services with a fresh scheduler and virtual time. Its callback's
allowance is **closed**: external I/O cannot compete with a simulated timer.

### Stopping a group

A group admits jobs, closes admission, then waits for the last job to
finish. For a traversal, keep a slot until the callback and its cleanup
are done. For a race, keep the first answer and close admission before
asking any remaining jobs to stop. A runtime failure closes all enclosing
groups before waiting for cleanup. Report it after joining, including any
other failures during cleanup. `Err` and `None` need no special cases.

Cancellation belongs to a job, not to the handlers answering its calls.
It reaches descendants, including a job waiting inside a different race.
An enclosing cancellation cannot turn into an ordinary timeout of that
inner race. Remove a pending wait if possible. Otherwise keep its owner
until the operation acknowledges completion. Run nested cleanups inside
out, protected from the enclosing cancellation. A race inside cleanup can
still stop one of its own jobs.

`Task.ensure` protects the call it encloses. It cannot close a gap between
acquiring a resource and registering cleanup in a subsequent call. The
host owns each resource from the outset. For example, a file descriptor
never travels back in an answer that might be lost to cancellation. Even
if the caller stops, the host finishes with the descriptor before replying.

### Host waits

The console has independent input and output queues. Keep the partial
line and any read-ahead at the root. Even a complete line offered to a
ready job remains there until that job takes its turn. A cancelled waiter
can therefore leave a split UTF-8 character for the next reader. Once a
write starts, drain it, including partial writes, before offering the next
line to the output stream.

The [file connection](../bin/file_host.ml) uses request IDs. The runner
admits up to four requests at a time, independently of `Task.map`'s
limit. A small pool can serve reads and listings out of order. A write
waits for earlier reads and runs before later ones. Abandoning a queued
request sends nothing. An admitted one keeps its ID until the terminal
reply. The command joins the workers before releasing its pinned grants.

An interrupt asks the [launcher](../lib/backend/codegen.ml) to cancel
the root. Keep the host alive: a cleanup may itself use a file grant.
The next interrupt can force termination, for instance if a loop never
yields or a started write cannot finish.

## Invocation inference

Keep [Midnite's ordinary inference](language.md#type-inference). Borrow the
separation of invocation effects from results from Koka, and use directional
constraints from work on subeffects. The compiler uses this rank-1 model
for calls, function values and handlers. The graph argument
below is not a soundness or principal-typing proof for the language.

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
- For a handler covering groups `M`, with target requirements `T` and
  branch requirements `Bᵢ`, the immediate requirement is
  `(T ∖ M) ∪ B₁ ∪ … ∪ Bₙ`. Give the target a fresh invocation in the same
  scope, not a generalization boundary. Stop `M` only on its way out to the
  enclosing invocation. Check the answers in that enclosing invocation.
  Never subtract `M` from a returned function's type. A state initializer
  contributes its own requirements `I` unmasked too.
- The initializer and every next state flow into one common type, as do
  the elements of a list. Bind the current state at that type in every
  answer and return it as the second part of the result. For instance, in
  `handle now() with f = x | now() -> Pair(f(), y) end`, both `x` and `y`
  contribute to what `f()` needs. Neither has to allow what the other needs.
  An answer that stores `fn () -> f() + roll()` instead gives a cycle in
  the flow of requirements, not a recursive value.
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
that problem. The checker allows `uses e, h` where the two contribute to
an answer. It rejects a callback allowance where such a choice would have
to be made, whether that allowance was written or inferred. In a local
`fun send(step) = k(step)`, if `k` accepts `uses e, h` from the enclosing
signature, both sets are fixed for `send`. Check each argument against
that combined allowance in the enclosing scope. Otherwise writing the
inferred type of `k` could make `send` fail to check.

The right side of `fits` takes at most one variable. At a use,
`e fits (Time)` gives `Max(e, {Time})`, `e fits (Time, h)` gives
`Edge(e, {Time}, h)`, and `e fits (h)` gives `Edge(e, ∅, h)`.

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

[`Requirements.project`](../lib/semantics/requirements.mli) implements this
part. It need not find paths between every pair of internal variables. It
follows each required group forward, once per invocation reached. A
conflict identifies both the source of a requirement and the promise that
rules it out. It searches for paths for as yet unknown groups only from
the variables being kept. The [tests](../test/test_requirements.ml) compare
projected bounds with trying every assignment to a hidden variable, including
a group that appears nowhere in the conditions.

For a fixed ordinary type shape, this suggests an interface and a test
oracle. Start positive, flip at function arguments, preserve at results
and covariant data, check invariant positions both ways. At negative arrow
occurrences the client supplies requirements `Xᵢ` with caps `Uᵢ`; at positive
ones it supplies allowances `Yⱼ`. With mandatory labels `Bⱼ` and masks
`Mᵢⱼ`, the test for independent inputs is:

```text
Xᵢ ⊆ Uᵢ                                       for every capped input i
Bⱼ ∪ ⋃ᵢ (Xᵢ ∖ Mᵢⱼ) ⊆ Yⱼ                     for every output j, reachable i only
```

An invariant occurrence is **both** an input and an output: a caller fixes
one set there, and the two directions must agree. So an edge to an
invariant argument can require one input to fit another, as in
[`preview`](#writing-the-contract). Keep occurrences distinct.
To compare contracts with the same ordinary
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

A declared `e` means **for every choice of `e` that meets the written
bounds**. It is not a hole to fill with a convenient group. Close only
those bounds as assumptions. In particular, a restriction that the body
would like to impose cannot help prove the promise it is being checked
against.

- Choosing all the parameters empty is always legal. Every required
  concrete group must fit even then.
- For a requirement `e` reaching a promise, add the groups stopped on the
  way to the allowance. [`Requirements.uncovered`](../lib/semantics/requirements.mli)
  asks whether `e` can include a group outside it. Start with the cap on
  `e`, if any. For each variable in the allowance that `e` reaches under
  the assumptions, keep only groups stopped on every path to it. Remove
  the concrete groups in the allowance. Anything left gives a counterexample;
  if nothing limited the candidates to a finite set, a fresh group does.
  This also checks a promise such as `uses e, h` without choosing between
  the two.
- At a use of the function, give each parameter a fresh variable, shared
  by its occurrences, its bounds and its contributions to inferred arrows.
  The same call can now use the **least** sufficient choice. A complete
  signature is available this way even at a recursive call.

Send restrictions on captured rows back to the enclosing scope, even for
an unused helper. A flow from a capture to a local parameter must fit even
when the local choice is empty. In the other direction a capture must cover
every choice. For `h fits (Time, e)` with `e` from the enclosing function,
that is `Time, e`, apart from any groups stopped on the way. When several
bounds do not give a single such maximum in terms of an enclosing variable,
require a uniform finite allowance. Without one, reject the dependency:
the same captured value cannot acquire a different type at every call.

### What is shared

These two cases differ:

```midnite
fun stage(flag, x, y) =
  let chosen = if flag then x else y in
  Pair(x(), fn () -> chosen())

fun keep(flag, x, y) = Pair(if flag then x else y, x)
```

In `stage`, `Types.unify` has already made `x` and `y` the same ordinary
type at the `if`, before either is known to be a function. Putting one
invocation variable on that shared type would make `x()` need everything
`y` needs. Only the returned function can call `y`. Moving `x()` before
the `if` does not change the signature. [`Effects.fits`](../lib/semantics/effects.mli)
keeps the direction from each branch into `chosen` until the declaration
has settled the ordinary types, field reads included. `Types.expose` gives
each occurrence its own arrows as the ordinary shape becomes known. The
signature of `stage` says `uses e` now and `uses e, h` on the answer:

```midnite
fun stage(flag : Bool, x : () uses e -> a, y : () uses h -> a) uses e : Pair<a, () uses e, h -> a>
```

A local function needs two different end points:

```midnite
fun outer(f) =
  let
    fun get() = f
    fun use() = get()()
  in
  use()
```

At the end of `get` nothing says `f` is a function. Only `use` says so.
Generalize the ordinary type of `get` where it is defined, but wait for
all the ordinary types and field reads of `outer` before projecting the
requirements of either helper. Project `get` once, then give each use its
own arrows with the ordinary variables already chosen for that use. The
arrow of `f` itself stays shared. So `outer(now)` needs `Time`. A field
read that has to wait still belongs to the helper that read it: two calls
of that helper can pass records with different callbacks.

In `keep`, the type is still unknown at generalization. Ordinary sharing
gives `(Bool, a, a) -> Pair<a, a>`. With a pure `x` and clock-reading `y`
this can unnecessarily assign a clock to the second component. A trial
kept directed paths even between abstract types until their shapes became
known. It preserved the purity of `x`, but needed richer signatures for
two private library helpers. Keep ordinary sharing here, without introducing
general subtyping.

**An open callback allowance makes a top-level value ambiguous.** For example:

```midnite
fun invoke(step) = step(1) + 1
go = invoke
main = go(fn (n) -> n)
```

The ordinary types are all `Int`s and functions of them. But `invoke` is
generic in what `step` needs, and `go` cannot be. Giving `go` the pure
instance would silently restrict its callback. Reject `go`, as for
`keep = identity`, even though this program used to compile. Write
`go : ((Int) -> Int) -> Int = invoke` or `fun go(step) = invoke(step)`.
A later call never settles the type of `go`.

### Across modules

A group has the same naming rule as a type. The interface uses `File.Read`,
even if this file knows it as `Read` or `F.Read`. The importing file uses
its own spelling. Translate the whole contract, including the groups that
limit a callback or stop on the way to one result but not another. Otherwise
an unrelated group of the same name could satisfy a promise. These are
also the places to check for private groups before exposing a name.

Once the maxima have been computed, keep only groups a source can need in
its masks: if `x ⊆ U`, then `x ∖ M = x ∖ (M ∩ U)`. For example, a pure
callback cannot need a private clock, even if one helper allows it. If only
the printer dropped the clock, a function could fail the visibility check
yet pass with its printed signature copied onto it.

[Exposing the operations together](language.md#what-a-module-exposes)
lets a handler name every operation it must answer.

### Writing the contract

**A callback can have a limit, or pass on different groups at different
calls.** These cases already arise without a handler:

```midnite
effect Time = fun now() : Int end
fun accept(step : () uses Time -> Int) : Unit = Unit
fun cap(step) = let Unit = accept(step) in step()

fun ignore(step : () uses Time, e -> Int) uses e : Int = 0
fun split(step) = Pair(ignore(step), step)
```

`cap` takes a callback that needs at most `Time`, and needs only what that
callback actually needs. Writing `uses Time` on both arrows loses that:
`cap(fn () -> 0)` would need a clock. A value `stored = cap` is ambiguous
even with a finite cap, since varying the callback changes the invocation.

| `step` needs | `split` needs now | Returned function needs |
|---|---|---|
| nothing | nothing | nothing |
| clock | nothing | clock |
| dice | dice | dice |
| clock and dice | dice | clock and dice |

One shared `e` everywhere asks for the clock too early. Giving both the
input and returned callback `Time, e` adds a clock even to a returned pure
function. The signature needs to say what must fit the allowance of the
first call without changing the requirements of the returned function.

**One callback can have to fit another allowance.** This case needs no
operation declaration at all:

```midnite
type Adapter<a> = Adapter(wrap : (a) -> a)
fun preview(adapter, job) = Pair(job(), adapter.wrap(job))
```

An `Adapter<() uses Time -> Int>` takes a job allowed to read the clock and
returns one with that same allowance. Give `preview` a pure job. The call is
pure but the wrapped job may need `Time`. A job that needs `Dice` does not
fit. A shared variable would charge for `Time` now, and two independent
variables miss the check at `wrap(job)`. The type argument of `Adapter`
counts in **both** directions, even for printing.

One rule covers all three cases. Here are the inferred signatures, with
`preview`'s `e` and `h` named `allowed` and `needs`:

```midnite
fun cap(step : () uses e -> Int) uses e : Int
  where e fits (Time)

fun split(step : () uses e -> Int) uses rest : Pair<Int, () uses e -> Int>
  where e fits (Time, rest)

fun preview(adapter : Adapter<() uses allowed -> a>, job : () uses needs -> a)
  uses needs : Pair<a, () uses allowed -> a>
  where needs fits (allowed)
```

Everything on the left has to fit what the parentheses allow: any number
of groups and at most one variable. In `split`, whatever `Time` does not
cover has to fit `rest`. A caller can choose the least such `rest`; the
definition has to work for **every** legal choice.

[`Effect_signature.describe`](../lib/semantics/effect_signature.mli)
writes the projected contract. A required set `A` at an input goes in its
allowance alongside a variable `e`. A finite cap on `e` gives a bound. On
a path from `A, e` to `B, h` that stops `M`, `A` has already been propagated;
what remains is `e fits (M, B, h)`. This works in both directions, even
on a cycle. At a result, combine mandatory groups and direct contributions.
For contributions that still have groups covered, introduce one `rest` for
that combination and a bound per contributor. Two callbacks can differ:
`where e fits (Time, rest), h fits (Log, rest)`.

Keep the ordinary cases short. Independent callbacks with identical
contributions can share a variable. A group stopped everywhere it could
matter can be offered directly at an ordinary input, as in `fixed`.
Leave out bounds implied by others and contributions already covered.
The checker uses the projection itself, never the display of a signature,
to instantiate a function or specialize a value.

**What has not been proved?** The graph argument assumes the constraints
are correct. A language proof still needs the typing and evaluation rules,
substitution, generalization, typed handler stacks and correspondence to a
runtime. Operations have fixed signatures, including arguments and results
containing functions. Generic operations would require checking an answer
for every instantiation.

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
3. **Invocation requirements (built).** No host I/O.
   - **Projection (built, internal).** Check a fixed set of conditions and
     keep the relationships among the invocations that a caller can see.
   - **Ordinary inference (built).** A call and a pipe meet in `infer_call`.
     Each `fun` and `fn` body has its own requirements. The right sides of
     `=` and `<-` on local values count in the enclosing invocation. A `?`
     can complete the ordinary type for recursive calls without promising
     purity.
   - **Local groups and contracts (built).** Operation signatures, `uses`,
     pure initialization and diagnostics. See the
     [CLI example](../test/cli.t/library/requirements.nite).
   - **Modules (built).** Expose groups with all their operations, import
     names selectively, and preserve group identity through aliases and
     intermediate files.
   - **Notation (built).** `where e fits (…)` for limits on a callback
     and relationships between allowances. Check the [printed contracts](#writing-the-contract)
     against the original bodies and their callers.
   - **Library (built).** The callback contracts in `List`, `Option` and
     `Result` pass on what the callback needs. The bodies did not change.
4. **Handlers (built).** Fully handled programs need no external permissions.
   - **[Evaluation order](language.md#evaluation-order) (built).** The
     [CLI tests](../test/cli.t/evaluation.nite) trace calls, including a
     pipeline whose functions are themselves the results of calls.
   - **[Calling convention](#calling-convention) (built).** Pass handlers
     at each invocation, including calls through the standard library.
   - **[Stateless handlers](language.md#handlers) (built).** Check coverage,
     answers and requirements. Run fully handled programs, including explicit
     forwarding, nesting and escaping functions.
   - **[State](language.md#handler-state) (built).** Share state across
     groups of one handler, keep nested states separate, and let functions
     in answers and state escape with snapshots.
5. **Real applications (built).**
   - **[Managed entry](language.md#command-line-programs) (built).** `Cli`,
     actions, exits and launch by checked type. Only `midnite run` checks
     that the host can supply the action's groups.
   - **[Console output](language.md#the-console) (built).** A host handler
     for `Console.Write`. The greeting runs unchanged under the host or a
     Midnite handler.
   - **Console input (built).** A separate `Console.Read` group. The
     [interactive greeting](../test/cli.t/command/Ask.nite) needs both
     groups. Its [transcript](../test/cli.t/command/transcript.nite) needs
     neither.
   - **[Files and permissions](#file-permissions) (built).** The host answers
     `File.Read` and `File.Write` under separate grants, both empty by default.
   - **Index generator (built).** Run the same code under in-memory handlers
     and against the filesystem without a translator.
6. **[Structured concurrency](#structured-concurrency) (built).**
   - Ordinary calls can suspend. The managed runner and `Task.simulate`
     drive the same scheduler with different clocks.
   - Owned jobs inherit the handlers of the call. Stateful answers take
     turns. A race cancels and joins losers, including their cleanup.
   - The console and file host support overlapping waits. The indexer
     reads concurrently but reports the first error in file name order.
7. **[First-class testing](language.md#tests-and-examples) (built).**
   - A named test can call `Cli.run(main)` in the command's own file.
     It must handle all the requirements of the call, just like any other
     pure expression. The test runner supplies no host or clock.
   - [Test imports](language.md#test-imports) let a test use shared handlers
     without making them dependencies of the command. Use `Task.simulate`
     explicitly for concurrency and virtual time.

### Calling convention

A function captures its data when it is made. Its caller supplies the
handlers when it is called, in one hidden argument. The same convention
works for a pure function, an operation passed as a value and a function
like `List.map` that must pass the context on to its callback. There is
no process-wide handler stack.

In [JavaScript](language.md#javascript-output) the argument comes last.
Omit it at a known pure call, and omit the parameter where the function
never reads it. A loop keeps it from one turn to the next. A module that
declares no effects still forwards the argument at a call that can need it,
even if none of today's callers supplies an operation.

An operation searches linked frames for its group by the group's full
name, not its spelling in the caller. Its place in the group selects the
branch. The first frame that answers runs the branch with **that frame's
parent**, not with the caller's context. This skips the whole answering
handler and any handlers installed inside it. A `handle` expression adds a
frame for its target, not for its answers. It cannot turn a recursive call
in the target into a jump that would discard the new frame.

A stateful frame's answers share one local variable and one queue for
all its groups. Only at the front of that queue does an answer bind the
current value to a fresh constant. It evaluates the pair, replaces the
shared value with the second part and returns the first. A closure can
capture that constant, never the variable. Hold the turn over a wait,
and release it on completion or unwinding. No caller or operation needs
to know which handlers have state or what the type of that state is.

A call can return an immediate answer or a private request to wait. The
[JavaScript backend](../lib/backend/codegen.ml) saves the place of a call
that might wait in a generator, including any arguments already evaluated.
A tail call can return the request directly. The [runtime](../lib/backend/runtime.ml)
drives straight through immediate answers; a JavaScript `yield` here
does not imply a `Task.yield()`. For a wait the unfinished callers attach
themselves to the request, innermost first. The scheduler resumes them
iteratively, with the answer or with an unwind. No user value contains a
promise, and a synchronous JavaScript caller still gets an immediate result
for an immediate computation. Only the host runner awaits the event loop.
A native backend could keep the same semantics with explicit continuation
frames or one-shot stacks.

A reference translation passed dictionaries and state `w` and returned
`Pair<answer, w>`. Adding a handler changed the hidden type to
`Pair<local, w>`. A monomorphic function value called at two different
depths then failed to type check: the first use fixed the type. Keep the
shape of the context out of Midnite types instead. The frame layout and
lookup are backend choices. A native backend can pass the context in a
register, specialize a known call or omit an unused argument without
changing which handler answers an operation.

## Regression cases and evidence

### Testing an action

The [update command](../test/cli.t/index/Update.nite) imports `Task` and
[the in-memory filesystem](../test/cli.t/index/Memory.nite) as `M` only
for its tests. Run `midnite test test/cli.t/index/Update.nite` to exercise
its real `main` without file permissions:

```midnite
test "a denied write is attempted once and explained" =
  let
    fun launch() = Cli.run(main)
    fun counted() = M.count_writes(launch)
    fun denied() = M.deny_writes(counted)
  in
  Task.simulate(fn () -> M.with_sources([], denied)) ==
    Pair(Cli.Failure("Cannot write docs/library/index.md: permission denied."), 1)
```

The counter forwards the write to the handler that denies it. The test
checks both the exit and the attempt. The file handlers go **inside**
`Task.simulate`: its callback can need only `Task.Concurrent` and `Task.Wait`.
The [interactive greeting](../test/cli.t/command/Ask.nite) needs no scheduler;
it checks that a failed prompt prevents even an attempt to read.

Take care when tracing concurrent operations. A stateful answer that
records a read and forwards it keeps its turn while the read waits. Two
overlapping reads of four and three milliseconds would meet a five-millisecond
deadline. Through that handler they can take seven. To observe requests
without serializing the reads, forward from a stateless answer and record
the request in a separate stateful operation that returns immediately.
A request is not evidence of completion. To observe cleanup even on
cancellation, record it in `Task.ensure`.

One simulation checks one deterministic schedule. It cannot establish
that every schedule works, and a virtual timeout cannot stop a job that
never yields. Keep host tests for real permissions, streams, interrupts
and process exit status.

### Compiler and host tests

The [CLI tests](../test/cli.t/run.t) run the greeting once on its own,
[capture](../test/cli.t/command/capture.nite) the line, and
[forward](../test/cli.t/command/forward.nite) it through `List.map`.
With standard output open only for reading the program gets
`Err(Console.OutputClosed)` and chooses its exit. With an unsupported
[group of the same name](../test/cli.t/command/unsupported.nite) it never
starts, not even for a supported write that would come first. A pipe
carries a line of 400,002 bytes, including its final newline. An interactive
prompt is answered without closing the input. The [line reader](../test/cli.t/command/lines.nite)
checks blank lines, invalid UTF-8 followed by good input, a line longer than
the buffer and a final line without a newline.

The tests also compare
[twelve traces](../test/cli.t/evaluation.nite) from a recording callback
to those from a stateful handler, both with an immediate answer and
with a suspension at every call. They include
computed callees, pipelines, short-circuiting searches, callbacks in
`List`, `Option` and `Result`, failed bindings and a tail call.
The tests also supply handlers from JavaScript to [compiled Midnite
functions](../test/cli.t/invocation/main.nite), including a returned
function called under two clocks and a loop of 100,000 calls. They also
compare the output for a higher-order module built on its own and with
a caller that passes operations. [Midnite handlers](../test/cli.t/invocation/handled.nite)
exercise the same convention, including a callback that captures one
reading under an inner clock and takes another in an outer answer. The
[state tests](../test/cli.t/invocation/state.nite) check initialization,
forwarding, failure without rollback, escaping snapshots and 100,000
updates from a loop in another module.

The [state](../test/cli.t/tasks/state.nite) and [lifetime](../test/cli.t/tasks/lifetime.nite)
tests use virtual time to interrupt active and queued answers, stop a
traversal, distinguish slot refill from batches and check nested cleanup.
A [two-worker service model](../test/cli.t/tasks/service.nite) answers
two requests while a third is waiting and closes it on shutdown. It
models clients with delays, not real network connections.
[A long run](../test/cli.t/tasks/long.nite) suspends on each of 100,000
turns. [Host tests](../test/cli.t/tasks/io.mjs) keep a pipe open during a
timeout and interrupt a program whose cleanup needs the file host.

The [file tests](../test/test_files.ml) check grants for a tree and a single
file, parent traversal, links, special files, replacing a directory after a
grant and reusing descriptor numbers after a run. The CLI tests
[copy a file](../test/cli.t/files/Copy.nite) under all four combinations of
permissions, then [use both file and both console groups](../test/cli.t/files/access.nite)
in one action. A [read-only caller](../test/cli.t/files/preview.nite) imports
the writable command and supplies its own answer for the write.

The [indexer](../test/cli.t/index/Indexer.nite) uses the standard
[`File`](library/File.md). Its [handlers](../test/cli.t/index/Memory.nite) keep
the files in memory. Starting with no index,
[two updates](../test/cli.t/index/Example.nite) give `Ok(Updated)` and
`Ok(Unchanged)` and count one write. The same
program checks a stale index, a watcher called under the original, draft
and restored contents, and a single staged write first denied and then
accepted. Two malformed sources take four and three simulated milliseconds
to read. With a five millisecond timeout the update still reports the
first by name, not the first to answer, and writes nothing.

Making the plan needs `File.Read` and `Task.Concurrent`; calling the
function in the plan needs `File.Write`. A denied read of the old index
stops the plan, whereas a missing index gives a plan to write it.

The [CLI tests](../test/cli.t/run.t) run both commands on a copy of the
real library sources. They compare the entire Markdown index to the one
from `midnite docs --library` and the [checked-in page](library/index.md).
They also check the two permission failures separately, an update with no
change and no write grant, and a malformed source leaving a stale page
untouched even with write permission.

In a separate check, four nested handlers each selected any nonempty
subset of three groups, with or without state. Initializers called an
operation, and answers delegated to both their own group and a different
one. In all 14⁴ = 38,416 configurations, the six answers and the final
states of the compiled program agreed with a model that composed three
functions at each level instead of searching a stack.

The [type checker tests](../test/test_type_checker.ml)
compare 320 immediate and latent requirement profiles: five functions from
another module on every ordered pair of subsets of three client groups.
They also check the nine default modules a second time with the signatures
of all 53 non-foreign functions erased. The inferred types and constraints
agree, including the 15 higher-order functions, private helpers included.
The [solver tests](../test/test_requirements.ml) compare 32,768 assignments
of visible sets across 2,048 graphs against an independent search.

The tests also copy the `docs` entries back onto 29 function bodies,
including handlers, checking that `check` gives the same signatures. For
both the original and the annotated module they check 739 client calls for
the exact requirements now and later, plus calls that must fail. These
include two different masks on the same call, a bounded callback, a local
helper using an enclosing allowance, state that can itself be a function,
`Adapter` and an invariant return type. Names chosen for the signature
must not capture a type or effect variable of a local helper, or change
which `a` a local annotation means in mutually recursive functions.

Separately, the solver tests try every assignment for 256 sets of written
assumptions and 16 promises. For the signature
printer they generate 4,096 graphs, skip inconsistent ones, and compare the
clients of the original conditions and the printed bounds for each choice
of which inputs are invariant, one group at a time.

A separate notation experiment used two named groups and one fresh client
group. It compared [`fits` bounds](#writing-the-contract) to finite
caps plus an exclusion per contributor. For one or two independent
callbacks and two outputs (now and later), each input was open or capped
at a subset of the named groups. Each path was absent or excluded a subset,
and each output also needed a fixed subset. Removing differences hidden by
a cap or a mandatory group left 9,170 distinct cases. Both forms
agreed with the direct conditions for all calls and admitted only valid
choices for checking the body. This was a model, not a parser test. In
`preview` the two inputs are **not** independent: even for one fresh group,
none of the ways to share the variables and combine them at the outputs
expressed the contract without a bound between variables. The tests for
`Adapter` exercise the inferred contract across files.

The evidence below came from separate experiments, not a single compiler.
The execution probes translated limited source forms to pure Midnite or
used handwritten JavaScript. The independent inference checker did not
execute programs.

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
- **Entry.** Import a writable program from a read-only one. Loading both
  must perform zero operations. Launch just the selected one. Test an
  unsupported group separately from a denied path. Check child-process
  status and both output streams, including ordinary `main` values.
- **Independent checks.** For every ordered pair of subsets of three
  groups, one new to the client, compare the inferred requirements of the
  combinators and handlers with explicit sets. The probe matched 1,064
  signatures per configuration across two library variants and two sharing
  modes. It rejected 60 negative examples. Brute-force Boolean models of
  7,096 small graphs agreed on 604,827 projected assignments, 129,072
  boundary checks and 80,768 universal checks. These are small model checks,
  not counts of programs or a proof about the whole compiler.

## Reading

- [Structured Asynchrony with Algebraic Effects](https://www.microsoft.com/en-us/research/wp-content/uploads/2017/05/asynceffects-msr-tr-2017-21.pdf),
  [Trio nurseries, cancellation and cleanup](https://trio.readthedocs.io/en/stable/reference-core.html),
  [Swift structured concurrency](https://github.com/swiftlang/swift-evolution/blob/main/proposals/0304-structured-concurrency.md)
  and [Eio fibers and switches](https://github.com/ocaml-multicore/eio).
- [Asynchronous timeouts and resources in Kotlin](https://kotlinlang.org/docs/cancellation-and-timeouts.html#asynchronous-timeout-and-resources),
  [virtual time in Go tests](https://go.dev/blog/testing-time) and
  [Node.js file I/O](https://nodejs.org/api/fs.html).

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
