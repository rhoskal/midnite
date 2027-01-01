# Midnite design notes

The [language reference](language.md) describes what a program can do.
These notes are for revisiting a choice: what else we tried or considered,
and where the alternatives start to differ.

## Inference at the definition

**Why reject `keep = identity`?** Letting the first call choose a type
makes the meaning of a definition depend on distant code and on checking
order. Generalising values as well as functions would be sound in a pure
language. But then `keep = compose(identity, identity)` is a second way to
define a generic function, and a native backend must either box a generic
value or compute it again for each type. The cost of giving a value one
type shows up even in `empty = []`.

**Why not infer a missing constraint on a written type variable?** A reader
of `fun same?(x : a, y : a) : Bool` would need the body to know whether it
works on functions. A written variable is a promise. Conversely, copying
an inferred signature onto a definition ought to preserve *which calls are
valid*, not just make the definition pass. [Effect bounds](effects.md)
are the hardest case so far.

**Why care about an unresolved comparison that JavaScript can perform?**
At `same?(None, None)` a native caller has no element comparison to pass.
Generating one copy per concrete type isn't enough either. With a complete
signature, a function can call itself at a new type on every turn:

```midnite
fun deep_same?(x : a, y : a, n : Int) : Bool where a : Eq =
  if n == 0 then
    x == y
  else
    deep_same?([x], [y], n - 1)
```

Starting with `Int` gives `List<Int>`, then `List<List<Int>>` and so on.
No finite set of specialisations covers arbitrary `n`. Passing an element
comparison keeps that recursion possible without inspecting unknown values.

**Why share arithmetic without making it generic?** `price * 3` works
whether `price` is an `Int`, a `Dec` or a `Float`. That needn't turn
`fun double(x) = x + x` into three different calculations chosen by its
callers. With no other information it takes `Int`s, as does
`fun before?(x, y) = -x < -y`. An annotation can choose otherwise. Only
`/` rules out `Int` among the shared operators: `7 / 2` defaults to `Dec`,
and `7 div 2` explicitly asks for integer division.

**Where does context end?** In `fun next(x) : Dec = let n = x + 1 in n`,
the type of `n` is also the type of the enclosing parameter. Settling it
at the `let` would reject the function. But `amount = 2 ^ 53 + 1` needs
nothing from outside. If a later `Float.to_string(amount)` could choose
its arithmetic, adding a debug branch that never runs could change
`amount > 2 ^ 53` from `True` to `False`. Passing the sum through a
local value holding an identity function doesn't change that boundary.
The value's type may still be unknown, but its definition is finished.

## Extending constraints

See [how much a comparison needs](constraints.md) for the inference rule,
its limits and the tests against independent models.

**What earns a language change?** An explicit key is often enough for a
sort. A report sorted by due date kept both invoices due on Tuesday. A map
keyed by that date lost one of them. A stored comparison function also
prevented structural equality on the collection. Passing a comparison to
each operation separately let lookup and insertion disagree. A single
order supplied by the type's module works with existing `Comparable`
functions and keeps functions out of the data. [Calendar dates](dates.md#equality-is-easier-than-ordering)
are a case where the representation is private but the order isn't.

**Why not make this an ordering feature?** The second test was going from
ordinary values to a small JSON data type. `List.map(items, encode)` needs
the element's encoder; encoding a list of lists needs the list encoder
again. Decoding can need the *result* type to choose the function. The
[declaration](language.md#declaring-a-constraint) gives each constraint one
pure function, independent of the operators. That lets the two directions
stand alone. It doesn't need general operator overloading, a registry of
values, inheritance or a syntax for groups of methods. It doesn't decide
how to parse JSON, or which representation a protocol should choose.
Different wire formats for the same type still call for explicit functions
or distinct wrappers.

**Why two list constraints?** Distances can have a total without having a
product that's a distance. A sequence of scale factors can have a natural
product. `List.Summable` and `List.Multiplicative` each ask for one operation
on a whole list, including the empty case. Neither grants arithmetic on the
elements or a licence to regroup a calculation. A different starting value
or a combination chosen at the call site belongs in `List.fold`.

**Why restrict who can implement one?** An unrelated import mustn't change
what an existing call means. Only the owners of the type and constraint
can give the pair an implementation. When they're different modules, at
most one can import the other. This rules out adding an implementation for
two independent libraries in a client; a wrapper is the price. Requiring
one implementation for the whole type, with prerequisites only on its
immediate arguments, makes selection unambiguous and decreasing in type
size. Nothing looks through an opaque constructor.

**Why pass functions?** Even JavaScript can't distinguish a `Char` from a
`Float` by its representation, or find the element type of `[]`. And a
recursive call can change the type it uses on each turn, as in `deep_same?`
above. Resolve at each use after inference. A first-class function closes
over the selected implementations, and a recursive call can pass different
ones. This also makes an implementation a dependency during initialisation:
a comparison can read a value the caller never names.

**Why not supply defaults for JavaScript callers?** The same two empty
[intervals](../test/equality.t/Interval.nite) compared equal in Midnite
and unequal through a JavaScript export that guessed field equality. Even
looking for a tag wouldn't identify the module or the order of the endpoints.
Keep constrained entries internal. A [wrapper](language.md#javascript-output)
that fixes the type lets Midnite choose the implementation as usual.

**Why does equality depend on the module header?** When clients can both
build and match every constructor, building with equal fields must give equal
values and taking equal values apart must give equal fields. Neither tells
us whether the private shape of a balanced tree matters. [An opaque type's
owner](language.md#giving-an-opaque-type-equality) can promise equality by
contents without freezing its storage, or offer no comparison at all. A
separate `same_contents?` alone wouldn't tell `List.contains?` how to compare
two trees.

**Why not require `Eq` on every parameter?** That would both reject some
[paths](../test/equality.t/Projection.nite) and fail to supply enough to
compare [intervals](../test/equality.t/Interval.nite). A written implementation
states its prerequisites even when it asks Midnite to compare the fields:
changing a private field mustn't silently demand more from clients. For
public constructors we infer the requirements of comparing the fields,
including through recursive uses. Neither rule depends on which constructors
today's callers happen to use.

**Why distinguish a tie from `==`?** Ordering a `Float` puts all `NaN`s
last, despite every relational test on a `NaN` being false. Testing
`key /= key` used to find those keys. It also identifies *every* reading
that contains a `NaN`, even readings from different sensors. Sorting and
collections share `Order.compare`; equality has its own implementation.
The compiler can check purity and types, not the order laws.

**Why return `Order` rather than `Bool`?** The first trial reused the
calendar modules' `before?` functions. To distinguish a tie from a later
value, `Order.compare` had to ask twice. That isn't just a constant factor:
a wrapper that delegates to `Order.compare` on its contents doubles the
work again. Comparing two equal chains that way took about eight times
as long for every three links added. Returning `Less`, `Equal` or `Greater`
directly lets each link ask once. The comparison in `Timestamp` can return
the order of the dates as it stands unless they tie.

## Calls and data

**Labels without labelled types.** Checking argument names at calls that
name the declaration keeps a function passed to `List.map` independent of
its parameter names. Optional arguments would break that arrangement:
`f` callable with one or two arguments either loses the default when passed
as a value or needs labels and optionality in its type. Changing the default
also changes calls that don't mention it.

**Why not name every argument?** `List.map(numbers, double)` already says
what to map and how. `~list` and `~f` would repeat that information, and
even `numbers |> List.map(~f = double)` would have to hide `~list`.
Instead, leave the subject positional. If there isn't one, don't invent
one to make a pipe possible. `List.range(~from = 1, ~through = 5)` starts
a pipeline.

It's the role, not the type or position, that makes a name useful.
`Task.race(left, right)` takes two competing jobs. `Task.ensure(job, ~cleanup)`
says which job must run even on cancellation. The distinction helps on
private helpers too: swapping the accumulated `~kept` and `~others` lists
in a partition would still type check.

**A pipe is a rewrite, not a second calling convention.** Trying `f(a)(x)`
when `f(x, a)` fails would make the meaning of `x |> f(a)` depend on types.
Evaluating `x` first would change `read() |> choose()()` when rewritten as
`choose()(read())`, even if the only observable difference is which arithmetic
error comes first. Keeping the pipe visible for diagnostics matters too:
`xs |> List.length(1)` has *one* argument between the parentheses, not two.

**Why nominal records?** Structural records would make `fun x_of(p) = p.x`
work for every record with an `x`. That needs a way to write an open record
type, tell a generic function where the field is, and hide representation.
Named constructor data uses the same abstraction boundary as other types.
The cost is an occasional annotation. Requiring unique field names instead
would force `id` and `name` into separate modules.

Settling a field at the dot would make `user.name <> describe(user)` fail
where `describe(user) <> user.name` succeeds. Considering the whole
declaration avoids that. Guessing a record from a *combination* of fields
would make an unrelated addition of a field affect that guess.

**Why `Unit = …` and not `_ = …`?** If `step()` changes from `Unit` to a
`Result`, the former stops compiling exactly where the error needs handling.
The latter silently loses it. `Ok(_) <- step()` can ignore the success
without losing the failure. A failed `<-` answers the innermost `let` so
that extracting that block into a helper doesn't change what gets skipped.

## Equality, numbers and text

**Sharing shouldn't be observable.** Function equality by identity would
expose whether `adder(3)` allocates a closure. Even for comparable data,
short-cutting equality on object identity makes `Box(nan) == Box(nan)` depend
on whether the boxes were built once or twice. Deriving an *order* from
constructor positions would make alphabetising a declaration change results.

**Why checked 64-bit integers?** A fixed width suits the native target
and keeps the same program meaningful on both backends. Code comes to rely
on wrapping or arbitrary precision once either is offered. Stopping on
overflow leaves both alternatives open for programs that succeed today.
Bit shifts serve a different purpose: moving a bit *into* the sign position
is useful, not overflow. Masking the count would make shifting by 64 silently
do nothing.

JavaScript `number` makes `2 ^ 53 + 1 == 2 ^ 53` true. Stopping there would
make `String.to_int` backend-dependent. Using `bigint` even for small values
avoids a choice of representation at every generic comparison and callback.
Truncation to 64 bits would silently introduce wrapping. The minimum integer
also needs special care in source: its positive magnitude doesn't fit, but
making `-` part of the token would change subtraction and power precedence.

**Why a fixed decimal point?** `0.1` and `0.2` should add up to `0.3`
without choosing a tolerance. Exact fractions would also do that, but
repeatedly applying an interest rate could make a single balance take ever
more space. With 18 places and 128 bits, every `Int` fits exactly. The cost
is a rounding rule even for ordinary arithmetic: `1.0 / 3 * 3` falls one
step short of one. Round each product and quotient once, nearest with ties
to even, before checking the range. Choosing when to round to cents still
belongs to the application.

**Why mark a binary approximation?** A `Float` is binary64 even on a
backend with wider registers. A literal without `f64` must keep the value
of its digits. Even a whole number can lose a unit: `9007199254740993`
would become `9007199254740992`. The next integer fits again, so a simple
magnitude limit would reject useful exact values too.

The same loss matters in a power, even with a positive base. For
`x = 1.0000000000000002f64`, `x ^ 3196577161300664269` is finite and the
next power is infinite. Both counts round to the same `Float`. So `^`
keeps the `Int` exponent [until the result is rounded](compiler.md#rounding-a-power).
`Float.power` takes a `Float` exponent when that's what the caller has.

**Why scalar values?** Code units expose the backend: JavaScript orders
`"\u{1F600}"` before `"\u{FF5E}"`, UTF-8 the other way round. Allowing half
a surrogate pair as a `Char` would let `List.to_string` build text with no
UTF-8 representation. Grapheme clusters and normalisation would instead put
a Unicode version into length and equality. Even JavaScript's `trim` takes
U+FEFF and leaves U+0085, the reverse of Midnite's choice.

**Why change case on a `String` and not a `Char`?** Uppercasing `ß` gives
`SS` and the lowercase form of `Σ` depends on its neighbours. The
compiler pins the Unicode data for these explicit conversions, so changing
browsers doesn't change the result. A program using neither conversion
needs none of the tables.

**Why does splitting at `""` give empty ends?** The empty string is present
at both ends as well as between characters. Counting those matches keeps
one more part than matches, makes joining undo splitting and lets replacement
mean split followed by join. `String.to_list` already gives just the characters.

**Why let the closing quotes set the indentation?** If the least-indented
line set the margin, adding one line could change every other line of a
multiline string. The closing `"""` gives the reader a visible left edge.
Joining lines with `\n` rather than ending each with one avoids an extra
empty part when splitting on `\n`, or a blank line with `Console.write_line`.
An empty line before the closing quotes asks for a final newline.

## Modules and examples

**Imports and compatibility.** With no shadowing, importing everything would
let a library break a client by adding a function with the name of a local
parameter. With shadowing it could silently change what a name means. This
is also why default imports bring no unqualified functions. A vocabulary
like HTML tags might yet justify a different trade-off.

**Why can't an alias name a module the file doesn't import?** A third
module can return a value of that module's type. A diagnostic saying
`Shape.Point` could then mean either the real `Shape` or the alias. Using the
entry header to locate the program likewise keeps imports independent of
the directory from which the command happens to run.

**Why expose operations together?** A hidden constructor can protect an
invariant. A hidden operation would leave clients able to name an effect
group but unable to write a complete handler for it. Adding an operation
therefore changes every handler's contract.

**Examples are client code.** A reader can paste `List.take(…)`, not the
private spelling used inside `List`. A `Bool` expression needs neither a
REPL transcript nor a printable form for every type. Keeping examples out
of ordinary builds also prevents a comment in `Option` that mentions `List`
from introducing a dependency back on a module that imports `Option`.

## Managed programs

**An action keeps its own type.** If `Cli.Program` gave every action the
same allowance, a caller would have to supply every host effect even to run
a pure action. `Cli.Program<action>` preserves the difference. Recognising
`main` by type works even when another file built the value, without
launching an unrelated constructor called `Program`.

**Permissions aren't effects.** A path is often known only at run time.
Refusing to launch a writer without a grant would also refuse its code for
dealing with denial. A write grant needn't let a report generator read old
reports. And checking a resolved path before opening it leaves a race:
a directory can become a symlink. `O_NOFOLLOW` protects only the last
component, so every component has to be last in turn. Hard links can alias
an outside file even then. This is why the command holds the grants and
checks open files before truncation rather than relying on Node's path APIs.

**Why pass a request, not a connection?** A complete, bounded request is a
value a test can make. A complete response doesn't depend on the lifetime of
a reader or writer. The application runs with the handlers at `serve`, not
in an answer outside them. Sending starts a write; releasing the slot waits
for the write to finish or the transport to close. That way even a cancelled
job owns its exchange through child cleanup and transport release. The slot
limit isn't a connection limit: a slow upload shouldn't occupy a worker.
A future HTTP/2 host could admit several streams on one connection.
Resetting one stream would cancel just its job. A native host should pass
[the same lifetime tests](../test/http.t/slots.mjs): wake a waiter once,
keep ownership of unclaimed offers and join release before reusing a slot.
The socket and callback representations can differ.

**Why a worker for `midnite run`?** Node's `--stack-size` moves V8's limit
without allocating the underlying stack. A worker allows a real stack size
and lets the launcher report failures that don't reach the program, including
ones while loading the module. A built module used directly from JavaScript
has only its caller's stack.

## Grammar constraints

These are pitfalls from small LALR(1) grammar experiments, not limitations
of a hand-written parser. Layout didn't disambiguate anything in the trials.

- A binding starting with `(` can continue the previous value as a call,
  `[` would compete with indexing, and `-` can continue a subtraction.
  Looking past the closing `)` for `=` would settle the first. `Pair(a, b)`
  avoids it. Dropping `in` from `let` also conflicts on `(` and `-`.
- A return annotation on `fn` competes with the arrow of a function type.
  `fn (x) : (Int, Int) -> …` illustrates it. A different lambda arrow
  resolves the conflict.
- `List<a>` is unambiguous in a type. `f<Int>(x)` in an expression would
  compete with comparisons. `List<Int>=` needs a closing `>` followed by
  `=`, and a future `>>` operator would meet nested types.
- Without `end`, a `|` after a nested `match` could belong to either match.
  Requiring parentheses around a nested match at the end of a branch also
  worked. Guards and alternatives parsed with `end` in place.
- In `match handle(x) with …`, looking for `with` doesn't settle whether
  `handle` is a name. `as` and `exposing` also conflicted as ordinary names;
  `foreign` and a proposed `opaque` did not.
- A capitalised name before a dot could be a module or a constructor whose
  field is read. Treating it as a module removes the conflict. An update
  written `point with (…)` competes with `match … with`.
- `[a..b]` could be a range or a one-element list containing a range if
  `..` were also an expression operator.

## Open questions

- **Collection traversal.** `Set` and `Map` compare ascending contents.
  Could a hash collection offer equality by contents without exposing
  insertion history through iteration, including effectful callbacks?
- **Aliases.** `type Names = List<String>` is distinguishable from a wrapper.
  `type Meters = Float` looks like a nullary constructor. How would aliases
  work without making parsing depend on scope or diagnostics pick a spelling?
- **Library growth.** Adding a module like `Clock` can displace a user's module.
  Should packages or the library have a namespace? And `Option.to_result`
  and `Result.to_option` in their natural homes would create an import cycle.
- **Text.** Should the compiler pin the Unicode version for normalisation
  and grapheme boundaries too? Would interpolation earn a second spelling
  of `<>` if the expression inside had to be a `String`?
- **Call sites.** Is `~` worth keeping beside `=` for the unambiguous `~width`
  shorthand? Are parameters and record patterns where no shadowing costs too
  much? Real pipelines and callbacks are better tests than isolated calls.
- **Portability.** Which tail calls should be guaranteed to run in constant
  stack space? How closely should transcendental functions agree across
  backends? The original aim was to emit native code directly rather
  than through LLVM. [Deploying one executable](compiler.md) leaves both
  options open. A second backend would also test what a user-declared
  foreign function can safely promise.
- **Diagnostics.** In `f(x) + f(1.5) + x`, the use that fixes `x`'s type
  doesn't mention `x`. Show that use or the whole chain? Neither side is
  necessarily the mistake. Rechecking only a failing declaration with a
  trace could keep successful checks cheap. Reporting independent modules'
  errors wouldn't require recovery within a module.
- **Documentation and tests.** A constructor or field could carry a `##`
  above its `|` or name. What should actually *read* tags like `@since`?
  Tests beside private code could see more than public examples, but imports
  just for tests could introduce cycles. How would tests of `main` supply
  handlers without importing the entry point?
