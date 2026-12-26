# Writing and consuming a Midnite package

Can two authors each write `import Table`, mean different things, and ship
libraries that work together? Can a company use one of those libraries
without telling a public service what it's building?

These are working notes. The [experiment](../test/packages/) reads
`midnite.toml` for **local workspaces only**. The CLI and editor use the same
files. Neither selects versions nor uses a registry. A [separate trial](#selecting-a-release-offline)
selects and replays releases for one example without fetching or publishing.
A [company-only trial](#a-company-only-installation) authenticates that
catalogue in memory. A [local acceptance trial](#accepting-a-release-once)
checks competing submissions and compares releases against their original
dependencies. The [range trial](#what-can-a-version-range-promise) then
varies the pins without changing the release. Ordinary
[scripts and projects](language.md#modules) still need no manifest.

## Try the command

From the compiler checkout in the development shell:

```sh
just build
dune runtest test/packages test/lsp.t
midnite package check test/packages/arguments
midnite check test/packages/arguments/test/ArgumentsTest.nite
midnite test test/packages/encoding --verbose
midnite test test/packages/example --verbose
midnite run test/packages/example/src/Main.nite -- encode 'λ 🙂'
midnite run test/packages/example/src/Main.nite -- decode CEBB20F09F9982
```

`encode` prints `cebb20f09f9982`. `decode` prints `λ 🙂`. Try decoding `ff`:
it's valid hex, but not UTF-8. That's the command's decision, not the
encoding library's. The [command test](../test/packages/example/test/CommandTest.nite)
checks the exit and output under handlers.

| Package | Exposes | Needs to run | Also needs for tests |
|---|---|---|---|
| [midnite/check](../test/Support/) | `Support.Table`, `Support.Fuzz` | — | — |
| [midnite/arguments](../test/packages/arguments/src/Arguments.nite) | `Arguments` | — | check |
| [community/encoding](../test/packages/encoding/src/Hex.nite) | `Hex` | — | check |
| [midnite/example](../test/packages/example/src/Main.nite) | `Main` | arguments, encoding | check |
| [garden/stack](../test/packages/stack/src/Stack.nite) | `Stack` | — | — |
| [garden/queue](../test/packages/queue/src/Queue.nite) | `Queue` | stack | check |
| [community/parser](../test/packages/parser/src/Parser.nite) | `Parser` | stack | — |
| [garden/queue-batch](../test/packages/queue-batch/src/Queue/Batch.nite) | `Queue.Batch` | queue, stack | — |
| [shop/jobs](../test/packages/jobs/src/Main.nite) | `Main` | parser, queue, queue-batch | — |
| [shop/batches](../test/packages/batches/src/Batches.nite) | `Batches` | parser | — |
| [tools/replicas](../test/packages/replicas/src/Replicas.nite) | `Replicas` | — | — |
| [shop/intake](../test/packages/intake/src/Intake.nite) | `Intake` | parser, replicas | — |

Testing `example` runs one suite, not the suites of three dependencies. Its
build contains both libraries and neither test helper. See the
[transcript](../test/packages/run.t).

## What belongs in a name?

The trial favours **one publisher scope**, whether the publisher is an
individual, team or organisation. A flat name is enough if one team controls
all names at a source. With independent publishers, a flat namespace moves
the collision to publication: who gets `rows`? Scopes let both publish it
without putting the publisher in every module header or call. There are
three different choices:

- **Authority**: who is authoritative for this package? The workspace has
  an unnamed local source and can label independent sources. Both `company`
  and `public` can have a `garden/rows`.
- **Package**: which publisher's `rows` at that source? `garden/rows` and
  `work-shop/rows` are different packages, even at the same version.
- **Import**: what does this client call a module? Usually just `Table`.
  A client that needs both can select a prefix for one, then write
  `import Other.Table as T`. The prefix and `as T` don't create new types.

There is a cost: a distributor has to decide who controls a scope and how
membership, key changes and transfers work. A string that looks like a
company name proves nothing. Bind publisher authorisation to the **source
and scoped name**, not to a display name. Don't try other scopes or sources
on a miss. There's no reason to make a script reserve a name or register an
account. The experiment doesn't need nested scopes or a special kind of
organisation account.

## The local manifest trial

The [workspace catalogue](../test/midnite.toml) maps scoped names to
member directories. It also declares its own package, `midnite/check`,
which uses the existing `Support/` sources. A member names the ancestor
containing the catalogue, and the catalogue must name that member at that
path. This avoids a search through parent directories and stops a dependency
from supplying a path for another package. It's a model for working on one
checkout, not a format to publish verbatim. In this trial each authority,
scope, package name and member directory component starts with a lowercase ASCII
letter and uses only lowercase ASCII letters, digits and hyphens.

One directory can't belong to two members. That includes listing another
member's `src/` or `test/` as a package: the same file could otherwise
acquire two owners. A project can itself be called `test`, as in this
checkout. With no manifest above it, opening `test/Support/Fuzz.nite`
checks the same package boundary as `midnite package check test`.

Here's the [consumer](../test/packages/example/midnite.toml):

```toml
[package]
name = "midnite/example"
workspace = "../.."
exposes = ["Main"]

[dependencies]
"midnite/arguments" = { modules = ["Arguments"] }
"community/encoding" = { modules = ["Hex"] }

[test-dependencies]
"midnite/check" = { modules = ["Support.Table"] }
```

`modules` makes a module available to import; it doesn't import anything
into a file. In [Main](../test/packages/example/src/Main.nite) the lines are
still `import Arguments` and `import Hex`. The compiler checks that each
selection is in the supplier's `exposes`. A file under `test/` also gets the
root's test selections. That privilege doesn't follow it into `src/` or the
packages it imports. If two selections compete for the same spelling, the
[diagnostic](../test/packages/visibility.t) points at both entries in the
manifest. You can correct a malformed value in an unsaved manifest and
[keep navigating](../test/lsp.t/packages.mjs) in the same editor session.

## Same name, different authorities

The [migration project](../test/packages/transfer/midnite.toml) uses two
packages that both declare `name = "garden/stack"` and `module Stack`.
The **catalogue** assigns the authority, not the package being loaded:

```toml
[workspace]
"company:garden/stack" = "legacy"
"public:garden/stack" = "upstream"

[dependencies]
"company:garden/stack" = { modules = ["Stack"], prefix = "Legacy" }
"public:garden/stack" = { modules = ["Stack"] }
```

The [adapter](../test/packages/transfer/src/Transfer.nite) imports
`Legacy.Stack as Old` and `Stack`. Its inferred signature is
`fun migrate(previous : Old.Stack<a>) : Stack.Stack<a>`. Same fields, same
function names, different types. The old `to_list` gives arrival order;
the new one gives pop order. The adapter replays the history with the new
`push`, rather than passing an old stack to it.

```sh
midnite run test/packages/transfer/src/Main.nite
# Pair([1, 2, 3], [3, 2, 1])
```

The [experiment](../test/packages/authority.t) moves one directory without
changing its authority or contents. Both the public contract and the emitted
program stay identical. Swapping just the two dependency selections changes
`migrate`'s contract. The [editor](../test/lsp.t/packages.mjs) follows the
swap to the other definition even before saving the manifest. Opening a
supplier directly doesn't make it a different package. Its role as the entry
or a dependency matters for documentation and test discovery, not identity.

In a local workspace an unqualified dependency stays at its importer's
source. A local member may request a named source explicitly. A member
from a named source may not reach into a different source, even if the
application already loaded the package. A miss never tries another source.
These are [local graph rules](../test/packages/test_workspace.ml), **not
trust decisions**. A checkout can label any directory `company`; it can't
establish who published the files. There are no endpoints or credentials.

## Why not just add more source directories?

First try putting `encoding` and `check` in one tree. No two files have the
same module name. Yet `import Support.Table as Table` in `Support.Fuzz`
fails: `encoding` has a module named `Table`. Today's [alias rule](decisions.md#modules-and-examples)
keeps printed types unambiguous **within one program**. Here it would make
the author of `check` responsible for names in somebody else's package.

Now bring in `arguments`. Both libraries have a private `Table.lookup`.
[One](../test/packages/arguments/src/Table.nite) looks up a command by name;
[the other](../test/packages/encoding/src/Table.nite) reads a hex digit. No
ordering of source directories can pick the right one for both callers.

The [loader](../lib/frontend/loader.ml) now resolves an import in the
importing package. Only the selections from *direct* dependencies compete
with that package's own modules. No search order breaks a tie. Two paths to
the same package share its definitions. A cycle is an error. The module
header still decides which declarations an importer gets. An internal
module can expose functions to its neighbours without becoming importable
from another package. This isn't a way to keep shipped source secret.

The first trial rewrote imports in generated copies. Its tests passed while
opening [ArgumentsTest](../test/packages/arguments/test/ArgumentsTest.nite)
in the editor reported a missing `Support.Table`. Now `Cases.examples`
[leads to](../test/lsp.t/packages.mjs) the real [definition](../test/Support/Table.nite),
even with unsaved changes. `Cases` avoids an alias clash with the private
`Table` in `arguments`. The alias `Table` **inside** `Support.Fuzz` is
fine: it belongs to a different package.

## Can a release break an unchanged client?

**Adding a module can break an import.** In the [upgrade test](../test/packages/test_scope.ml),
`rows` exposes `Table` and `codec` keeps its own `Table` internal. Change
just `codec` to expose it. Now the client's existing `import Table` is
ambiguous. `as T` doesn't help: which module is getting the alias? Automatic
visibility of every new export is convenient, but makes it hard to classify
an addition as backwards compatible.

In the [executable upgrade](../test/packages/visibility.t), the client
selects `Table` from `garden/rows` and `Codec` from `work-shop/rows`.
Exposing `Table` from the second package too leaves the unchanged
client running. To use both, the consumer changes the second selection:

```toml
"work-shop/rows" = { modules = ["Codec", "Table"], prefix = "Other" }
```

`import Table` and `import Other.Table as T` now resolve independently.
Passing `T.row(1)` to `Table.read` reports that it needs `Table.Row`, not
`T.Row`, even though both types have the same representation.

The same test models **always qualifying** dependency imports. We give both
suppliers a prefix and keep the selections in sync with their full export
lists. `import Garden.Table as Table` survives the upgrade too. But even
`import Codec` becomes `import Other.Codec as Codec` despite never colliding.
Always qualifying could save listing modules in the manifest. For now, try
paying that cost once per project rather than in every importing file.

## Checking a package

`midnite package check DIR` starts from **all** the modules in `exposes`,
not just the ones a particular application imports. It checks their imports
but doesn't need a `main`, load test dependencies, run initialisers or fetch
anything. A file outside that graph can still be broken. Keep running the
package's own tests separately.

**An internal import is fine. An internal type in a public signature isn't.**
`Hex` uses `Table.lookup` without making `Table` part of its API. Documenting
`Hex` no longer publishes a separate page for `Table`. But try hiding
`Support.Table` in `midnite/check` while exposing `Support.Fuzz`. A client
can get a `Test.Check<Support.Table.Row<Int, Int>>` from `Fuzz.check` without
ever importing `Support.Table`. The [check](../test/packages/run.t) now stops
at the declaration of `check`, not at its caller:

```text
`Support.Fuzz.check` is public, but its signature mentions the type `Support.Table.Row` from an internal module
```

Expose the defining module or change the signature. This applies to inferred
results, constructor data, operations, constraints and [effect bounds](effects.md)
too. An opaque type can still use internal types in its hidden representation.
Ordinary compilation and the editor make the same check on each public module
they reach. An [editor test](../test/lsp.t/packages.mjs) makes a helper public
by changing only the manifest.

## Comparing two local releases

For [semantic versioning](https://semver.org/spec/v2.0.0.html), try
`midnite package diff OLD NEW` with two local directories. The compiler
checks both from source and requires the same authority and scoped name.
It compares what clients import, not Markdown, compiler-generated identifiers or function
bodies. An alias, a positional parameter name and a type variable's spelling
can change without changing the contract. A named argument label can't.

| Finding | Example | Advice for a stable API |
|---|---|---|
| Breaking | Removing a function, renaming `~input`, adding a case to a public type or an operation to an effect | Major change |
| Review | Different type, constraint, callback allowance or representation behind structural equality | Check existing clients before choosing |
| Additions only | Another exposed module | Minor candidate |
| No checked changes | Reworded docs or a new implementation of the same contract | Patch candidate, subject to behaviour |

The [client tests](../test/packages/test_contract.ml) check an old program
unchanged against both releases. Adding an operation breaks handlers and
adding a constructor can break exhaustive matches. A changed constraint may
also break a client; the trial reports it for review rather than deciding
which signature is more general. Invocation requirements are compared at the
arrows a caller sees, including bounds and flows between them.

**Identical documentation, different capabilities.** In the
[filter upgrade](../test/packages/run.t), an opaque `Filter` changes from an
integer to a predicate. The Markdown pages compare equal. The diff reports
that `Filter.Filter` lost `Eq`: the unchanged client can no longer compile
`Filter.at_least(5) == Filter.at_least(5)`.

**A dependency can break a client that doesn't import it.** Suppose
`Api.items()` returns a list of tokens from `garden/values`. Change only
that dependency so a token can now hold a function. Both versions of `Api`
check, but `Api.items() == Api.items()` stops compiling. The diff follows
public signatures into the defining modules and reports the loss of `Eq`
on `garden/values:Values.Token`. This works through readable fields too.
The [tests](../test/packages/test_contract.ml) also remove an implementation
of a shared constraint and add an operation to a shared effect. Merely using
`Token` in a function body doesn't make it part of the contract.

### Same items, different histories

```sh
midnite package diff test/packages/queue-list test/packages/queue
midnite run test/packages/queue/test/history.nite
midnite test test/packages/stack --verbose
midnite test test/packages/queue --verbose
```

The [first queue](../test/packages/queue-list/src/Queue.nite) appends to a
list, copying it on every enqueue. The [second](../test/packages/queue/src/Queue.nite)
pushes onto one stack and transfers items to the other when the front is
empty. Both have the same public functions, the same documentation **and**
`Eq`. The [same client](../test/packages/collections.t) builds `[1, 2]` two
ways: enqueue 1 and 2, or enqueue 0, 1 and 2 and then dequeue the 0.

| Implementation | `Queue.equal?(direct, rest)` | `direct == rest` |
|---|---|---|
| One list | `True` | `True` |
| Two stacks | `True` | `False` |

The second queue has the items in the back stack in one history and the front
stack in the other. `==` compares the stacks; `Queue.equal?` compares dequeue
order. A [stack](../test/packages/stack/test/StackTest.nite) doesn't have this
problem: pushing and popping an extra value restores the same list.

The diff asks for **review** when an opaque type keeps `Eq` but the data
it stores changes, including through another type. Renaming a private type
or reordering its constructors doesn't count. Swapping fields of different
shapes does, even if the set of reachable types hasn't changed. The diff
doesn't print those private fields. That's a prompt to test, not proof of a
break. Even keeping the storage unchanged and changing how it's filled can
change equality.

The command is advisory. It doesn't assign versions, compare whole dependency
graphs or authenticate either checkout. For example, adding a dependency
used only inside a function can still give a **patch candidate** here. A
client might now have to trust another source or satisfy another version
constraint. Compare release requirements separately from the checked API.

## One stack or two?

```sh
midnite run test/packages/jobs/src/Main.nite
midnite test test/packages/jobs --verbose
```

[The client](../test/packages/jobs/src/Main.nite) appends a batch of jobs to
an existing queue. `Queue` and `Queue.Batch` are supplied by **different**
packages. The client imports neither `Stack` nor any of its constructors:

```midnite
fun submit(pending, text) =
    let
        Some(jobs) <- Parser.batch(text, String.to_int)
    in
    Some(Batch.enqueue(pending, jobs))
```

The parser pushes 2 then 3, so the stack has 3 on top. `Batch.enqueue`
restores arrival order. With job 1 already waiting, the result is
`Some([1, 2, 3])`. A bad field rejects the batch. All three libraries use
`Stack`, and the build contains just one `Stack.mjs`. The [editor test](../test/lsp.t/packages.mjs)
finds one definition of `Stack.push` and previews a breaking edit in both
callers without saving it. A search from the Stack project alone, however,
can find its own tests and miss both clients. The editor declines a rename
of `push` rather than offering a partial edit. Local names, import aliases
and helpers in internal modules don't have that restriction.

Now change `Stack.push(stack, value)` to `Stack.push(stack, ~value)` and adapt
only the parser. The [upgrade trial](../test/packages/versions.t) tries three
ways of connecting the unchanged client. At one authority the workspace has
only one slot per scoped name, so `garden/stack-old` models a separate type
identity. The two `Stack` declarations still have identical representations.

| Parser uses | Queue.Batch uses | Queue uses | Result |
|---|---|---|---|
| New | New | New | `Queue` still passes `value` by position |
| New | New | Old | Client runs; the old stack stays inside `Queue` |
| New | Old | Old | Both libraries check, but `Batch.enqueue` rejects the parser's stack |

**Parser's signature hasn't changed.** But `Stack.Stack` appears in its
result, so the diff also compares the supplier's checked module. A change to
`push` matters to other callers sharing that module, not necessarily to a
caller of `Parser.batch`. The diff asks for review rather than calling this
a breaking change to Parser:

```text
community/parser: review required
  review: shared dependency: `garden/stack:Stack.push` changed named arguments (none → 2: `~value`)
```

This warning is deliberately conservative. It doesn't know which other
functions an application uses, compare version intervals or decide which
of the three graphs will work. A compatible addition elsewhere in `Stack`
isn't an addition to Parser.

For a first resolver, try **one release per authority and scoped name per
program**. Never equate two definitions on the strength of a version number
or their fields. This deliberately rejects the working middle row. Allowing
private copies could recover it, but import visibility alone can't tell us
which types cross a boundary, and hidden storage can affect equality.

## Selecting a release offline

The [test driver](../test/packages/offline.ml) has a finite catalogue and
explicit policy for `shop/jobs`. It is **not** a `midnite` command or proposed
manifest syntax. From the compiler checkout:

```sh
dune build test/packages/offline.exe
(
  cd test/packages
  trial=../../_build/default/test/packages/offline.exe
  "$trial" company select | "$trial" company replay
)
```

`select` writes a reviewable [JSON lock](../test/packages/lockfile.ml) to
stdout. Run it without the pipe to inspect it. The trace on stderr counts
catalogue and cache lookups. `replay` gets no catalogue. It checks `Main`
with the compiler using just the local project and verified dependencies
under their original paths. It doesn't execute them.

The compiler gets the selected owners and permitted edges, **not** the
checkout's workspace catalogue. In the public trial `company:shop/jobs` is
explicitly allowed to use `public:community/parser`. An unqualified request
must match exactly one approved dependency of the importer, not just any
package in the cache. Replay still works after moving the files away from
the catalogue.

How can we tell which `Stack` the checker sees? In the [replay test](../test/packages/offline.t),
annotate `Parser.batch("1", String.to_int)` as an `Int` to see the actual
type. It's `Option<company:garden/stack:Stack.Stack<Int>>` in one installation
and `Option<public:garden/stack:Stack.Stack<Int>>` in the other. Changing only
the selected authority of a type in an inferred public result also changes
the [checked contract](../test/packages/test_contract.ml).

The [selector](../test/packages/selection.ml) tries direct dependencies
before indirect ones, newest first within the requested interval. The lower
bound is included, the upper excluded. Only numeric releases with a positive
major are in this trial. These are **declared** requirements, not compatibility
inferred from major numbers. The selector can reconsider a choice after a
version conflict or cycle, not after a policy denial or an unavailable source.
The first solution isn't necessarily the newest for every library. The
[tests](../test/packages/test_selection.ml) compare it with enumerating all
assignments for 1,024 small catalogues.

This isn't a targeted update algorithm. Adding a test helper and selecting
again can **also** upgrade unrelated production packages. Nor is the search
ready for arbitrary catalogues: put six unrelated packages with eight
versions each before a conflicting pair. It tries the same conflict under
all 262,144 assignments. Compare preserving existing pins and skipping
choices unrelated to a conflict before exposing an update command.

The newer parser requires the new calling convention. The default selection
backs up to parser `1.0.0` and shares stack `1.2.0`. In the same directory,
`"$trial" public select --new-parser` requires parser `1.1.0` or later in
`1.x` and **fails**, before even looking up `stack`:

```text
cannot share one release of public:garden/stack in this selection:
  company:shop/jobs -> public:community/parser@1.1.0 requires >=2.0.0 and <3.0.0
  company:shop/jobs -> public:garden/queue@1.0.0 requires >=1.2.0 and <2.0.0
```

`queue-batch` accepts either version, so isn't blamed. The names before `:`
are local authority identifiers, not URLs. The [replay trial](../test/packages/offline.t)
also runs entirely under `company` with no public probes. The same bytes
are independently approved at both sources; changing the caller's policy
doesn't reinterpret a public lock as a company lock.

### Test the versions you ship

An [offline test](../test/packages/test_selection.ml) gives the application
a choice of Stack `1.2.0` or `1.10.0`. Its test kit needs a version below
`1.9.0`. Selecting separately would run tests with `1.2.0` and ship `1.10.0`.
Instead, select once for the project and its own tests. Both replays use
`1.2.0`; production never opens the test kit's files. If production needs
at least `1.9.0`, selection fails rather than testing a different release.

The cost is real: a test kit can hold back a production upgrade. A change to
its requirements invalidates the lock, and both replays need approval for
the complete graph. Test-only imports still stay out of production, and a
dependency's own test requirements never participate. This is a rule of the
selection trial, not a new requirement for `midnite package check`.

### What a lock establishes

- Record the root's production and test requirements separately, and every
  reachable release's authority, scoped name, version, dependency
  intervals and BLAKE2b-256 digest of its fixture filenames and bytes. Don't
  freeze the mutable application or include credentials and filesystem paths.
- Start again from the current project, not from an arbitrary list in the
  lock. Recheck permission on each edge and approval of each complete release
  record. Reject missing, duplicate, out-of-range and extra pins before
  opening the cache. A cache miss or changed bytes stop replay; they never
  trigger a fresh selection.
- Replace stack `1.2.0` with `2.0.0` and edit the digest to match. The
  independent list of approved records still rejects the substitution.
  That list is a **test input**, not publisher authentication. The fixture
  inventory is one manifest and one source per dependency, not an archive
  format. No ordinary compiler or editor invocation reads or updates a lock.

**Approval isn't freshness.** An index can omit a newer fix and still offer
only approved releases. The tests reproduce that result and show that
withdrawing approval independently blocks both selection and replay. They
don't establish how a client learns of the withdrawal.

## Who gets to choose a source?

**No official service should be required**, even for metadata, checksums or
version comparison. A team must be able to work from paths, a vendored
snapshot or its own registry, with public access turned off. A registry is
an authority for particular packages; a mirror is another way to get the
*same verified contents*. Moving a mirror mustn't change type identity.
Changing authorities requires an explicit decision.

The [local checks](../test/packages/test_workspace.ml) reject unlisted
members, mismatched identities and paths outside the catalogue. The CLI and
editor use physical directories and singly linked files for manifest-directed
reads. Local sources are mutable; this does **not** authenticate a publisher.

Separately, the [offline policy tests](../test/packages/test_scope.ml) record
lookup requests across two hypothetical authorities.
If `company` lacks `codec`, a copy at `community` must neither satisfy the
request nor receive a query for it. And permission for an app to use a
community package does not let that package request a company dependency.
Check the edge **before** lookup, even when the app already selected the
company package. The test supplies that policy separately from the package
records. Those graph checks don't authenticate either source.

The two trials differ here. An edge from `company:shop/jobs` to
`public:community/parser` is possible in a selected graph but not between
named members of a local workspace. Keep **deny by default** for a named
source. For a release, record the exact requested authority and require an
independent grant for that importer and supplier. A checkout alone cannot
supply the grant. How to work locally on such a graph is still open.

## A company-only installation

Can a developer with a reviewed lock and all four libraries cached keep
working when the catalogue expires? What if the publisher changes keys or
someone withdraws the locked release?

```sh
dune build --force @test/packages/trust
```

The [trial](../test/packages/trust.py) uses the Python reference client for
[The Update Framework (TUF)](https://theupdateframework.github.io/specification/latest/)
with disposable signing keys, a controlled clock and a mirror that serves
bytes from memory. No sockets, public service or package downloads. The
company supplies the initial trusted root **outside the checkout**. Putting
a different, correctly self-signed root beside `jobs` doesn't change it.

The company signs notices and delegates one catalogue apiece to `garden`,
`community` and an unused publisher, `idle`. All three are **at `company`**.
TUF normally lets the top-level targets role supply `garden.json` directly.
This trial requires a single hop to the `garden` role instead, even if a
previously verified `garden.json` is on disk. The company still chooses and
can replace the publisher key. This isn't protection from the company.

TUF authenticates a file, not the Midnite names inside. The [OCaml driver](../test/packages/offline.ml)
checks that even a properly signed `garden.json` can't speak for
`company:community/parser` or `public:garden/stack`. A publisher can declare
a dependency, but can't grant access to its authority. Company notices must
identify a release using the same name and version rules as the selector
and a known publisher. A malformed notice stops use of that company's
approvals until corrected; it isn't an empty list of withdrawals. A valid
withdrawal needn't be in today's publisher list. Only the issuer can check
the intended release against a complete publication history.

A fresh selection explicitly refreshes the installation. Replay consults
only the installation's decisions, the lock, project and cache. Both use the
same selector as the offline trial. Each successful replay rechecks the
actual `shop/jobs` client with the compiler, without executing it. The
compiler, editor and installed CLI know nothing about TUF.

### What happened to Stack 1.2.0?

The next compatible release, `1.2.1`, just renames a local variable. Its
checked API is unchanged but its bytes differ. Start with a lock for `1.2.0`.
These are **policies tested**, not rules imposed by TUF or by Midnite:

| What the installation learns | Fresh selection | Replay of the old lock |
|---|---|---|
| Advisory on a selected release | Reports it without changing version preference | Reports it and still checks the release |
| Company delists `1.2.0`, publisher still authenticates it | Excludes `1.2.0` | Works, even on a new installation |
| Same publisher key omits `1.2.0` | Excludes `1.2.0` | Earlier approval keeps its original deadline; no new approval |
| New publisher key signs the same records | Same graph | Works without editing the lock |
| New key offers only the patch in `1.x` | Picks `1.2.1` | Refused until the old record is approved again |
| Company withdraws `1.2.0`, publisher still lists it | Excludes `1.2.0` | Refused before opening the cache |
| Mirror unreachable | Refused | Earlier approval or explicit exception keeps its original deadline |
| `idle` has expired, malformed or missing metadata | Reports `idle` unavailable; Jobs still selects | No effect on Jobs |
| `garden` supplies a malformed list | No selection needing `garden` | No new approval or extension |
| `garden` signature or hash fails verification | No selection needing `garden` | Drops that publisher's approvals |

A publisher failure isn't an empty catalogue. If the solver needs that
publisher, it stops rather than backing up to a version that avoids it.
The trial refreshes a fixed set of catalogues, even when provisioning a
machine before checkout. It doesn't model discovery or fetching at scale.

**Compare a strict deadline with an explicit exception.** Ordinary replay
stops at the earliest expiry of the company metadata and the approvals
needed by the lock. A new selection and a review must still be current when
they finish. A reviewer can authorise one exact lock for three days **from
review**. The timestamp lasts a day. These are test intervals. After a day
the exception still lets the developer check the app. It can't select, renew
itself, approve even a whitespace edit to the lock or excuse changed bytes.

The cost is visible on two machines. One learns of a withdrawal and stops.
The disconnected one still checks the withdrawn release until it refreshes
or its separate permission runs out. **Offline verification cannot discover
new withdrawals.** A failed connection doesn't erase a review. A verified
withdrawal does, even if the next download fails. The issuer keeps withdrawals
in every later notice list, so a new client learns them too. A client that
sees a known withdrawal disappear refuses that inconsistent history. This
trial has no way to reinstate a withdrawn version. Use a new version.

### What does a new machine know?

- **Rollback.** Snapshot 2 withdraws `1.2.0`. A machine that has seen 2
  rejects snapshot 1 after a restart. A new machine with just the same trust
  root accepts 1 while it's unexpired. It can select and check `1.2.0`. It
  can't replay a lock for the unseen `1.2.1`. The company can provision a
  machine with the signed metadata and catalogue from 2 **before checkout**.
  That establishes a minimum, not proof that 3 doesn't exist.
- **Replacement.** Publish new, validly signed metadata giving `1.2.0` the
  patch's digest. TUF accepts the update. A machine that remembers the first
  record quarantines **that version**, even if only the requirements change
  or a new publisher key signs it. A conflict on `2.0.0` doesn't stop Jobs
  using `1.2.0`. Selection reports the quarantine even if it finds a usable
  alternative. A machine without that history selects the replacement and
  checks it against the matching cache. A valid new signature doesn't make
  releases immutable. If the first record was fraudulent, withdrawing that
  version and releasing a new one avoids reusing a disputed name.
- **Authority labels.** A lock doesn't say which keys to trust. Two unrelated
  installations called `company` can replay the same lock **only if each
  approves the exact records independently**. The updater follows a signed
  root rotation starting from the installed bootstrap. Swapping out that
  bootstrap is not a rotation. Organisations still need a shared, stable
  meaning for each authority label.

Keep the observed records and withdrawals as well as TUF's metadata outside
the checkout and disposable source cache. Losing that history changes the
answer. The trial assumes a protected installation directory, one writer and
a trustworthy clock. It rejects times before the last observed check, which
can't detect a clock that simply stops. It doesn't secure storage, authenticate
human reviewers or establish a publication history for a first-time client.

## Accepting a release once

Can a publisher retry `company:garden/stack@1.3.0` after losing the reply?
Can its next owner replace `1.3.0`? These are questions about **publication
history**, not what a current catalogue lists or a developer can still use.

```sh
dune build --force @test/packages/acceptance
dune runtest --force test/packages/history.t
```

The [local experiment](../test/packages/acceptance.mli) starts **after**
authentication. An administrator assigns a publisher account and key ID to
one scope at one authority. The publisher submits a package name and version,
the manifest and production source bytes, and one version interval per direct
dependency. A submission can't grant rights, supply a trusted digest, pick
the exact graph or choose a comparison baseline. No TUF, network, archive,
upload or new `midnite` command.

The authority binds the manifest to those requirements, selects from its
accepted releases and checks every exposed module. It accepts only source
files reached from those exports. Tests aren't part of this check, and no
package code runs. The authority retains the sources, digest, requirements,
exact production graph, checking environment, publisher and comparison
evidence together. The [tests](../test/packages/test_acceptance.ml) pause a
writer after checking, while its record is still private, and let another
process commit first.

| What happens | Result |
|---|---|
| Identical submissions, even with the files or requirements listed in another order | One acceptance; the retry gets the original receipt without selecting again |
| Change one source byte **or only an interval** under the same version | The first binding stands; the other is refused |
| The writer exits before commit | No version taken; a retry can succeed |
| The writer exits after commit but before replying | The retry finds the complete result |
| A publisher transfer or access revocation wins the race | The losing writer checks permission again and stops |
| A new dependency or comparison baseline wins the race | Repeat selection, checking and comparison against the new history |

A retired key can't even retry. A replacement publisher can submit a new
version but can't reassign an old one or change its attribution. Getting an
old receipt isn't permission to replay its dependencies. Losing access to a
supplier can prevent even comparing a proposed migration away from it. We
haven't settled who should have separate access for historical checks.

This tests one host with a **protected, append-only directory**. Grants and
releases compete for the same next position using [exclusive file creation](../lib/host/publication.mli).
A checksum detects accidental damage, including to the requirements. It
doesn't stop someone who can rewrite or roll back the directory. Reading the
whole history on each attempt is for small trials. The tests cover process
exit, not power loss, distributed writers or a dishonest authority.

### Which Stack did Parser use?

The [Batches client](../test/packages/batches/src/Batches.nite) imports only
`Parser`. It compares the results of parsing two lists of jobs:

```midnite
fun same?(left, right) =
    Parser.batch(left, String.to_int) == Parser.batch(right, String.to_int)
```

Give Parser `1.0.0` a requirement of `>=1.0.0` and `<3.0.0` on Stack. At
acceptance it gets Stack `1.2.0`. Later, Stack `2.0.0` [builds the list on
demand](../test/packages/stack-lazy/src/Stack.nite). The operations still
check but the stored function rules out `==`. Submit **identical Parser
sources and requirements** as `1.1.0`.

| Experiment | Result |
|---|---|
| Rebuild both with Stack 2 | No checked API changes; misleading patch candidate |
| Check each with its accepted graph, Stack 1.2 → 2 | Major change: `Stack.Stack` lost `Eq` |
| Replay the original Batches graph | Still checks with Parser 1.0 and Stack 1.2 |
| Select again for the same Batches source | `==` fails, **even before Parser 1.1 exists** |

The [local transcript](../test/packages/history.t) reproduces the false patch
candidate. Jobs prints `Some([1, 2, 3])` under both implementations. Only
testing that client would miss the break too.

The acceptance trial compares three things separately: **checked
API**, **declared intervals** and **selected pins**. Losing `Eq` is breaking.
Changing even a private dependency, narrowing or widening a range, switching
authorities or moving only a transitive pin calls for review when there's
no proven break. Unchanged pins don't excuse a new requirement.

One policy records the break; another refuses it within a major version.
The stricter policy rejects Parser `1.1.0` and accepts `2.0.0`, but that
doesn't help new users of `1.0.0`. A maintenance release `1.0.1` narrowing
Stack to `<2.0.0` restores a fresh Batches build. Conversely, Jobs can use
a Parser checked with Stack 2 alongside Queue, which constrains the shared
Stack to 1.x. **A library's accepted graph is evidence, not a lock imposed
on its clients.** Keep version advice specific to the graphs compared.

Order matters too. If Stack `1.4.0` is already out, adding `size` in a late
`1.3.0` looks fine against `1.2.0`. But upgrading from `1.3.0` to `1.4.0`
would remove `size`. Check both adjacent upgrades in version order, without
rewriting older receipts. These checks don't prove behavioural compatibility.

The authority fingerprints the executable containing the checker and the
standard modules it uses, and records the installed language revision. It
refuses to substitute another environment, even for a dependency. This
conservative check can reject an unrelated rebuild. It identifies the
needed tools; it doesn't archive or run an older compiler.

## What can a version range promise?

Choosing a graph that works answers **can I build this today?** An author
who offers a range may be promising more. Another package in a consumer's
project can force a different choice inside that range.

```sh
dune build --force @test/packages/ranges
dune runtest --force test/packages/ranges.t
```

The [read-only survey](../test/packages/acceptance.mli) holds one release,
language environment and local catalogue fixed. It checks every graph the
requirements admit, not every combination of entries in the catalogue.
For instance, Queue's upper bound rules out Stack 2 in Jobs even if Parser
allows it. Each graph still has to pass the same permission, approval, lock
and byte checks as replay. No fetching, running code or editing receipts.

The [tests](../test/packages/test_ranges.ml) distinguish two claims:

- **Builds:** the package checks in every feasible graph. One located
  compiler error is a counterexample.
- **Keeps the accepted API:** it also retains what clients could use under
  the original pins. A checked breaking change refutes this stronger claim
  even when the package itself still checks. Other differences are reported
  for review. The comparison is from the accepted graph, not a guarantee
  that every pair of graphs is interchangeable.

**The reference graph matters even with complete coverage.** Try accepting
Parser before Stack 2, then repeat in a separate history accepting Parser
after Stack 2. Both end with identical releases and feasible graphs. In the
first, Stack 2 takes `Eq` away from Parser's result. In the second, Stack 1
*adds* `Eq` to a result that didn't promise it. The same fresh Batches build
fails in both. To answer whether a client still works, check that client.

### Checking the ends misses real failures

In the [Intake experiment](../test/packages/ranges.t), the client passes two
parsed batches to `Replicas.choose`. The first policy uses the backup if
the primary is missing. The [second policy](../test/packages/replicas-agree/src/Replicas.nite)
requires the results to agree, so it needs `Eq`. Replicas imports neither
Parser nor Stack. Each Parser major uses the corresponding Stack major;
only Stack 2 stores a function. The Parser sources are identical.

| Unchanged Intake | Replicas 1 | Replicas 2 |
|---|---|---|
| Parser 1 | Checks | Checks |
| Parser 2 | Checks | **Fails at `Replicas.choose(left, right)`** |
| Parser 3 | Checks | Checks |

All four corners pass. Starting with both dependencies at version 1,
upgrading either to 2 alone also works. Both suppliers check separately.
Intake is accepted with Parser 3 and Replicas 2. A downstream project that
needs Parser 2 gets the failing pair under ordinary newest-first selection.
The compiler points at the call in Intake: `choose` needs equality and
the stack returned by `Parser.batch` can't provide it.

**Even staying within one major isn't proof.** In a separate catalogue,
keep Parser and Stack fixed. Replicas `1.1.0` adds the equality constraint
and `1.2.0` removes it. The compiler flags a constraint change for review,
so even the trial that refuses known same-major breaks admits it. Intake
checks on `1.0.0` and `1.2.0` but not `1.1.0`. This is a missed break, not
an endorsement of that version number. Conversely, changing the argument
label on `Stack.pop` also warrants review, but neither Parser nor Batches
uses it and both still check.

### Which requirement should change?

The [trial](../test/packages/ranges.ml) only suggests a bound if it excludes
the failing graph and keeps every graph not known to refute the claim.
For each direct dependency, any such interval must at least span the lowest
and highest pins in those retained graphs. Check the proposed release again.
These are separate small catalogues, not edits to published versions.

- **A bound can help.** Queue needs `Stack.to_list`, private in `1.0.0` and
  public in `1.2.0`. Selecting the newest hides the missing lower bound.
  When `2.0.0` also changes `push` to a named argument, both failures point
  to `>=1.2.0` and `<2.0.0`. The corrected Queue checks throughout that range
  in this catalogue.
- **A gap.** Restore positional `push` in Stack 3. Parser works with 1 and
  3 but not 2. No single interval keeps both working ends and excludes 2.
- **A combination.** In Intake, each direct pin works somewhere. Even
  independent lists of allowed versions can't express just the five good
  pairs. Narrowing either list sacrifices a working combination.
- **An indirect change.** Batches passes and fails with the **same** Parser
  `1.0.0`. The survey identifies the request from Parser to Stack that chose
  `1.2.0` versus `2.0.0`. Parser itself builds on both but loses `Eq` in its
  result. Narrowing Parser's requirement in `1.0.1` fixes fresh selection;
  Batches must also stop allowing `1.0.0` to exclude the old failing graph.

**Recommendation:** refuse a specific promise contradicted by a feasible
graph, not a release merely because the compiler asks for review. Show the
pins and failing use. A new supplier can expose a problem in an existing
range; that doesn't make the supplier illegitimate or invalidate a working
lock. Don't silently narrow requirements or retry with older code on a
compiler failure.

A successful survey covers only those releases at that point in history.
Exhaustive search can grow exponentially. The experiment budgets attempted
assignments, including dead ends. Exhaustion, missing permission or an
unavailable environment gives **no complete result**, not a pass. Even full
coverage doesn't test behaviour: removing `List.reverse` from Queue.Batch
passes both checks but changes Jobs from `Some([1, 2, 3])` to `Some([1, 3, 2])`.

## Before accepting remote packages

These are requirements for a distribution system, not protections provided
by the CLI. Test with independent private and public sources.

- **Opening a checkout.** Checking, building, testing, generating docs and
  starting the editor must not implicitly fetch, update a lock or run an
  install hook. An untrusted manifest can't configure a trusted endpoint,
  request arbitrary local paths or opt into credentials. Fetch and update
  are explicit. A missing offline input needs an actionable diagnostic.
- **Private access.** Bind endpoints, trust roots and narrowly scoped
  credentials in user or organisation policy. Never put secrets in manifests,
  locks, caches of source files or diagnostics. Test denial, redirects and
  outages: no credential forwarding, public fallback or external lookup of
  private names. Partition private cache access as well as network access.
- **Substitution and stale releases.** A digest from the same untrusted
  server as the archive isn't proof of authorship. Authenticate the binding
  of authority, package, version and content digest to an authorised
  publisher. Enforce immutable releases at publication, not just when a
  client remembers an earlier one. Exercise key compromise, recovery, scope
  transfers and [first installation](#what-does-a-new-machine-know) before
  choosing a protocol.
- **Rebuilding.** Review and lock the exact transitive graph, origins and
  immutable contents. A lock is input, not permission. Verify cached bytes
  as well as downloads. Reject escaping paths, links, duplicate or
  case-colliding entries and oversized expansions before making a package
  available. Keep mutable path dependencies distinct from locked releases.
- **Execution.** Packages can't grant themselves host access. No build
  scripts or implicit foreign code. Importing still evaluates pure top-level
  values; running a program, test or example executes code. [Runtime grants](language.md#files-and-permissions)
  are not a sandbox, and compatible types are not proof of safe behaviour.
- **Publishing.** No default upload. Require an explicit destination and
  show the exact files and dependency metadata first. Test that a public
  release can't accidentally include private dependencies, paths, credentials
  or test fixtures. Check and test the actual release contents in isolation.

## Open questions

Should a range declare allowed choices, or also an explicit compatibility
promise? Who rechecks it as the catalogue grows? The trials don't add any
version syntax, admission checks or update policy to the CLI.

The lock alone doesn't preserve the meaning of imports. Replaying the same
Jobs lock after reserving `Stack` as a standard module fails before type
checking. Try fixing the standard names and library for a language version
before choosing syntax.

Use today's equality rules for that comparison. Losing `Eq` is breaking;
changing storage behind `==` still needs review. Test the [opaque equality
alternatives](decisions.md#open-questions) with an external tree whose shape
depends on insertion order before promising stable equality semantics for
published packages. Don't change `Map` or `Set` just to run that trial.
