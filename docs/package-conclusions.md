# What to keep from the package investigation

This branch is a record of [executable experiments](packages.md), not a
change to merge wholesale. The first useful product is **local packages**.
An author can write a library, use it in a second project and change it in
an editor without copying files, installing anything or contacting a service.
A script still needs no manifest.

## The boundary to keep

**The compiler should know how to compile a package graph. It shouldn't need
to know how that graph was obtained.** A workspace can supply the graph
first. Vendored sources or a future package manager can supply one later.
The compiler and editor need the same package identities, source inputs,
direct dependencies and public modules. Neither needs an account, a registry
protocol or a version solver.

Keep identity separate from version, directory and import spelling. Moving a
checkout shouldn't change a type. Two independent definitions shouldn't become
one type just because both are called `Stack.Stack`. A name in a manifest
isn't proof of who published the source.

## What earns a place in a small implementation

- Let two libraries each have a private `Table`. Their consumer can use both
  with ordinary imports. Adding an export must not silently change what an
  existing import means. Keep test helpers out of production.
- Check all public modules without a `main`. Catch private types, effects and
  constraints leaking through inferred signatures. Navigate to the original
  files, including unsaved edits, and test the actual built program.
- Pursue local API comparison separately. A lost `Eq` can break an unchanged
  client. A changed constraint can need review. Neither a clean comparison
  nor a working lock proves behaviour. Give evidence, not automatic versions.

Try the manifest, scoped names and module selections on real libraries before
freezing their spelling. Start with one definition per package in a program.
Don't decide how to install multiple releases, or even require a lockfile,
to make a local import work.

## What stays here

The offline selector, TUF installation, acceptance journal and range survey
are **test-only**. Keep their counterexamples: an authentic release can still
be stale, rebuilding an old library with new dependencies can hide a break,
and [all four endpoints can pass](packages.md#checking-the-ends-misses-real-failures)
while a permitted combination fails. None is a production service or policy.

No implicit fetching, fallback to another source or trust settings supplied
by a checkout. Any future remote workflow must authenticate inputs from the
start and work entirely on private infrastructure. Leave distribution,
ownership, updates and release policy open until there is a need for them.

Take two independent findings back to `main` first, on separate branches:
[build output collisions](../test/modules.t/run.t) and [equality for opaque
values](packages.md#same-items-different-histories). Neither requires a
package manager or a decision about manifest syntax.
