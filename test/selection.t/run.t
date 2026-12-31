The source reaches two companions. One is still being written: even its
imports don't work. A full run or list must notice, but neither picking a
test by name nor listing a matching subset needs those imports.

  $ mkdir -p src/Scale test/Scale
  $ echo 'module Scale.Values exposing (one) one = 1' > src/Scale/Values.nite
  $ printf 'module Main exposing (main)\nimport Scale.Values as V\nmain = V.one\n' > src/Main.nite
  $ cat > test/Scale/ValuesTest.nite <<'EOF'
  > ## The public values.
  > module Scale.ValuesTest
  >   exposing
  >   ( second
  >   , first
  >   )
  > import Scale.Values as V
  > import Test
  > fun first() = Test.equal(V.one, ~expected = 1)
  > fun second() = Test.equal(V.one + 1, ~expected = 2)
  > EOF
  $ cat > test/MainTest.nite <<'EOF'
  > # First is a type, not a test. The helper first isn't listed either.
  > module MainTest exposing (First(..), unfinished)
  > import Missing
  > import Test
  > type First = First
  > fun first(n) = n
  > fun unfinished() = Test.equal(Missing.one, ~expected = first(1))
  > EOF
  $ midnite test --exact Scale.ValuesTest.first
  1 test passed
  $ midnite test --filter first
  1 test passed
  $ midnite test --list --filter ValuesTest
  Scale.ValuesTest.second
  Scale.ValuesTest.first
  $ midnite test --list --filter esTest.f
  Scale.ValuesTest.first
  $ midnite test --exact Scale.ValuesTest.second --list
  Scale.ValuesTest.second
  $ midnite test --filter First
  midnite: no test name contains `First`
  [123]
  $ midnite test --list --filter first --exact Scale.ValuesTest.first
  midnite: use either --filter or --exact, not both
  [123]
  $ midnite test --list --examples
  midnite: --filter, --exact and --list select named tests, not documentation examples
  [123]
  $ midnite test --list > names 2> problem
  [123]
  $ test ! -s names
  $ head -1 problem
  test/MainTest.nite:3:8: error: there is no module named `Missing`
  $ midnite test --verbose > results 2> problem
  [123]
  $ test ! -s results
  $ head -1 problem
  test/MainTest.nite:3:8: error: there is no module named `Missing`

The root for resolving a qualified name doesn't move with the selection.
An exact name cannot bring a suite outside a subtree or a source file's
companion set into the run.

  $ midnite test test/Scale --exact Scale.ValuesTest.first
  1 test passed
  $ (cd test/Scale && midnite test --exact Scale.ValuesTest.first --list)
  Scale.ValuesTest.first
  $ midnite test src/Main.nite --exact Scale.ValuesTest.first
  1 test passed
  $ midnite test src/Main.nite --filter first
  1 test passed
  $ midnite test src --list --filter first
  Scale.ValuesTest.first
  $ (cd src/Scale && midnite test Values.nite --exact Scale.ValuesTest.first)
  1 test passed
  $ midnite test test/Scale --exact MainTest.unfinished
  midnite: there is no test named `MainTest.unfinished`; use --list to see full test names
  [123]
  $ midnite test src/Scale/Values.nite --exact MainTest.unfinished
  midnite: there is no test named `MainTest.unfinished`; use --list to see full test names
  [123]
  $ midnite test --exact scale.ValuesTest.first
  midnite: there is no test named `scale.ValuesTest.first`; use --list to see full test names
  [123]
  $ midnite test --exact Scale/ValuesTest.first
  midnite: there is no test named `Scale/ValuesTest.first`; use --list to see full test names
  [123]

Even where the file system accepts SCALE for Scale, the module name has
only the spelling of the directory on disk.

  $ printf 'module Scale.OtherTest exposing (later)\nimport Missing\n' > test/Scale/OtherTest.nite
  $ subtree=test/Scale; if test -d test/SCALE; then subtree=test/SCALE; fi
  $ midnite test "$subtree" --exact Scale.ValuesTest.first --list
  Scale.ValuesTest.first
  $ midnite test "$subtree" --filter first --list
  Scale.ValuesTest.first
  $ midnite test "$subtree" --exact SCALE.OtherTest.later
  midnite: there is no test named `SCALE.OtherTest.later`; use --list to see full test names
  [123]
  $ rm test/Scale/OtherTest.nite

A companion has to match the spelling of the source module on every system.

  $ echo 'module Shape exposing (area) area = 1' > src/Shape.nite
  $ printf 'module SHAPETest exposing (area)\nimport Test\nfun area() = Test.equal(1, ~expected = 1)\n' > test/SHAPETest.nite
  $ midnite test --list --exact SHAPETest.area
  SHAPETest.area
  $ midnite test src/Shape.nite
  src/Shape.nite has no examples to run
  $ midnite test src/Shape.nite --filter area
  midnite: no test name contains `area`
  [123]
  $ midnite test src/Shape.nite --exact SHAPETest.area
  midnite: there is no test named `SHAPETest.area`; use --list to see full test names
  [123]

Explicit files and transitive imports are checked even if their own tests
do not match. The diagnostic still points at the source of the problem.

  $ midnite test test/MainTest.nite --filter first 2> problem
  [123]
  $ head -1 problem
  test/MainTest.nite:3:8: error: there is no module named `Missing`
  $ midnite test test/MainTest.nite --exact Scale.ValuesTest.first 2> problem
  [123]
  $ head -1 problem
  test/MainTest.nite:3:8: error: there is no module named `Missing`
  $ printf 'module LinkTest exposing (through_import)\nimport MainTest\nfun through_import() = MainTest.unfinished()\n' > test/LinkTest.nite
  $ midnite test --exact LinkTest.through_import 2> problem
  [123]
  $ head -1 problem
  test/MainTest.nite:3:8: error: there is no module named `Missing`
  $ midnite test --filter through_import --list 2> problem
  [123]
  $ tail -1 problem
  midnite: could not compile test/LinkTest.nite
  $ rm test/LinkTest.nite test/MainTest.nite

A substring needs the actual header, not a scan of the text or a parse of
the declarations. A broken or misplaced header can't safely rule out a
match. An exact name needs no other suite's header at all.

  $ printf 'module BadTest exposing (later)\nfun later(\n' > test/BadTest.nite
  $ midnite test --filter first
  1 test passed
  $ midnite test --filter later --list 2> problem
  [123]
  $ tail -1 problem
  midnite: could not compile test/BadTest.nite
  $ echo 'main = 42' > test/BadTest.nite
  $ midnite test --list --filter first 2> problem
  [123]
  $ head -1 problem
  test/BadTest.nite:1:1: error: a test suite needs a module header
  $ echo 'module BadTest exposing (' > test/BadTest.nite
  $ midnite test --filter first 2> problem
  [123]
  $ tail -1 problem
  midnite: could not compile test/BadTest.nite
  $ midnite test --exact Scale.ValuesTest.first
  1 test passed
  $ echo 'module OtherTest exposing (later) later = 1' > test/BadTest.nite
  $ midnite test --filter first 2> problem
  [123]
  $ head -1 problem
  test/BadTest.nite:1:8: error: this header names the module `OtherTest`, but the file is `BadTest.nite`
  $ rm test/BadTest.nite

Every selected suite is checked in full before any output or execution,
including the other tests in the same file. Only matching functions run.

  $ cat > test/ZTest.nite <<'EOF'
  > module ZTest exposing (first, later)
  > import Test
  > fun first() = Test.equal(1, ~expected = 1)
  > fun later() = False
  > EOF
  $ midnite test --filter first --list > names 2> problem
  [123]
  $ test ! -s names
  $ head -1 problem
  test/ZTest.nite:4:15: error: a test must return a `Test.Check`, but `later` returns `Bool`
  $ midnite test --filter first --verbose > results 2> problem
  [123]
  $ test ! -s results
  $ midnite test --exact ZTest.first 2> problem
  [123]
  $ head -1 problem
  test/ZTest.nite:4:15: error: a test must return a `Test.Check`, but `later` returns `Bool`
  $ head -3 test/ZTest.nite > fixed
  $ echo 'fun later() = let assert False in Test.equal(1, ~expected = 0)' >> fixed
  $ mv fixed test/ZTest.nite
  $ midnite test --filter first --list
  Scale.ValuesTest.first
  ZTest.first
  $ midnite test --filter first --verbose
  PASS  Scale.ValuesTest  1 test
  PASS  ZTest  1 test
  2 tests passed

An exact selection follows the same discovery rules for links as an ordinary
run. It needn't even inspect an unrelated broken link.

  $ mkdir elsewhere
  $ printf 'module Alias.OutsideTest exposing (check)\nimport Test\nfun check() = Test.equal(1, ~expected = 1)\n' > elsewhere/OutsideTest.nite
  $ ln -s ../elsewhere test/Alias
  $ midnite test --exact Alias.OutsideTest.check
  midnite: there is no test named `Alias.OutsideTest.check`; use --list to see full test names
  [123]
  $ mkdir src/Alias
  $ echo 'module Alias.Outside exposing (x) x = 1' > src/Alias/Outside.nite
  $ midnite test src/Alias/Outside.nite --exact Alias.OutsideTest.check
  midnite: there is no test named `Alias.OutsideTest.check`; use --list to see full test names
  [123]
  $ mv test/ZTest.nite elsewhere/
  $ ln -s ../elsewhere/ZTest.nite test/ZTest.nite
  $ ln -s nowhere test/AbsentTest.nite
  $ midnite test --exact ZTest.first
  1 test passed
  $ echo 'module Z exposing (x) x = 1' > src/Z.nite
  $ midnite test src/Z.nite --list
  ZTest.first
  ZTest.later
