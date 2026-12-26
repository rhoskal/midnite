Check the original sources before modifying anything for the experiments.

  $ midnite fmt --check arguments encoding example stack queue queue-list
  $ midnite lint arguments encoding example stack queue queue-list

The control: copy a library and its test helpers into one project. Neither
package has a duplicate module name, but a private module of encoding breaks
an import alias inside check.

  $ mkdir -p flat/src flat/test/Support
  $ cp encoding/src/*.nite flat/src/
  $ cp encoding/test/HexTest.nite flat/test/
  $ cp ../Support/Fuzz.nite ../Support/Table.nite flat/test/Support/
  $ midnite test flat
  flat/test/Support/Fuzz.nite:9:25: error: `Table` is the name of a module of this program
  
   9 | import Support.Table as Table
     |                         ^^^^^
  
  flat/src/Table.nite:1:8:
   1 | module Table exposing
     |        ^^^^^ module declared here
  
  hint: choose another name after `as`, even if this file does not import that module
  
  midnite: could not compile flat/test/HexTest.nite
  [123]

In isolation Fuzz works, but exposing it without Support.Table would leave
clients unable to import the module defining part of the inferred result.
The client below didn't import, or even name, Support.Table.

  $ cat > flat/test/client.nite <<'EOF'
  > import Support.Fuzz as Fuzz
  > import Test
  > fun zero(n) = Test.equal(n, ~expected = 0)
  > main = Fuzz.check(Fuzz.int, zero, ~seed = 1, ~count = 1)
  > EOF
  $ midnite check flat/test/client.nite
  fun zero(n : Int) : Test.Check<Int>
  main : Test.Check<Support.Table.Row<Int, Int>>

The package boundary is stricter. The same helpers from the control cannot
publish Fuzz while hiding Table, even if nobody yet calls Fuzz.check.

  $ printf '[package]\nname = "midnite/check"\nexposes = ["Support.Fuzz"]\n' > flat/test/midnite.toml
  $ midnite package check flat/test
  $TESTCASE_ROOT/flat/test/Support/Fuzz.nite:29:5: error: `Support.Fuzz.check` is public, but its signature mentions the type `Support.Table.Row` from an internal module
  
   29 | fun check(
      |     ^^^^^
  
  hint: add `Support.Table` to `exposes` in `midnite.toml` for `midnite/check` or change the public signature
  
  midnite: could not check package in flat/test
  [123]

A project directory called test is still a package when opened at a module.
The same signature must fail without going through package check.

  $ midnite check flat/test/Support/Fuzz.nite 2> leak
  [123]
  $ grep 'error:' leak
  flat/test/Support/Fuzz.nite:29:5: error: `Support.Fuzz.check` is public, but its signature mentions the type `Support.Table.Row` from an internal module

Use the actual source trees, with no staging, copies or changes to names.
Only run the suites of the package being tested.

  $ midnite package check ..
  Checked midnite/check: Support.Fuzz, Support.Table
  $ (cd arguments && midnite package check)
  Checked midnite/arguments: Arguments
  $ midnite package check encoding
  Checked community/encoding: Hex
  $ midnite package check example
  Checked midnite/example: Main
  $ midnite test ../Support --verbose
  PASS  Support.FuzzTest  8 tests
  PASS  Support.TableTest  4 tests
  12 tests passed
  $ midnite test encoding --verbose
  PASS  HexTest  2 tests
  2 tests passed
  $ (cd arguments && midnite check test/ArgumentsTest.nite)
  fun commands() : Test.Check<Cases.Row<List<String>, Result<Int, Arguments.Error>>>
  $ midnite test arguments --verbose
  PASS  ArgumentsTest  1 test
  1 test passed
  $ midnite test example --verbose
  PASS  CommandTest  1 test
  1 test passed

A value outside the TOML parser's numeric range is a manifest error, not an
internal compiler error. A missing export points to its selection too.

  $ mkdir broken
  $ printf '[package]\nname = "shop/broken"\nexposes = ["Missing"]\nz = 99999999999999999999999\n' > broken/midnite.toml
  $ midnite package check broken
  $TESTCASE_ROOT/broken/midnite.toml:4:5: error: invalid `midnite.toml`: 99999999999999999999999 is not an integer within the supported range
  
   4 | z = 99999999999999999999999
     |     ^^^^^^^^^^^^^^^^^^^^^^^
  
  midnite: could not check package in broken
  [123]
  $ printf '[package]\nname = "shop/broken"\nexposes = ["Missing"]\n' > broken/midnite.toml
  $ midnite package check broken
  $TESTCASE_ROOT/broken/midnite.toml:3:12: error: there is no module named `Missing`
  
   3 | exposes = ["Missing"]
     |            ^^^^^^^^^
  
  hint: add `$TESTCASE_ROOT/broken/Missing.nite` or remove `Missing` from `exposes` in `midnite.toml`
  
  midnite: could not check package in broken
  [123]

Checking a package neither runs initialisers nor requires test dependencies.

  $ mkdir cold
  $ cat > cold/midnite.toml <<'EOF'
  > [package]
  > name = "local/cold"
  > exposes = ["Cold"]
  > [test-dependencies]
  > "private/unavailable" = { modules = ["Cases"] }
  > EOF
  $ printf 'module Cold exposing (value)\nvalue = 1 div 0\n' > cold/Cold.nite
  $ midnite package check cold
  Checked local/cold: Cold

A test can't lend its dependencies to the application, even when it has
already loaded the very same module.

  $ printf 'module Hidden exposing (n)\nimport Support.Table\nn = 1\n' > arguments/src/Hidden.nite
  $ printf 'import Support.Table\nimport Hidden\nmain = Hidden.n\n' > arguments/test/client.nite
  $ midnite check arguments/test/client.nite
  $TESTCASE_ROOT/arguments/src/Hidden.nite:2:8: error: there is no module named `Support.Table`
  
   2 | import Support.Table
     |        ^^^^^^^^^^^^^
  
  hint: `Support.Table` is a test dependency; use it under `test/` or select it in `[dependencies]` in `midnite.toml`
  
  midnite: could not compile arguments/test/client.nite
  [123]

The two implementations of Table.lookup have incompatible signatures. The
build needs both, but neither the check package nor the libraries' tests.

  $ entry=example/src/Main.nite
  $ midnite run "$entry" -- encode 'λ 🙂'
  cebb20f09f9982
  $ midnite run "$entry" -- decode CEBB20F09F9982
  λ 🙂
  $ midnite run "$entry" -- decode ff
  Not UTF-8 text.
  [1]
  $ midnite build "$entry" -o out/cli.mjs
  Compiled example/src/Main.nite to out/cli.mjs
  $ find out -type f ! -path 'out/midnite/*' | LC_ALL=C sort
  out/cli.mjs
  out/midnite-packages/local/community/encoding/Hex.mjs
  out/midnite-packages/local/community/encoding/Table.mjs
  out/midnite-packages/local/midnite/arguments/Arguments.mjs
  out/midnite-packages/local/midnite/arguments/Table.mjs

A package's reference omits dependencies and internal helpers. Table is
internal to encoding, even though Hex imports it.

  $ midnite docs "$entry" --format markdown -o app-docs
  Documented example/src/Main.nite in app-docs
  $ ls app-docs | LC_ALL=C sort
  Main.md
  index.md
  $ midnite docs encoding/src/Hex.nite --format markdown -o reference
  Documented encoding/src/Hex.nite in reference
  $ ls reference | LC_ALL=C sort
  Hex.md
  index.md

An upgrade can break a client even when the generated reference is identical.
Both versions keep the constructor private and accept the same integers.

  $ mkdir old new
  $ printf '[package]\nname = "garden/filters"\nexposes = ["Filter"]\n' > old/midnite.toml
  $ cp old/midnite.toml new/
  $ cat > old/Filter.nite <<'EOF'
  > module Filter exposing (Filter, at_least, accepts?)
  > type Filter = Filter(Int)
  > fun at_least(minimum : Int) = Filter(minimum)
  > fun accepts?(filter, n) = let Filter(minimum) = filter in n >= minimum
  > EOF
  $ cat > new/Filter.nite <<'EOF'
  > module Filter exposing (Filter, at_least, accepts?)
  > type Filter = Filter((Int) -> Bool)
  > fun at_least(minimum : Int) = Filter(fn (n) -> n >= minimum)
  > fun accepts?(filter, n) = let Filter(predicate) = filter in predicate(n)
  > EOF
  $ midnite docs old/Filter.nite --format markdown -o old/docs
  Documented old/Filter.nite in old/docs
  $ midnite docs new/Filter.nite --format markdown -o new/docs
  Documented new/Filter.nite in new/docs
  $ diff -r old/docs new/docs
  $ midnite package diff old new
  garden/filters: major change
    breaking: `Filter.Filter` lost `Eq`; clients can no longer use `==`
  $ cat > old/client.nite <<'EOF'
  > import Filter
  > main = Filter.at_least(5) == Filter.at_least(5)
  > EOF
  $ cp old/client.nite new/
  $ midnite check old/client.nite
  main : Bool
  $ midnite check new/client.nite
  new/client.nite:2:8: error: `==` can't compare values of type `Filter.Filter`
  
   2 | main = Filter.at_least(5) == Filter.at_least(5)
     |        ^^^^^^^^^^^^^^^^^^
  
  hint: `Filter.Filter` can hold a function, and functions don't support equality
  
  midnite: could not compile new/client.nite
  [123]
