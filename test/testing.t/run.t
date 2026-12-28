A suite is an ordinary client with a checked interface. Two suites reach the
same examples. No test helper or fixture is an entry, and nothing runs main.

  $ mkdir test/fixtures
  $ echo 'not a module' > test/fixtures/BadTest.nite
  $ echo 'not a module' > test/Unused.nite
  $ midnite check test/./Timer/SpanTest.nite
  fun duration(text : String) : Option<Int>
  fun rejects_negative() : T.Check<Bool>
  fun one_second() : T.Check<Option<Int>>
  fun from_json() : T.Check<Result<Option<Int>, Decode.Error>>
  $ midnite test
  5 tests passed
  2 documentation examples passed
  $ midnite test ./ --verbose
  PASS  Integration.CommandTest  2 tests
  PASS  Timer.SpanTest  3 tests
  5 tests passed
  2 documentation examples passed
  $ midnite test --list
  Integration.CommandTest.before_deadline
  Integration.CommandTest.at_deadline
  Timer.SpanTest.one_second
  Timer.SpanTest.rejects_negative
  Timer.SpanTest.from_json
  $ midnite test test/.
  5 tests passed
  2 documentation examples passed
  $ midnite test test/Integration
  2 tests passed
  2 documentation examples passed
  $ (cd test/Timer && midnite test ../Integration --list)
  Integration.CommandTest.before_deadline
  Integration.CommandTest.at_deadline
  $ (cd test/Timer && midnite test SpanTest.nite)
  3 tests passed
  2 documentation examples passed
  $ midnite test test/Integration/CommandTest.nite --exact Integration.CommandTest.at_deadline
  1 test passed
  $ midnite test --filter deadline
  2 tests passed
  $ midnite test --filter Deadline
  midnite: no test name contains `Deadline`
  [123]
  $ midnite test --exact at_deadline
  midnite: there is no test named `at_deadline`; use --list to see full test names
  [123]

A production entry selects the companion suites of the modules it reaches,
not every suite that happens to import one of them. A project includes the
examples of modules which aren't reached from main.

  $ midnite test src/Main.nite
  3 tests passed
  2 documentation examples passed
  $ midnite test src/Timer/Span.nite --filter second
  1 test passed
  $ (cd src/Timer && midnite test Span.nite --filter second)
  1 test passed
  $ midnite test src/Main.nite --examples
  The 2 examples of src/Main.nite are `True`
  $ cat > src/Detached.nite <<'EOF'
  > ## ```
  > ## Detached.x == 1
  > ## ```
  > module Detached exposing (x)
  > x = 1
  > EOF
  $ midnite test .
  5 tests passed
  3 documentation examples passed

Explicitly run or build a test driver without staging the sources.

  $ printf 'import Support.Replay as Replay\nmain = Replay.finish(999)\n' > test/replay.nite
  $ midnite run test/replay.nite
  Pair(Cli.Success, ["skipped"])
  $ midnite build test/replay.nite
  midnite: a test client can import from two source trees; give the output a place of its own with -o
  [123]
  $ midnite build test/replay.nite -o out/replay.mjs
  Compiled test/replay.nite to out/replay.mjs
  $ node out/replay.mjs
  $ test -f out/Support/Replay.mjs && test -f out/Timer/Command.mjs

The suite compiles against the same public interface as any other client.
A production build sees no change even with invalid test files present.

  $ midnite build src/Main.nite -o before/Main.mjs
  Compiled src/Main.nite to before/Main.mjs
  $ cat > test/PrivateTest.nite <<'EOF'
  > module PrivateTest exposing (secret)
  > import Test
  > import Timer.Span as Span
  > fun secret() = Test.equal(Span.seconds(1), ~expected = None)
  > EOF
  $ midnite check test/PrivateTest.nite
  test/PrivateTest.nite:4:32: error: `Timer.Span` does not expose `seconds`
  
   4 | fun secret() = Test.equal(Span.seconds(1), ~expected = None)
     |                                ^^^^^^^
  
  hint: `seconds` is private to `Timer.Span`; to use it in another file, add it to the list in `module Timer.Span exposing (…)`
  
  midnite: could not compile test/PrivateTest.nite
  [123]
  $ midnite build src/Main.nite -o after/Main.mjs
  Compiled src/Main.nite to after/Main.mjs
  $ diff -r before after
  $ test ! -e after/midnite/Test.mjs && test ! -e after/Support
  $ midnite test --examples
  3 documentation examples passed
  $ rm test/PrivateTest.nite

A failure at a deadline, a runtime error and an explicit failure (even one
containing a fake report) don't prevent later checks. Opaque data stays
opaque in the report. Only the selected test functions are called.

  $ cat > test/ReportTest.nite <<'EOF'
  > module ReportTest exposing (deadline, crash, message, hidden, exact, ok)
  > import Cli
  > import Support.Replay as Replay
  > import Test
  > import Timer.Span as Span
  > fun deadline() =
  >   Test.equal(Replay.finish(1000), ~expected = Pair(Cli.Success, ["skipped"]))
  > fun crash() = Test.equal(1 div 0, ~expected = 0)
  > fun message() = Test.expect(False, ~message = "first\n4\tstopped\tlast")
  > fun hidden() = Test.equal(Span.parse("1"), ~expected = None)
  > fun exact() =
  >   let n = 9007199254740992 in
  >   Test.equal([Pair('a', n + 1)], ~expected = [Pair('b', n)])
  > fun ok() : Test.Check<Unit> = Test.Pass
  > EOF
  $ midnite test --exact ReportTest.ok
  1 test passed
  $ midnite test test/ReportTest.nite
  FAIL  ReportTest.deadline
  
  test/ReportTest.nite:7:3: error: the values differ
  
   7 |   Test.equal(Replay.finish(1000), ~expected = Pair(Cli.Success, ["skipped"]))
     |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  expected: Pair(Cli.Success, ["skipped"])
  actual:   Pair(Cli.Success, ["complete"])
  
  Run again:
    midnite test --exact ReportTest.deadline 'test/ReportTest.nite'
  
  FAIL  ReportTest.crash
  
  test/ReportTest.nite:8:15: error: this test stops the program: division by zero
  
   8 | fun crash() = Test.equal(1 div 0, ~expected = 0)
     |               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  Run again:
    midnite test --exact ReportTest.crash 'test/ReportTest.nite'
  
  FAIL  ReportTest.message
  
  test/ReportTest.nite:9:17: error: this test failed: "first\n4\tstopped\tlast"
  
   9 | fun message() = Test.expect(False, ~message = "first\n4\tstopped\tlast")
     |                 ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  Run again:
    midnite test --exact ReportTest.message 'test/ReportTest.nite'
  
  FAIL  ReportTest.hidden
  
  test/ReportTest.nite:10:16: error: the values differ
  
   10 | fun hidden() = Test.equal(Span.parse("1"), ~expected = None)
      |                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  expected: None
  actual:   Some(<Span.Span>)
  
  Run again:
    midnite test --exact ReportTest.hidden 'test/ReportTest.nite'
  
  FAIL  ReportTest.exact
  
  test/ReportTest.nite:13:3: error: the values differ
  
   13 |   Test.equal([Pair('a', n + 1)], ~expected = [Pair('b', n)])
      |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  expected: [Pair('b', 9007199254740992)]
  actual:   [Pair('a', 9007199254740993)]
  
  Run again:
    midnite test --exact ReportTest.exact 'test/ReportTest.nite'
  
  1 test passed
  5 tests failed
  2 documentation examples passed
  [1]

All selected modules are checked before any case runs. A suite is not a
script, and no unhandled effect is supplied by the runner.

  $ echo 'main = 42' > test/ZTest.nite
  $ midnite test
  test/ZTest.nite:1:1: error: a test suite needs a module header
  
   1 | main = 42
     | ^^^^^^^^^
  
  hint: start the file with `module ZTest exposing (…)` and list the tests to run
  
  midnite: could not compile test/ZTest.nite
  [123]
  $ cat > test/ZTest.nite <<'EOF'
  > module ZTest exposing (now)
  > import Clock
  > import Test
  > fun now() = Test.equal(Clock.now(), ~expected = 0)
  > EOF
  $ midnite test
  test/ZTest.nite:4:5: error: the test `now` needs `Clock.Read`
  
   4 | fun now() = Test.equal(Clock.now(), ~expected = 0)
     |     ^^^
  
  hint: a test must be pure; supply a handler for this group inside the test
  
  midnite: could not compile test/ZTest.nite
  [123]

A startup failure is not a failure of an individual test. Listing the suite
never evaluates even its initializers.

  $ cat > test/ZTest.nite <<'EOF'
  > module ZTest exposing (answer)
  > import Test
  > value = 1 div 0
  > fun answer() = Test.equal(value, ~expected = 1)
  > EOF
  $ midnite test test/ZTest.nite --list
  ZTest.answer
  $ midnite test test/ZTest.nite
  runtime error: division by zero
  midnite: could not run ZTest (exit code 1)
  [123]

A flat project doesn't need a manifest or a src directory.

  $ mkdir -p small/test
  $ printf 'module Reminder exposing (label, main)\nfun label(n) = Int.to_string(n) <> "s"\nmain = label(1)\n' > small/Reminder.nite
  $ cat > small/test/ReminderTest.nite <<'EOF'
  > module ReminderTest exposing (units)
  > import Reminder
  > import Test
  > fun units() = Test.equal(Reminder.label(42), ~expected = "42s")
  > EOF
  $ midnite test small
  1 test passed
  $ midnite test small/Reminder.nite
  1 test passed
  $ (cd small && midnite test test)
  1 test passed

A parent directory called src doesn't hide a project's own test directory.

  $ mkdir -p work/src
  $ mv small work/src/App
  $ printf 'module UnitsTest exposing (text)\nimport Reminder\nimport Test\nfun text() = Test.equal(Reminder.label(0), ~expected = "0s")\n' > work/src/App/test/UnitsTest.nite
  $ (cd work/src/App && midnite test)
  2 tests passed

A suite can compare its own fixture types. Its header controls what another
suite sees. Neither a type nor its constructors register as tests, and the
order of the tests still comes from the header.

  $ mkdir -p model/test
  $ cat > model/test/ModelTest.nite <<'EOF'
  > module ModelTest exposing (color, Item, Color(..), code)
  > import Test
  > type Item = Item(code : Int)
  > type Color = Red | Blue
  > fun code() = Test.equal(Item(code = 0), ~expected = Item(code = 1))
  > fun color() = Test.equal(Red, ~expected = Red)
  > implement Eq for Item = equal?
  > fun equal?(left, right) = left.code == right.code
  > EOF
  $ cat > model/test/ClientTest.nite <<'EOF'
  > module ClientTest exposing (opaque, visible)
  > import ModelTest as Model
  > import Test
  > fun opaque() = Model.code()
  > fun visible() = Test.equal(Model.Red, ~expected = Model.Blue)
  > EOF
  $ midnite test model --list
  ClientTest.opaque
  ClientTest.visible
  ModelTest.color
  ModelTest.code
  $ midnite test model --exact ModelTest.Color
  midnite: there is no test named `ModelTest.Color`; use --list to see full test names
  [123]
  $ midnite test model 2> details
  1 test passed
  3 tests failed
  [1]
  $ grep -E '^(FAIL|expected:|actual:)' details
  FAIL  ClientTest.opaque
  expected: <Model.Item>
  actual:   <Model.Item>
  FAIL  ClientTest.visible
  expected: Model.Blue
  actual:   Model.Red
  FAIL  ModelTest.code
  expected: Item(code = 1)
  actual:   Item(code = 0)

Show the numbers themselves, not private fields or two identical type
names. A difference late in a long denominator is still visible.

  $ mkdir -p exact/test
  $ cat > exact/test/NumberTest.nite <<'EOF'
  > module NumberTest exposing (decimal, fraction, long)
  > import Decimal as D exposing (Decimal)
  > import Rational as Q
  > import Test
  > fun decimal() : Test.Check<Result<Decimal, D.Error>> =
  >   Test.equal(D.from_string("-0.050"), ~expected = Ok(D.from_int(0)))
  > fun fraction() =
  >   Test.equal(Q.fraction(1, ~over = 3), ~expected = Q.fraction(2, ~over = 3))
  > fun long() =
  >   let prefix = "1/9" <> String.repeat("0", ~times = Q.max_digits - 2)
  >   in Test.equal(Q.from_string(prefix <> "1"), ~expected = Q.from_string(prefix <> "3"))
  > EOF
  $ midnite test exact 2> details
  0 tests passed
  3 tests failed
  [1]
  $ grep -E '^(FAIL|expected:|actual:|difference at)' details
  FAIL  NumberTest.decimal
  expected: Ok(0)
  actual:   Ok(-0.05)
  FAIL  NumberTest.fraction
  expected: Ok(2/3)
  actual:   Ok(1/3)
  FAIL  NumberTest.long
  difference at Ok argument 1 → character index 2048
  expected: …"3"
  actual:   …"1"
