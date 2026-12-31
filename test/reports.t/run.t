A difference late in a transcript should not print the whole transcript.
Keep field names, character (not UTF-16) offsets and the types of the parts.
The failure message is clipped between characters, outside its quotes.

  $ midnite test > report 2>&1
  [1]
  $ test "$(wc -c < report)" -lt 7000
  $ grep -E '^(difference at|expected:|actual:|left:|right:)' report
  difference at list index 9999 → field payload → Some argument 1
  expected: 'b'
  actual:   'a'
  difference at list index 10000
  expected: <end of list>
  actual:   10001
  difference at Pair argument 2 → character index 10000
  expected: …"🍎"
  actual:   …"🍐\t\n"
  difference at character index 10000
  expected: …"done"
  actual:   <end of string>
  expected: Some(<2 bytes: 00 FF>)
  actual:   Some(<2 bytes: 00 FE>)
  difference at list index 1 → byte index 40000
  expected: 0x62
  actual:   0x61
  difference at byte index 40000
  expected: <end of bytes>
  actual:   0x00
  expected: Trace.Tip
  actual:   Trace.Branch(…)
  difference at Pair argument 2
  expected: 4
  actual:   3
  difference at list index 0
  expected: -…0000000000000002
  actual:   -…0000000000000001
  expected: …0000000000000000 (larger)
  actual:   …0000000000000000 (smaller)
  expected: Some(-0.5)
  actual:   Some(1/3)
  difference at list index 1 → Some argument 1 → denominator
  expected: …0000000000000003
  actual:   …0000000000000001
  left:  <Trace.Token>
  right: <Trace.Token>
  difference at list index 9999 → field payload → Some argument 1
  left:  9007199254740993
  right: 9007199254740992
  left:  [NaN]
  right: [NaN]
  $ grep -Eq 'error: this test failed: "a{255}🌙"…$' report
  $ grep -E 'Hidden|private text' report
  [1]

An example's left operand can stop the example before the right crashes.
Ordinary Boolean expressions still short-circuit. A shared list containing
NaN is not equal to itself.

  $ grep 'stops the program' report
  src/Trace.nite:5:4: error: this example stops the program: assertion failed at src/Trace.nite:5:16: 1 == 0
  $ tail -4 report
  1 test passed
  14 tests failed
  1 documentation example passed
  4 documentation examples failed

The limit is for diagnostics, not values printed by a program.

  $ echo 'main = [String.repeat("x", ~times = 10000)]' > long.nite
  $ midnite run long.nite > printed
  $ test "$(wc -c < printed)" -eq 10005
  $ echo 'main = -10 ^ 10000 - 1' > long.nite
  $ midnite run long.nite > printed
  $ test "$(wc -c < printed)" -eq 10003
  $ grep -Eq '^-10+1$' printed
  $ echo 'main = String.to_rational("1e-10000")' > long.nite
  $ midnite run long.nite > printed
  $ test "$(wc -c < printed)" -eq 10009
  $ grep -Eq '^Some\(0\.0+1\)$' printed

Even an exit status of zero doesn't mean cases passed. Try no report, an
incomplete failure report, a duplicate index and a truncated last record.
Don't attribute a failure to a case until the entire report checks out.

  $ mkdir stub
  $ cat > stub/node <<'EOF'
  > #!/bin/sh
  > printf '%b' "$REPORT"
  > exit "${STATUS:-0}"
  > EOF
  $ chmod +x stub/node
  $ export PATH="$PWD/stub:$PATH"
  $ REPORT='batch\t0\n0\tpass\n\n' midnite test --exact TraceTest.ok
  1 test passed
  $ REPORT='' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ REPORT='batch\t0\n0\tfail\t"partial"\n\n' midnite test
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ REPORT='batch\t0\n0\tpass\n0\tpass\n\n' midnite test --filter TraceTest.s
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ REPORT='batch\t0\n0\tpass\n1\tpass\n\n' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ REPORT='batch\t0\n0\tpass' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]

Check the kind of result as well as the sequence of numbers. Only a Boolean
example can report a bare false, and a difference carries at most one path.

  $ REPORT='batch\t0\n0\tfalse\n\n' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ REPORT='batch\t0\n0\tdifferent\ta\tb\tc\td\n\n' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ REPORT='batch\t0\n0\tfalse\n1\tpass\n2\tpass\n3\tpass\n4\tpass\n\n' midnite test --examples
  midnite: incomplete or invalid report from the runner for the documentation examples
  [123]

Each batch has its own number and terminator. Repeating an earlier batch,
cutting the report short, adding output or exiting unsuccessfully cannot
turn into a pass for the last suite. Keep the first, complete result.

  $ mkdir test/Stream
  $ for name in One Two; do
  >   printf 'module Stream.%sTest exposing (ok)\nimport Test\nfun ok() : Test.Check<Unit> = Test.Pass\n' "$name" > "test/Stream/${name}Test.nite"
  > done
  $ first='batch\t0\n0\tpass\n\n'
  $ both="${first}batch\t1\n0\tpass\n\n"
  $ REPORT="$both" midnite test test/Stream --verbose
  PASS  Stream.OneTest  1 test
  PASS  Stream.TwoTest  1 test
  2 tests passed
  $ REPORT="$first" midnite test test/Stream --verbose
  PASS  Stream.OneTest  1 test
  midnite: incomplete or invalid report from the runner for Stream.TwoTest
  [123]
  $ REPORT="$first$first" midnite test test/Stream --verbose
  PASS  Stream.OneTest  1 test
  midnite: incomplete or invalid report from the runner for Stream.TwoTest
  [123]
  $ REPORT="${first}batch\t1\n0\tpass\n" midnite test test/Stream --verbose
  PASS  Stream.OneTest  1 test
  midnite: incomplete or invalid report from the runner for Stream.TwoTest
  [123]
  $ REPORT="${both}extra" midnite test test/Stream --verbose
  PASS  Stream.OneTest  1 test
  midnite: incomplete or invalid report from the runner for Stream.TwoTest
  [123]
  $ STATUS=7 REPORT="$both" midnite test test/Stream --verbose
  PASS  Stream.OneTest  1 test
  midnite: could not run Stream.TwoTest (exit code 7)
  [123]
