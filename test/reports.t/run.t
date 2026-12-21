A difference late in a transcript should not print the whole transcript.
Keep field names, character (not UTF-16) offsets and the types of the parts.
The failure message is clipped between characters, outside its quotes.

  $ midnite test > report 2>&1
  [1]
  $ test "$(wc -c < report)" -lt 6000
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
  expected: Trace.Tip
  actual:   Trace.Branch(…)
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
  src/Trace.nite:5:4: error: this example stops the program: division by zero
  $ tail -4 report
  1 test passed
  6 tests failed
  1 documentation example passed
  4 documentation examples failed

The limit is for diagnostics, not values printed by a program.

  $ echo 'main = [String.repeat("x", ~times = 10000)]' > long.nite
  $ midnite run long.nite > printed
  $ test "$(wc -c < printed)" -eq 10005

Even an exit status of zero doesn't mean cases passed. Try no report, an
incomplete failure report, a duplicate index and a truncated last record.
Don't attribute a failure to a case until the entire report checks out.

  $ mkdir stub
  $ cat > stub/node <<'EOF'
  > #!/bin/sh
  > printf '%b' "$REPORT"
  > EOF
  $ chmod +x stub/node
  $ PATH="$PWD/stub:$PATH" REPORT='' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ PATH="$PWD/stub:$PATH" REPORT='0\tfail\t"partial"\n' midnite test
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ PATH="$PWD/stub:$PATH" REPORT='0\tpass\n0\tpass\n' midnite test --filter TraceTest.s
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ PATH="$PWD/stub:$PATH" REPORT='0\tpass\n1\tpass\n' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ PATH="$PWD/stub:$PATH" REPORT='0\tpass' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]

Check the kind of result as well as the sequence of numbers. Only a Boolean
example can report a bare false, and a difference carries at most one path.

  $ PATH="$PWD/stub:$PATH" REPORT='0\tfalse\n' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ PATH="$PWD/stub:$PATH" REPORT='0\tdifferent\ta\tb\tc\td\n' midnite test --exact TraceTest.ok
  midnite: incomplete or invalid report from the runner for TraceTest
  [123]
  $ PATH="$PWD/stub:$PATH" REPORT='0\tfalse\n1\tpass\n2\tpass\n3\tpass\n4\tpass\n' midnite test --examples
  midnite: incomplete or invalid report from the runner for the documentation examples
  [123]
