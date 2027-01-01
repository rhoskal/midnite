Two suites and two batches of examples can share a Node process. The
suites cannot share a checking environment: each uses the other module's
name as an alias. The launcher gets no channel for host requests.

  $ mkdir src test bin
  $ for name in East West; do
  >   printf '## ```\n## %s.value == "%s"\n## ```\nmodule %s exposing (value)\nvalue = "%s"\n' "$name" "$name" "$name" "$name" > "src/$name.nite"
  > done
  $ cat > test/FirstTest.nite <<'EOF'
  > module FirstTest exposing (one)
  > import East as West
  > import Test
  > fun one() = Test.equal(West.value, ~expected = "East")
  > EOF
  $ cat > test/LastTest.nite <<'EOF'
  > module LastTest exposing (two)
  > import West as East
  > import Test
  > fun two() = Test.equal(East.value, ~expected = "West")
  > EOF
  $ cat > bin/node <<'EOF'
  > #!/bin/sh
  > echo "$3" >> launches
  > exec "$REAL_NODE" "$@"
  > EOF
  $ chmod +x bin/node
  $ cat > workers.cjs <<'EOF'
  > const { isMainThread } = require('node:worker_threads');
  > if (!isMainThread) require('node:fs').appendFileSync('workers', 'worker\n');
  > EOF
  $ REAL_NODE=$(command -v node)
  $ export REAL_NODE
  $ PATH="$PWD/bin:$PATH" midnite test --list
  FirstTest.one
  LastTest.two
  $ test ! -e launches
  $ PATH="$PWD/bin:$PATH" NODE_OPTIONS=--require=./workers.cjs midnite test --verbose
  PASS  FirstTest  1 test
  PASS  LastTest  1 test
  2 tests passed
  2 documentation examples passed
  $ cat launches workers
  -1
  worker

The previous suite finishes before the next module initialises. A failed
initialiser is not a test failure. Don't run any later suite or examples.

  $ cat > test/HaltTest.nite <<'EOF'
  > module HaltTest exposing (answer)
  > import Test
  > value = 1 div 0
  > fun answer() = Test.equal(value, ~expected = 0)
  > EOF
  $ midnite test --verbose
  PASS  FirstTest  1 test
  runtime error: division by zero
  midnite: could not run HaltTest (exit code 1)
  [123]

Even if the previous report fills a pipe, the launcher's error doesn't
land in the middle of the earlier suite's diagnostics.

  $ node -e '
  > const names = Array.from({length: 100}, (_, i) => `check${i}`);
  > console.log(`module BulkTest exposing (${names.join(", ")})`);
  > console.log(`import Test`);
  > console.log(`message = String.repeat("🌙", ~times = 256)`);
  > for (const name of names) console.log(`fun ${name}() = Test.expect(False, ~message = message)`);
  > ' > test/BulkTest.nite
  $ midnite test --verbose > bulk 2>&1
  [123]
  $ test "$(wc -c < bulk)" -gt 100000
  $ tail -4 bulk
  FAIL  BulkTest  100 tests
  PASS  FirstTest  1 test
  runtime error: division by zero
  midnite: could not run HaltTest (exit code 1)
  $ rm test/BulkTest.nite test/HaltTest.nite

A completed report must be visible even if the next suite never returns.
Interrupt just the command, then try closing the pipe instead. Neither
should leave the looping process or its temporary files behind.

  $ cat > test/IdleTest.nite <<'EOF'
  > module IdleTest exposing (wait)
  > import Test
  > fun loop() : Bool = loop()
  > fun wait() = Test.expect(loop(), ~message = "unreachable")
  > EOF
  $ node interrupt.mjs
  $ rm test/IdleTest.nite

Cross a process boundary. A stopped test doesn't prevent the rest from
running. Suite order, test counts and exit status span the whole run.

  $ mkdir test/Many
  $ n=0
  $ while [ "$n" -lt 20 ]; do
  >   name=$(printf 'Case%02dTest' "$n")
  >   printf 'module Many.%s exposing (check)\nimport Test\nfun check() = Test.equal(1 div %s, ~expected = 0)\n' "$name" "$n" > "test/Many/$name.nite"
  >   n=$((n+1))
  > done
  $ rm launches
  $ PATH="$PWD/bin:$PATH" midnite test test/Many --verbose > result 2>&1
  [1]
  $ grep -E '^(FAIL|PASS  Many.Case19Test|[0-9]+ tests)' result
  FAIL  Many.Case00Test.check
  FAIL  Many.Case00Test  1 test
  FAIL  Many.Case01Test.check
  FAIL  Many.Case01Test  1 test
  PASS  Many.Case19Test  1 test
  18 tests passed
  2 tests failed
  $ test "$(wc -l < launches)" -eq 2

A shared source can allocate a large top-level fixture in every suite.
Free the module cache by starting a fresh worker, not a new process.
Numbering and reports continue where the previous worker left off.

  $ mkdir test/Large
  $ printf 'module Numbers exposing (all)\nall = List.range(~from = 1, ~through = 400000)\n' > src/Numbers.nite
  $ for name in One Two Three; do
  >   printf 'module Large.%sTest exposing (last)\nimport Numbers\nimport Test\nfun last() = Test.equal(List.last(Numbers.all), ~expected = Some(400000))\n' "$name" > "test/Large/${name}Test.nite"
  > done
  $ rm launches workers
  $ PATH="$PWD/bin:$PATH" NODE_OPTIONS=--require=./workers.cjs midnite test test/Large --verbose
  PASS  Large.OneTest  1 test
  PASS  Large.ThreeTest  1 test
  PASS  Large.TwoTest  1 test
  3 tests passed
  $ test "$(wc -l < launches)" -eq 1
  $ test "$(wc -l < workers)" -gt 1

Check output names for *all* entries before starting even the first group.
Here the very last suite would have two files named midnite/Option.mjs on
a filesystem that ignores case. Listing needs only the checked names, so
it still succeeds.

  $ mkdir src/Midnite
  $ printf 'module Midnite.Option exposing (value)\nvalue = 1\n' > src/Midnite/Option.nite
  $ cat > test/ZTest.nite <<'EOF'
  > module ZTest exposing (one)
  > import Midnite.Option as Choice
  > import Test
  > fun one() = Test.equal(Some(Choice.value), ~expected = Some(1))
  > EOF
  $ rm launches
  $ PATH="$PWD/bin:$PATH" midnite test --list --exact ZTest.one
  ZTest.one
  $ PATH="$PWD/bin:$PATH" midnite test
  midnite: midnite/Option.mjs and Midnite/Option.mjs would be one file where a file system ignores case; give the module `Midnite.Option` another name
  [123]
  $ test ! -e launches
