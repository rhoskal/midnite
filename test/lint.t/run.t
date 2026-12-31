Imports are checked, not linted. No execution, even with a failing main,
unformatted source and no Node.js. A clean file has no output.

  $ compiler=$(command -v midnite)
  $ mkdir -p src/Numbers src/.Hidden src/Fixtures.t src/generated test/Support ignored
  $ for f in src/.Hidden/bad src/.bad src/Fixtures.t/bad src/generated/bad ignored/bad bad; do printf 'main=' >"$f.nite"; done
  $ ln -s ../ignored src/Linked
  $ printf '%s\n' 'module Numbers.Parity exposing (even)' '' \
  >   'fun even(n, extra) =' '    n mod 2 == 0' >src/Numbers/Parity.nite
  $ printf 'import Numbers.Parity as P\nmain=P.even(2,let assert False in 1)' >src/main.nite
  $ PATH=/nowhere "$compiler" lint src/main.nite
  $ test ! -e src/main.mjs
  $ cp src/Numbers/Parity.nite original
  $ midnite lint src/Numbers/Parity.nite 2>err
  [1]
  $ grep . err
  src/Numbers/Parity.nite:3:5: lint[predicate-suffix]: `even` returns a Bool, but its name doesn't end in `?`
   3 | fun even(n, extra) =
     |     ^^^^
  hint: rename `even` to `even?` and update its uses
  src/Numbers/Parity.nite:3:13: lint[unused-parameter]: `even` doesn't use its parameter `extra`
   3 | fun even(n, extra) =
     |             ^^^^^
  hint: use `extra` in the body, or write `_` if the argument is intentionally ignored
  $ cmp original src/Numbers/Parity.nite

Project discovery includes test helpers. Overlapping paths and argument
order do not change the report. A test client can see src/.

  $ cat >test/Support/Example.nite <<'EOF'
  > module Support.Example exposing (answer)
  > import Numbers.Parity as P
  > answer = (fn (ignore) -> P.even(2, 0))(1)
  > EOF
  $ PATH=/nowhere "$compiler" lint >out 2>err
  [1]
  $ test ! -s out
  $ grep 'lint\[' err
  src/Numbers/Parity.nite:3:5: lint[predicate-suffix]: `even` returns a Bool, but its name doesn't end in `?`
  src/Numbers/Parity.nite:3:13: lint[unused-parameter]: `even` doesn't use its parameter `extra`
  test/Support/Example.nite:3:15: lint[unused-parameter]: this `fn` doesn't use its parameter `ignore`
  $ midnite lint test src/Numbers src . ./src/main.nite test/Support >out 2>again
  [1]
  $ test ! -s out
  $ cmp err again
  $ (cd test/Support && midnite lint >out 2>err)
  [1]
  $ grep -o 'Example.nite:.*' test/Support/err
  Example.nite:3:15: lint[unused-parameter]: this `fn` doesn't use its parameter `ignore`

An ignored named argument is a compiler error, not a lint. Print the
shared error once, alongside findings in independent entries. An error
in an unselected import still prevents checking the selected file.

  $ printf 'module Numbers.Parity exposing (even)\nfun even(n, ~extra) = n mod 2 == 0\n' >src/Numbers/Parity.nite
  $ midnite check src/Numbers/Parity.nite 2>err
  [123]
  $ grep . err
  src/Numbers/Parity.nite:2:14: error: `even` requires a named argument `~extra` but never uses it
   2 | fun even(n, ~extra) = n mod 2 == 0
     |              ^^^^^
  hint: use `extra` in the body, or remove `~extra` from `even` and its calls
  midnite: could not compile src/Numbers/Parity.nite
  $ printf 'main = (fn (n) -> 1)(0)' >src/independent.nite
  $ midnite lint >out 2>err
  [123]
  $ test ! -s out
  $ grep -E 'error:|lint\[|^midnite:' err
  src/Numbers/Parity.nite:2:14: error: `even` requires a named argument `~extra` but never uses it
  src/independent.nite:1:13: lint[unused-parameter]: this `fn` doesn't use its parameter `n`
  midnite: could not lint all selected sources
  $ midnite lint src/main.nite 2>err
  [123]
  $ grep '2 |' err
   2 | fun even(n, ~extra) = n mod 2 == 0

Selection failures don't discard other files. A directory without src/
selects its own scripts, including read-only ones.

  $ mkdir empty scripts
  $ printf 'fun even?(n)=n mod 2==0\nmain=even?(2)' >scripts/clean.nite
  $ chmod 444 scripts/clean.nite
  $ midnite lint scripts
  $ midnite lint empty src/independent.nite 2>err
  [123]
  $ grep -E 'no .nite|lint\[' err
  empty: no .nite source files found
  src/independent.nite:1:13: lint[unused-parameter]: this `fn` doesn't use its parameter `n`
  $ midnite lint src/Linked/bad.nite 2>err
  [123]
  $ grep 'symbolic link' err
  src/Linked/bad.nite: symbolic link; name the physical source instead
  $ midnite lint --stdin >/dev/null 2>&1
  [124]
