Format a buffer without a project, compiler dependencies or Node. This is a
parse, not a check: the imported module doesn't exist.

  $ compiler=$(command -v midnite)
  $ printf 'import Missing\nfun twice(x)=x+x' | PATH=/nowhere "$compiler" fmt --stdin >out
  $ printf 'import Missing\n\n\nfun twice(x) =\n    x + x\n' | cmp - out
  $ printf 'x = 1 y =' | midnite fmt --stdin >out 2>err
  [123]
  $ test ! -s out
  $ grep -o '<stdin>:1:10: error:.*' err
  <stdin>:1:10: error: expected an expression, but found the end of the file
  $ printf '# \377\n' | midnite fmt --stdin >out 2>err
  [123]
  $ test ! -s out
  $ grep -a -o 'source is not valid UTF-8' err
  source is not valid UTF-8
  $ midnite fmt --check --stdout A.nite >/dev/null 2>&1
  [124]
  $ midnite fmt --stdin A.nite >/dev/null 2>&1
  [124]
  $ midnite fmt --stdout >/dev/null 2>&1
  [124]
  $ midnite fmt --stdout A.nite B.nite >/dev/null 2>&1
  [124]

Project selection is narrow, deterministic, and independent of the shell.
A preview or a check never changes a file. Overlapping inputs are processed
once. Do not descend into linked directories, fixtures or hidden subtrees.

  $ mkdir -p src/Geometry src/.Hidden src/Fixture.t src/generated test/Support ignored
  $ printf 'main=1' >src/main.nite
  $ printf 'fun area(x)=x*x' >src/Geometry/Area.nite
  $ printf 'a=1' >test/Support/Fixture.nite
  $ for f in src/.Hidden/bad src/.bad src/Fixture.t/bad src/generated/bad ignored/bad bad; do printf 'main=' >"$f.nite"; done
  $ ln -s ../ignored src/Linked
  $ PATH=/nowhere "$compiler" fmt --check
  src/Geometry/Area.nite
  src/main.nite
  test/Support/Fixture.nite
  [1]
  $ midnite fmt --stdout src/Geometry/Area.nite >preview
  $ midnite fmt --stdin <src/Geometry/Area.nite >buffer
  $ diff -u preview buffer
  $ printf 'fun area(x)=x*x' | cmp - src/Geometry/Area.nite
  $ midnite fmt test src/Geometry src src/main.nite src
  Formatted src/Geometry/Area.nite
  Formatted src/main.nite
  Formatted test/Support/Fixture.nite
  $ cmp preview src/Geometry/Area.nite
  $ midnite fmt --check
  $ ls -i src/Geometry/Area.nite >inode
  $ midnite fmt
  $ ls -i src/Geometry/Area.nite | cmp - inode
  $ mkdir scripts
  $ printf 'answer=42' >scripts/answer.nite
  $ midnite fmt scripts
  Formatted scripts/answer.nite
  $ midnite fmt --stdout scripts/answer.nite
  answer = 42

Refuse bad selections and links. A project with no src/ includes its own
scripts. Neither empty directories nor nonexistent files are successes.

  $ midnite fmt missing.nite >out 2>&1
  [123]
  $ test ! -e missing.nite
  $ midnite fmt --stdout src >out 2>&1
  [123]
  $ midnite fmt preview >out 2>&1
  [123]
  $ mkdir empty
  $ midnite fmt --check empty >out 2>&1
  [123]
  $ printf 'main=123' >empty/test_run.nite
  $ midnite fmt empty
  Formatted empty/test_run.nite
  $ ln -s ../scripts/answer.nite src/symlink.nite
  $ midnite fmt --check >out 2>err
  [123]
  $ test ! -s out
  $ grep -o 'src/symlink.nite: symbolic link.*' err
  src/symlink.nite: symbolic link; name the physical source instead
  $ midnite fmt --stdout src/symlink.nite >out 2>err
  [123]
  $ test ! -s out
  $ midnite fmt src/Linked/bad.nite >out 2>err
  [123]
  $ grep -o 'symbolic link.*' err
  symbolic link; name the physical source instead
  $ rm src/symlink.nite
  $ ln src/main.nite hard.nite
  $ midnite fmt hard.nite >out 2>err
  [123]
  $ rm hard.nite
  $ mkfifo pipe.nite
  $ midnite fmt --check pipe.nite >out 2>err
  [123]

Fail the whole preflight. Check mode must not mistake a syntax error for a
formatting difference. Read-only sources can be checked and previewed, not
silently replaced via a writable parent.

  $ printf 'a=42' >src/A.nite
  $ printf 'bad=' >src/B.nite
  $ printf '## Too far.\n\nb=1' >src/C.nite
  $ midnite fmt >out 2>err
  [123]
  $ test ! -s out
  $ grep 'error:' err
  src/B.nite:1:5: error: expected an expression, but found the end of the file
  src/C.nite:1:1: error: this doc comment is not directly above a declaration
  $ midnite fmt --check >out 2>err
  [123]
  $ test ! -s out
  $ printf 'a=42' | cmp - src/A.nite
  $ rm src/B.nite
  $ printf 'c=1' >src/C.nite
  $ chmod 444 src/C.nite
  $ midnite fmt --stdout src/C.nite
  c = 1
  $ midnite fmt --check
  src/A.nite
  src/C.nite
  [1]
  $ midnite fmt >out 2>err
  [123]
  $ test ! -s out
  $ printf 'a=42' | cmp - src/A.nite
  $ printf 'c=1' | cmp - src/C.nite
  $ find . -name '.midnite-fmt-*'
  $ chmod 644 src/C.nite

The only edit here is the order of the exports. Checking leaves the suite
in its original run order. Formatting changes the header, not the definitions.

  $ printf '%s\n' 'module NumbersTest exposing' '    ( two' '    , one' '    )' '' \
  >   'import Test' '' '' \
  >   'fun two() =' '    Test.equal(1 + 1, ~expected = 2)' '' '' \
  >   'fun one() =' '    Test.equal(2 - 1, ~expected = 1)' >test/NumbersTest.nite
  $ midnite fmt --check test/NumbersTest.nite
  test/NumbersTest.nite
  [1]
  $ midnite test --list test/NumbersTest.nite
  NumbersTest.two
  NumbersTest.one
  $ midnite fmt test/NumbersTest.nite
  Formatted test/NumbersTest.nite
  $ midnite fmt --check test/NumbersTest.nite
  $ midnite test --list test/NumbersTest.nite
  NumbersTest.one
  NumbersTest.two
  $ grep '^fun' test/NumbersTest.nite
  fun two() =
  fun one() =

An executable example whose meaning depends on the indentation before ##.

  $ cat >Margin.nite <<'EOF'
  > module Margin exposing (text)
  > ## A page.
  > ## ```
  > ## """
  >   ##   leaf
  > ##   """ == "  leaf"
  > ## ```
  > text = "  leaf"
  > EOF
  $ midnite fmt Margin.nite
  Formatted Margin.nite
  $ midnite test --examples Margin.nite
  The example of Margin.nite is `True`

Each Midnite block in the reference is a separate source. They should all
use the same layout as an editor, even when imports are not available.

  $ mkdir reference
  $ awk '/^```+midnite$/ { out = "reference/" ++n ".nite"; next }
  >      /^```+$/ { out = ""; next }
  >      out { print > out }' ../../docs/language.md
  $ midnite fmt --check reference
