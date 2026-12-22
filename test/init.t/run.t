Start where we are, without a prompt, Node, Git or a template directory.
Only the usual Midnite sources are needed to run, check and test the project.

  $ compiler=$(command -v midnite)
  $ mkdir here
  $ cd here
  $ PATH=/nowhere "$compiler" init </dev/null >../steps
  $ grep . ../steps
  Created a Midnite project:
    README.md
    src/Main.nite
    src/Greeting.nite
    test/GreetingTest.nite
  Try it:
    midnite run src/Main.nite -- Alice
    midnite check src/Greeting.nite
    midnite test
  $ find . -print | LC_ALL=C sort
  .
  ./README.md
  ./src
  ./src/Greeting.nite
  ./src/Main.nite
  ./test
  ./test/GreetingTest.nite

Check the commands in the project's quick reference against the actual CLI.

  $ awk -F'`' '$2 ~ /^midnite / {print $2}' README.md
  midnite run src/Main.nite
  midnite run src/Main.nite -- Alice
  midnite check src/Main.nite
  midnite check src/Greeting.nite
  midnite fmt
  midnite fmt --check
  midnite lint
  midnite test
  $ PATH=/nowhere "$compiler" lint
  $ PATH=/nowhere "$compiler" fmt --check
  $ PATH=/nowhere "$compiler" fmt
  $ midnite run src/Main.nite
  Hello, world!
  $ midnite run src/Main.nite -- Alice
  Hello, Alice!
  $ midnite check src/Greeting.nite
  fun hello(name : String) : String
  $ midnite check src/Main.nite
  fun start() uses Cli.Arguments, Console.Write : Cli.Exit
  main : Cli.Program<() uses Cli.Arguments, Console.Write -> Cli.Exit>
  $ midnite test --list
  GreetingTest.empty_name
  $ midnite test
  1 test passed
  1 documentation example passed
  $ midnite test --examples
  1 documentation example passed
  $ cd ..

A directory name isn't a module name. Quote it for the shell, not for
Midnite. Both application and companion suite work from outside the project.

  $ midnite init "Ada's café" </dev/null >steps
  $ grep 'cd ' steps
    cd 'Ada'\''s café'
  $ diff -r here "Ada's café"
  $ midnite run "Ada's café/src/Main.nite" -- Ana María
  Hello, Ana María!
  $ midnite test "Ada's café/src/Main.nite"
  1 test passed
  1 documentation example passed
  $ midnite init -- -hello > steps
  $ grep 'cd ' steps
    cd './-hello'
  $ diff -r here ./-hello
  $ midnite init "$(pwd -P)/here/.././absolute/" >/dev/null
  $ diff -r here absolute

Keep existing files, including Git metadata. Never reset an edited project.

  $ mkdir -p repo/.git
  $ echo original > repo/.git/HEAD
  $ echo notes > repo/README.md
  $ midnite init repo >steps
  $ grep README steps
  [1]
  $ grep original repo/.git/HEAD
  original
  $ echo notes | cmp - repo/README.md
  $ echo '# my change' >> repo/src/Main.nite
  $ cp -R repo before
  $ (cd repo && midnite init)
  midnite: 'src' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ diff -r before repo

Don't add a second README in a different format. A link isn't a regular
README and still blocks initialization before we create anything.

  $ mkdir handbook linked-doc
  $ echo notes >handbook/ReadMe.rst
  $ midnite init handbook >/dev/null
  $ test ! -e handbook/README.md && cmp repo/README.md handbook/ReadMe.rst
  $ ln -s ../repo/README.md linked-doc/README.md
  $ midnite init linked-doc
  midnite: 'linked-doc/README.md' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ test -L linked-doc/README.md && test ! -e linked-doc/src && test ! -e linked-doc/test
  $ echo notes | cmp - repo/README.md

Don't mask a project without src/. Check both names before creating either,
including when a file, an empty directory or a dangling link is in the way.

  $ mkdir -p flat nested/Geometry existing/test blocked empty/src dangling
  $ echo 'main = 42' > flat/main.nite
  $ echo 'original' > existing/test/GreetingTest.nite
  $ echo 'original' > blocked/src
  $ ln -s ../missing dangling/test
  $ midnite init flat
  midnite: 'flat/main.nite' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ midnite init nested
  midnite: 'nested/Geometry' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ midnite init existing
  midnite: 'existing/test' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ midnite init blocked
  midnite: 'blocked/src' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ midnite init empty
  midnite: 'empty/src' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ midnite init dangling
  midnite: 'dangling/test' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ test ! -e flat/src && test ! -e nested/src && test ! -e existing/src
  $ test ! -e flat/README.md && test ! -e existing/README.md
  $ test ! -e empty/test && test ! -e blocked/test && test ! -e dangling/src
  $ test -L dangling/test && test ! -e missing
  $ cmp existing/test/GreetingTest.nite blocked/src

Don't follow a link at any step, even with a trailing slash or before '..'.

  $ mkdir outside linked
  $ ln -s outside alias
  $ ln -s ../outside linked/src
  $ midnite init alias/
  midnite: cannot initialize 'alias/': 'alias' is a symbolic link; use a physical path
  [123]
  $ midnite init alias/project
  midnite: cannot initialize 'alias/project': 'alias' is a symbolic link; use a physical path
  [123]
  $ midnite init alias/../sibling
  midnite: cannot initialize 'alias/../sibling': 'alias' is a symbolic link; use a physical path
  [123]
  $ midnite init linked
  midnite: 'linked/src' already exists; choose a new directory with `midnite init DIR`
  [123]
  $ test -z "$(ls -A outside)" && test -L linked/src && test ! -e linked/test && test ! -e sibling

The parent must exist. Bad arguments don't start creating a project.

  $ midnite init missing/child
  midnite: cannot initialize 'missing/child': the parent directory must already exist
  [123]
  $ midnite init blocked/src
  midnite: cannot initialize 'blocked/src': 'src' is not a directory
  [123]
  $ midnite init '' 2>err
  [124]
  $ grep -q 'expected a non-empty UTF-8 path' err
  $ midnite init "$(printf '\377')" 2>err
  [124]
  $ midnite init "$(printf 'bad\nname')" 2>err
  [124]
  $ midnite init first second 2>err
  [124]
  $ test ! -e missing && test ! -e first && test ! -e second

A write failure removes newly created files and directories, not an existing
parent or its contents. A privileged process can bypass permission checks.

  $ mkdir old
  $ echo original > old/README
  $ (trap '' XFSZ; ulimit -f 0; midnite init old 2>/dev/null)
  [123]
  $ ls -A old
  README
  $ (trap '' XFSZ; ulimit -f 0; midnite init new 2>/dev/null)
  [123]
  $ test ! -e new
  $ if test "$(id -u)" != 0; then
  >   status=0
  >   (umask 777; midnite init restricted) >out 2>err || status=$?
  >   test "$status" = 123 && test ! -s out && grep -q 'permission denied' err && test ! -e restricted
  > fi
  $ midnite init old >/dev/null
  $ test ! -e old/README.md
  $ grep original old/README
  original
