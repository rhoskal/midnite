Concurrent file calls keep separate answers and permissions. The host
finishes issued writes before a race returns. Neither a queued write nor
the rest of a losing job may run.

  $ mkdir concurrent
  $ cd concurrent
  $ node -e 'process.stdout.write("😀".repeat(100000))' > large
  $ printf small > small
  $ touch empty
  $ midnite run ../tasks/files.nite --allow-read=large --allow-read=small --allow-read=empty --allow-read=missing --allow-read=out --allow-write=out
  $ printf first | cmp - out
  $ printf small | cmp - small
  $ cd ..

File operations are supported, but no path is granted by default. The
program gets a Denied even for a missing file, and decides its own exit.
A grant for the target says nothing about reading the source.

  $ midnite check files/Copy.nite
  fun copy(source : String, ~target : String) uses F.Write, Read : Result<Unit, F.Error>
  fun start() uses F.Write, Read : Cli.Exit
  main : Cli.Program<() uses F.Write, Read -> Cli.Exit>
  $ midnite build files/Copy.nite -o built/Copy.mjs
  Compiled files/Copy.nite to built/Copy.mjs
  $ node built/Copy.mjs
  $ midnite test files/Copy.nite
  files/Copy.nite has no examples to run
  $ midnite run files/Copy.nite >out.txt 2>err.txt
  [1]
  $ test ! -s out.txt
  $ cat err.txt
  Denied: original
  $ midnite run files/Copy.nite --allow-read=original
  Missing: original
  [1]
  $ printf 'hello' > original
  $ midnite run files/Copy.nite --allow-write=copy.txt
  Denied: original
  [1]
  $ midnite run files/Copy.nite --allow-read=original
  Denied: copy.txt
  [1]
  $ midnite check files/preview.nite
  fun start() uses File.Read : Cli.Exit
  main : Cli.Program<() uses File.Read -> Cli.Exit>
  $ midnite run files/preview.nite --allow-read=original --allow-write=copy.txt
  $ test ! -e copy.txt
  $ midnite run files/Copy.nite --allow-read=original --allow-write=copy.txt
  $ cmp original copy.txt
  $ NO_COLOR=1 midnite run files/Copy.nite --allow-write= --allow-read=original 2>&1 | grep '^midnite:'
  midnite: option '--allow-write': expected a non-empty path

A grant does not supply another module's Write. The runner checks all the
required groups before opening any grants, even for an earlier operation.

  $ cat > other.nite <<'EOF'
  > import Cli
  > import File
  > effect Write = fun save() : Unit end
  > fun start() =
  >   let
  >     first = File.write("copy.txt", ~contents = "not this")
  >     Unit = save()
  >   in
  >   Cli.Success
  > main = Cli.program(start)
  > EOF
  $ midnite run other.nite --allow-write=copy.txt 2>err.txt
  [123]
  $ head -1 err.txt
  other.nite:10:1: error: the action in `main` needs `Write`, which `midnite run` does not provide
  $ cmp original copy.txt

A bad read skips the write. A large file crosses the connection both ways,
including its byte order mark, NUL, CRLF and last line without a newline.

  $ printf '\377' > original
  $ midnite run files/Copy.nite --allow-read=original --allow-write=copy.txt
  Not UTF-8: original
  [1]
  $ test "$(cat copy.txt)" = hello
  $ node -e 'process.stdout.write("\uFEFFhello\0\r\n" + "😀".repeat(100000))' > original
  $ midnite run --allow-read=original --allow-write=copy.txt files/Copy.nite
  $ cmp original copy.txt

Even with both standard descriptors closed, the file channel is separate.

  $ printf 'second' > original
  $ midnite run files/Copy.nite --allow-read=original --allow-write=copy.txt <&- >&-
  $ cmp original copy.txt

File.Inspect takes a read grant but needs no File.Read handler. An exact
name suffices, even for binary data. Errors keep the supplied spelling.

  $ midnite check files/Inspect.nite
  fun start() uses File.Inspect : Cli.Exit
  main : Cli.Program<() uses File.Inspect -> Cli.Exit>
  $ mkdir inspect
  $ cd inspect
  $ midnite run ../files/record_kind.nite
  Pair(Cli.Success, Some("./image"))
  $ midnite run ../files/Inspect.nite
  Denied: ./image
  [1]
  $ midnite run ../files/Inspect.nite --allow-read=image
  Missing: ./image
  [1]
  $ printf '\377' > image
  $ midnite run ../files/Inspect.nite --allow-write=image
  Denied: ./image
  [1]
  $ midnite run ../files/Inspect.nite --allow-read=other
  Denied: ./image
  [1]
  $ midnite run ../files/Inspect.nite --allow-read=image
  $ rm image && mkdir image
  $ midnite run ../files/Inspect.nite --allow-read=.
  Expected a file, not a directory.
  [1]
  $ cd ..

An action needing only File.Create gets its write grant. A handler can
answer it without one. With no channel, or a grant for another name,
the answer is Denied whether or not the file exists.

  $ midnite check files/Create.nite
  fun start() uses File.Create : Cli.Exit
  main : Cli.Program<() uses File.Create -> Cli.Exit>
  $ mkdir exclusive
  $ cd exclusive
  $ midnite run ../files/record.nite
  Pair(Cli.Success, "./note: café 😀")
  $ test ! -e note
  $ midnite run ../files/Create.nite
  Denied: ./note
  [1]
  $ midnite run ../files/Create.nite --allow-write=other
  Denied: ./note
  [1]
  $ midnite run ../files/Create.nite --allow-write=note
  $ printf 'café 😀' | cmp - note
  $ midnite run ../files/Create.nite --allow-read=note
  Denied: ./note
  [1]
  $ midnite run ../files/Create.nite --allow-write=other
  Denied: ./note
  [1]

A handler inserts another writer just before forwarding the creation.
The command reports the collision and leaves every byte intact.

  $ rm note
  $ midnite run ../files/interleave.nite --allow-write=note
  Already exists: ./note
  [1]
  $ printf 'other writer' | cmp - note
  $ rm note && mkdir note
  $ midnite run ../files/Create.nite --allow-write=note
  Directory: ./note
  [1]
  $ cd ..

Publication has a separate handler but the same write grant. Force a
write failure partway through a large UTF-8 text. The exact name must
remain free for a retry and nothing else should appear in the directory.

  $ midnite check files/Publish.nite
  fun start() uses File.Publish : Cli.Exit
  main : Cli.Program<() uses File.Publish -> Cli.Exit>
  $ mkdir publication
  $ cd publication
  $ midnite run ../files/record_publish.nite
  Pair(Cli.Success, Some("./report"))
  $ midnite run ../files/Publish.nite
  Denied: ./report
  [1]
  $ (trap '' XFSZ; ulimit -f 512; midnite run ../files/Publish.nite --allow-write=report)
  Write failed: ./report
  [1]
  $ test -z "$(ls -A)"
  $ midnite run ../files/Publish.nite --allow-write=report
  $ midnite run ../files/Publish.nite --allow-write=other
  Denied: ./report
  [1]
  $ (trap '' XFSZ; ulimit -f 512; midnite run ../files/Publish.nite --allow-write=report)
  Already exists: ./report
  [1]
  $ node -e 'process.stdout.write("x" + "😀".repeat(262144))' | cmp - report

Publication orders reads just like other writes. A cancelled job can
leave complete files from requests already sent, but not from queued ones.

  $ midnite run ../tasks/publish.nite --allow-read=out --allow-write=.
  $ (for name in a b c d; do printf 'whole %s' "$name" | cmp - "$name" || exit 1; done)
  $ test ! -e e
  $ cd ..

Only a directory grant allows listing. Grants can be repeated. Read and
write stay separate even on a file just created.

  $ mkdir -p box/sub box-other
  $ printf 'contents' > box/sub/one
  $ printf 'private' > box-other/one
  $ midnite check files/access.nite | tail -1
  main : Cli.Program<() uses Console.Read, Console.Write, File.Read, File.Write -> Cli.Exit>
  $ printf 'list box\nread box/sub/one\nwrite box/new\n' | midnite run files/access.nite
  denied: box
  denied: box/sub/one
  denied: box/new
  $ midnite run files/access.nite --allow-read=box/sub --allow-write=box/new --allow-write='box/with space' --allow-read='box/with space' <<'EOF'
  > list box
  > list box/sub
  > read box/sub/one
  > write box/sub/one
  > write box/new
  > read box/new
  > write box/with space
  > read box/with space
  > read box/sub
  > list box/sub/one
  > read box/sub/absent
  > EOF
  denied: box
  one
  contents
  denied: box/sub/one
  written
  denied: box/new
  written
  saved
  directory: box/sub
  not a directory: box/sub/one
  missing: box/sub/absent
  $ test "$(cat box/new)" = saved
  $ test "$(cat box/sub/one)" = contents

A sibling with the same prefix, a parent traversal, a link in the middle,
a hard link and a dangling link are not ways to reach outside the tree.

  $ ln -s ../box-other box/link
  $ ln -s ../box-other/new box/dangling
  $ ln box-other/one box/hard
  $ midnite run files/access.nite --allow-read=box --allow-write=box <<'EOF'
  > read box-other/one
  > write box/../box-other/one
  > list box/link
  > write box/link/new
  > read box/hard
  > write box/hard
  > write box/dangling
  > read box/sub/one
  > EOF
  denied: box-other/one
  denied: box/../box-other/one
  denied: box/link
  denied: box/link/new
  denied: box/hard
  denied: box/hard
  denied: box/dangling
  contents
  $ test "$(cat box-other/one)" = private
  $ test ! -e box-other/new
