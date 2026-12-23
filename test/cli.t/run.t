Running a program prints the value of main.

  $ midnite run math.nite
  145

A command-line program is different. The action in Check needs a handler
that the host does not have. Checking, building and importing it do not run
it, nor does running another program that imports it.

  $ midnite check command/Check.nite | tail -n 3
  fun start() uses Status : Cli.Exit
  app : Cli.Program<() uses Status -> Cli.Exit>
  main : Cli.Program<() uses Status -> Cli.Exit>
  $ midnite build command/Check.nite -o built/Check.mjs
  Compiled command/Check.nite to built/Check.mjs
  $ node built/Check.mjs
  $ midnite run command/Check.nite 2>err.txt
  [123]
  $ grep . err.txt
  command/Check.nite:16:1: error: the action in `main` needs `Status`, which `midnite run` does not provide
   16 | main = app
      | ^^^^
  hint: answer the operations of `Status` with a `handle` inside the action
  midnite: could not compile command/Check.nite

Verify supplies that handler and returns an exit. Running the examples
launches no program. Running the module reports just its failure, on
standard error, with status 1. Importing it from a successful program is
silent, including on standard error.

  $ midnite check command/Verify.nite
  fun verify(current : Bool) : C.Exit
  main : C.Program<() -> C.Exit>
  $ midnite test command/Verify.nite
  The example of command/Verify.nite is `True`
  $ midnite run command/Verify.nite >out.txt 2>err.txt
  [1]
  $ test ! -s out.txt
  $ cat err.txt
  stale
  $ midnite run command/current.nite

Only the standard program type at the outside of `main` asks for a call.
A runtime failure of that call still gets the usual diagnostic.

  $ echo 'import Cli main = Cli.Failure("stale")' > ordinary.nite
  $ midnite run ordinary.nite
  Cli.Failure("stale")
  $ echo 'import Cli type Program<a> = Program(a) main = Program(fn () -> Cli.Failure("no"))' > ordinary.nite
  $ midnite run ordinary.nite
  Program(<function>)
  $ echo 'import Cli main = Some(Cli.program(fn () -> Cli.Failure("no")))' > ordinary.nite
  $ midnite run ordinary.nite
  Some(Cli.Program(<function>))
  $ echo 'import Cli main = Cli.program(fn () -> Cli.Failure(Int.to_string(1 div 0)))' > ordinary.nite
  $ midnite run ordinary.nite
  runtime error: division by zero
  midnite: the program exited with code 1
  [123]

Arguments are data, including a number that looks like a descriptor, empty
strings, and even grant options after `--`. The host gives out only the
exact environment names granted. A missing variable, an empty value and an
invalid value are different answers.

  $ midnite check command/lookup.nite
  fun lookup(name : String) uses Env.Read : String
  fun start() uses Cli.Arguments, Console.Write, Env.Read, Task.Concurrent : Cli.Exit
  main : Cli.Program<() uses Cli.Arguments, Console.Write, Env.Read, Task.Concurrent -> Cli.Exit>
  $ test -z "$(midnite run command/lookup.nite)"
  $ midnite run command/lookup.nite -- "$(printf '\377')" 2>err.txt
  [124]
  $ grep -q 'expected UTF-8 text' err.txt
  $ MIDNITE_VALUE=hidden midnite run command/lookup.nite -- 3 --allow-env=MIDNITE_VALUE MIDNITE_VALUE --help 'a b' '' '😀'
  denied: 3, denied: --allow-env=MIDNITE_VALUE, denied: MIDNITE_VALUE, denied: --help, denied: a b, denied: , denied: 😀
  $ unset MIDNITE_MISSING
  $ MIDNITE_VALUE='café 😀' MIDNITE_EMPTY= midnite run --allow-env=MIDNITE_VALUE command/lookup.nite --allow-env=MIDNITE_EMPTY --allow-env=MIDNITE_MISSING -- MIDNITE_EMPTY MIDNITE_VALUE MIDNITE_MISSING MIDNITE_VALUE2 MIDNITE_VALUE
  MIDNITE_EMPTY=, MIDNITE_VALUE=café 😀, missing: MIDNITE_MISSING, denied: MIDNITE_VALUE2, MIDNITE_VALUE=café 😀
  $ MIDNITE_BAD=$(printf '\377') midnite run command/lookup.nite --allow-env=MIDNITE_BAD MIDNITE_BAD
  invalid: MIDNITE_BAD
  $ midnite run command/lookup.nite --allow-env= 2>&1 | grep '^midnite:'
  midnite: option --allow-env: expected a non-empty UTF-8 name without '='
  $ midnite run command/lookup.nite --allow-env=X=Y 2>&1 | grep '^midnite:'
  midnite: option --allow-env: expected a non-empty UTF-8 name without '='

File and environment operations share a channel, not grants or answers.

  $ cat > grants.nite <<'EOF'
  > import Cli
  > import File
  > import Env
  > import Task
  > fun start() =
  >   let
  >     name = "MIDNITE_VALUE"
  >     Pair(file, var) = Task.both(fn () -> File.read(name), fn () -> Env.get(name))
  >   in
  >   Cli.Failure(Result.with_default(file, ~fallback = "-") <> ":" <>
  >     Result.with_default(var, ~fallback = "-"))
  > main = Cli.program(start)
  > EOF
  $ printf file > MIDNITE_VALUE
  $ MIDNITE_VALUE=env midnite run grants.nite --allow-env=MIDNITE_VALUE
  -:env
  [1]
  $ MIDNITE_VALUE=env midnite run grants.nite --allow-read=MIDNITE_VALUE
  file:-
  [1]
  $ MIDNITE_VALUE=env midnite run grants.nite --allow-read=MIDNITE_VALUE --allow-env=MIDNITE_VALUE
  file:env
  [1]

The host wall clock reads Unix milliseconds. Check the units and epoch,
not the time taken to start the program.

  $ cat > wall.nite <<'EOF'
  > import Cli
  > import Clock as Wall
  > fun start() = Cli.Failure(Int.to_string(Wall.now() div 1000))
  > main = Cli.program(start)
  > EOF
  $ midnite run wall.nite 2>timestamp
  [1]
  $ node -e 'const seconds = Number(require("node:fs").readFileSync("timestamp")); require("node:assert")(Math.abs(Date.now() / 1000 - seconds) < 86400);'

The host answers Console.Write for a greeting. Loading the same module
from a script does not write a line. A handler can record the text, and
a call in an answer can pass it on to the host, even through List.map.

  $ midnite check command/Greeting.nite
  fun start() uses Console.Write : Cli.Exit
  main : Cli.Program<() uses Console.Write -> Cli.Exit>
  $ midnite run command/Greeting.nite >out.txt
  $ cat out.txt
  Hello, Midnite!
  $ midnite run command/capture.nite
  Pair(Cli.Success, ["Hello, Midnite!"])
  $ midnite check command/forward.nite
  fun start() uses Write : Cli.Exit
  main : Cli.Program<() uses Write -> Cli.Exit>
  $ midnite run command/forward.nite
  copy: Hello, Midnite!
  copy: café 😀

A real write to an output that is not open for writing fails. The action
gets an Err and chooses the message and status. A group of the same name
is instead rejected before even the first, supported, operation can run.

  $ midnite run command/Greeting.nite 1<out.txt 2>err.txt
  [1]
  $ cat err.txt
  The output is closed.
  $ midnite run command/unsupported.nite >out.txt 2>err.txt
  [123]
  $ test ! -s out.txt
  $ head -1 err.txt
  command/unsupported.nite:15:1: error: the action in `main` needs `Write`, which `midnite run` does not provide

A pipe may take only part of a long line at a time. Check every byte,
including the newline, with characters that can straddle a write.

  $ cat > long_line.nite << EOF
  > import Cli
  > import Console
  > fun start() =
  >   match Console.write_line("!" <> String.repeat("😀", ~times = 100_000)) with
  >   | Ok(Unit) -> Cli.Success
  >   | Err(_) -> Cli.Failure("write failed")
  >   end
  > main = Cli.program(start)
  > EOF
  $ midnite run long_line.nite | node -e 'const line = require("node:fs").readFileSync(0, "utf8"); if (line !== "!" + "😀".repeat(100000) + "\n") process.exit(1);'

The same greeting asks for a name. Each `Ok` binding waits for its own
answer. The transcript records no read when the prompt fails, and no
second write at end of input.

  $ midnite check command/Ask.nite
  fun greet() uses C.Read, C.Write : Result<Unit, C.Error>
  fun start() uses C.Read, C.Write : Cli.Exit
  main : Cli.Program<() uses C.Read, C.Write -> Cli.Exit>
  $ midnite run command/transcript.nite
  [Pair(Ok(Unit), ["What is your name?", "read", "Hello, Ada!"]), Pair(Err(C.EndOfInput), ["What is your name?", "read"]), Pair(Err(C.OutputClosed), ["What is your name?"])]
  $ printf '  Ada  \r\n' | midnite run command/Ask.nite
  What is your name?
  Hello, Ada!
  $ printf '\n' | midnite run command/Ask.nite
  What is your name?
  Hello, Guest!
  $ midnite run command/Ask.nite </dev/null 2>err.txt
  What is your name?
  [1]
  $ cat err.txt
  No name given.
  $ midnite run command/Ask.nite 0>unreadable.txt 2>err.txt
  What is your name?
  [1]
  $ cat err.txt
  Could not read a name.

A prompt must arrive before we send a name, and a complete line must be
answered without waiting for the end of the input stream.

  $ node --input-type=module -e '
  > import { spawn } from "node:child_process";
  > const child = spawn("midnite", ["run", "command/Ask.nite"], { stdio: ["pipe", "pipe", "inherit"] });
  > const timeout = setTimeout(() => {
  >   console.error("no reply before end of input");
  >   child.stdin.end();
  > }, 10000);
  > let output = "";
  > child.stdout.setEncoding("utf8");
  > child.stdout.on("data", text => {
  >   output += text;
  >   if (output === "What is your name?\n") child.stdin.write("Lin\n");
  > });
  > child.on("close", status => {
  >   clearTimeout(timeout);
  >   process.stdout.write(output);
  >   process.exitCode = status;
  > });
  > '
  What is your name?
  Hello, Lin!

A bad line is consumed, not replaced or allowed to spoil the next line.
A final line need not end with a newline. Exercise both a character and
CRLF across reads, and preserve a byte order mark, NUL and a lone CR.

  $ printf 'one\n\377\nthree\r\n\nlast' | midnite run command/lines.nite
  [one]
  invalid
  [three]
  []
  [last]
  $ midnite run command/lines.nite </dev/null
  $ node --input-type=module -e '
  > import { execFileSync } from "node:child_process";
  > import assert from "node:assert/strict";
  > const a = "a".repeat(8191);
  > const b = "!" + "😀".repeat(50000);
  > const last = "\uFEFFlast\0\r";
  > const input = Buffer.concat([Buffer.from(a + "\r\n" + b + "\n"), Buffer.from([0xc0, 0x80, 10]), Buffer.from(last)]);
  > const output = execFileSync("midnite", ["run", "command/lines.nite"], { input });
  > assert.deepEqual(output, Buffer.from(`[${a}]\n[${b}]\ninvalid\n[${last}]\n`));
  > '

Jobs share stateful handlers. The second operation sees the first one's
commit even if it had to wait for it. Interrupting both the active and
queued operations commits neither. Escaped functions keep snapshots and
use the handlers of the new caller.

  $ midnite run tasks/state.nite
  Runs(shared = Pair(Pair(10, Err(11)), 12), interrupted = Pair(Pair(None, Err(10)), 11), escaped = Pair(3, Pair(Pair(111, 113), 12)))

A handler can make a call pure without making its local helper pure.
The same local `twice` can run an immediate callback, then suspend and
resume twice under the caller's stateful handler.

  $ midnite run tasks/callbacks.nite
  Pair(42, Pair(Pair(3, 24), 12))

Simulated time distinguishes a sliding window from a batch. Stopping a
traversal closes admission. The nested timeout runs both cleanups, not
the rest of the inner job. A timeout during cleanup waits for it too.
An ordinary timer handler can answer first.

  $ midnite run tasks/lifetime.nite
  Runs(window = Pair(Some([8, 1, 2, 7]), [8, 1, -1, 2, -2, 7, -8, -7]), interrupted = Pair(None, [8, 1, -1, 2]), serial = Pair([8, 1, 2, 7], [8, -8, 1, -1, 2, -2, 7, -7]), nested = Pair(None, [10, 2, 3, 4]), finishing = Pair(None, [5]), overridden = Pair(None, [10]), first = Err(1))

Simulated deadlines can exceed the largest Int. Two delays a millisecond
apart stay distinct and both extreme limits on a traversal work.

  $ midnite run tasks/limits.nite
  Pair(Some(Unit), Pair(["9223372036854775807", "-9223372036854775808"], ["9223372036854775807", "-9223372036854775808"]))

Resuming pending callers and cancelling nested groups work on Node's
ordinary stack as well as on the large stack of `midnite run`.

  $ midnite build tasks/long.nite -o scheduled/long.mjs
  Compiled tasks/long.nite to scheduled/long.mjs
  $ node --input-type=module -e '
  > import { main } from "./scheduled/long.mjs";
  > console.log(main.$0.$0.$0, main.$0.$0.$1, main.$0.$1, main.$1.$0.$, main.$1.$1);
  > '
  99999n 100000n true None 50000n

Two workers in a simulated service. One slow client does not hold up two
others. Shutdown joins both workers and closes the unfinished request.

  $ midnite run tasks/service.nite
  Pair(Pair(None, []), [Replied(1), Closed(1), Replied(2), Closed(2), Closed(20)])

The loser of a race still runs cleanup. A runtime failure in it cannot
be hidden by the winner. A real alarm can interrupt a pending console
read, and the command drains cleanup on a terminal interrupt.

  $ midnite run tasks/defect.nite >out.txt 2>err.txt
  [123]
  $ cat out.txt
  released
  $ cat err.txt
  runtime error: division by zero
  midnite: the program exited with code 1
  $ node tasks/io.mjs

When a defect stops the group, do not hide a second defect in cleanup.

  $ cat > failures.nite <<'EOF'
  > import Task
  > fun fail() = let Unit = Task.yield() in 1 div 0
  > fun release() = let bad = 1 mod 0 in Unit
  > fun other() = Task.ensure(fn () -> Task.sleep(10), release)
  > main = Task.simulate(fn () -> Task.both(fail, other))
  > EOF
  $ midnite run failures.nite
  runtime error: job 1: division by zero; job 2: mod by zero
  midnite: the program exited with code 1
  [123]

A defect closes even the outer group before waiting for cleanup. The
peer must not reach `mod` while the failing job is cleaning up.

  $ cat > cleanup.nite <<'EOF'
  > import Task
  > fun fail() = Task.ensure(fn () -> 1 div 0, fn () -> Task.sleep(5))
  > fun peer() = let Unit = Task.sleep(1) in 1 mod 0
  > fun inner() = Task.both(fail, fn () -> 0)
  > main = Task.simulate(fn () -> Task.both(inner, peer))
  > EOF
  $ midnite run cleanup.nite
  runtime error: division by zero
  midnite: the program exited with code 1
  [123]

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
  $ midnite run files/Copy.nite --allow-write= --allow-read=original 2>&1 | grep '^midnite:'
  midnite: option --allow-write: expected a non-empty path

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

A Float is printed with a decimal point and a Bool as its constructor.

  $ midnite run numbers.nite
  2.0
  $ midnite run whole.nite
  2.0
  $ midnite run logic.nite
  True

Int division rounds down and `mod` is the remainder that goes with it. A
power binds tighter than the minus in front of it, and `round` takes halves
away from zero.

  $ midnite run integers.nite
  -397
  $ midnite build integers.nite
  Compiled integers.nite to integers.mjs
  $ node --input-type=module -e '
  > import { quotient, remainder, power, nearest, down, up, whole_part, halved } from "./integers.mjs";
  > for (const [a, b] of [[7n, 2n], [-7n, 2n], [7n, -2n], [-7n, -2n]]) {
  >   console.log(`${a} div ${b} = ${quotient(a, b)}, ${a} mod ${b} = ${remainder(a, b)}`);
  > }
  > console.log(power(2n, 10n), power(-2n, 3n), power(7n, 0n), power(3n, 33n));
  > for (const x of [2.5, -2.5, 2.4, -2.6]) {
  >   console.log(`${x}: round ${nearest(x)}, floor ${down(x)}, ceiling ${up(x)}, truncate ${whole_part(x)}`);
  > }
  > console.log(halved(7n));
  > '
  7 div 2 = 3, 7 mod 2 = 1
  -7 div 2 = -4, -7 mod 2 = 1
  7 div -2 = -4, 7 mod -2 = -1
  -7 div -2 = 3, -7 mod -2 = -1
  1024n -8n 1n 5559060566555523n
  2.5: round 3, floor 2, ceiling 3, truncate 2
  -2.5: round -3, floor -3, ceiling -2, truncate -2
  2.4: round 2, floor 2, ceiling 3, truncate 2
  -2.6: round -3, floor -3, ceiling -2, truncate -2
  3.5

A compiled module takes and gives back bigints. Check each operation at the
limits, including the remainder when the quotient itself would overflow.

  $ node --input-type=module < integer_limits.mjs
  $ cat > exact.nite << EOF
  > main = 2 ^ 53 + 1 == 2 ^ 53
  > EOF
  $ midnite run exact.nite
  False

An intermediate answer must fit, even if a later operation would undo the
overflow. Only a branch that runs is checked.

  $ cat > overflow.nite << EOF
  > main = 9223372036854775807 + 1 - 1
  > EOF
  $ midnite run overflow.nite
  runtime error: integer overflow
  midnite: the program exited with code 1
  [123]
  $ cat > overflow.nite << EOF
  > main = if True then (-2) ^ 63 else -2 ^ 63
  > EOF
  $ midnite run overflow.nite
  -9223372036854775808

The same holds on resuming after a wait. The addition fails before the
division, but not even that failure skips cleanup.

  $ cat > overflow.nite << EOF
  > import Task
  > fun one() = let Unit = Task.yield() in 1
  > fun work() = 9223372036854775807 + one() - 1 div 0
  > fun release() = let bad = 1 mod 0 in Unit
  > main = Task.simulate(fn () -> Task.ensure(work, release))
  > EOF
  $ midnite run overflow.nite
  runtime error: integer overflow; during cleanup: mod by zero
  midnite: the program exited with code 1
  [123]

An Int can be written in hexadecimal, as the number of a character is
everywhere else, and it is a pattern like any other Int. Nothing writes a
number that way, and a text in hexadecimal is not read as a number.

  $ midnite run hexadecimal.nite
  Report(sum = 541, negative = -16, face = Some('😀'), capital = True, described = ["a line break", "a space", "nothing", "beyond the first plane", "something else"], written = "255", read = None)
  $ midnite check hexadecimal.nite
  type Report = Report(sum : Int, negative : Int, face : Option<Char>, capital : Bool, described : List<String>, written : String, read : Option<Int>)
  fun capital?(char : Char) : Bool
  fun describe(code : Int) : String
  main : Report
  $ midnite build hexadecimal.nite
  Compiled hexadecimal.nite to hexadecimal.mjs
  $ grep -e '0x' -e '===' hexadecimal.mjs
    if (code === 10n) {
    } else if (code === 32n) {
    } else if (code === -1n) {
  const main = Report($checked($checked(31n + 255n) + 255n), $checked(-16n), $Int.to_char(128512n), capital$q(81), $List.map($list([10n, 32n, $checked(-1n), 128512n, 65n]), describe), String(255n), $String.to_int("0x1F"));

A binary or octal pattern matches the same Int in any base. A zero alone
in front of a number does not make it octal.

  $ cat > bases.nite << EOF
  > fun label(n) =
  >   match n with
  >   | 0b1111_0000 -> "mask"
  >   | 0o755 -> "mode"
  >   | _ -> Int.to_string(n)
  >   end
  > main = List.map([0xF0, 493, -0b101, 0o17, 010], label)
  > EOF
  $ midnite check bases.nite
  fun label(n : Int) : String
  main : List<String>
  $ midnite run bases.nite
  ["mask", "mode", "-5", "15", "10"]
  $ midnite build bases.nite
  Compiled bases.nite to bases.mjs
  $ grep 'n ===' bases.mjs
    if (n === 240n) {
    } else if (n === 493n) {

The prefix is lowercase, and the digits have to belong to its base.

  $ cat > bases.nite << EOF
  > main = 0X1F
  > EOF
  $ midnite run bases.nite
  bases.nite:1:8: error: `0X1F` is not a valid number: a hexadecimal number starts with `0x`, in lowercase; write `0x1F`
  
   1 | main = 0X1F
     |        ^^^^
  
  midnite: could not compile bases.nite
  [123]
  $ cat > bases.nite << EOF
  > mask = 0B1111_0000
  > EOF
  $ midnite check bases.nite
  bases.nite:1:8: error: `0B1111_0000` is not a valid number: a binary number starts with `0b`, in lowercase; write `0b1111_0000`
  
   1 | mask = 0B1111_0000
     |        ^^^^^^^^^^^
  
  midnite: could not compile bases.nite
  [123]
  $ cat > bases.nite << EOF
  > mode = 0o758
  > EOF
  $ midnite check bases.nite
  bases.nite:1:8: error: `0o758` is not a valid number: `8` is not an octal digit; those are `0` to `7`
  
   1 | mode = 0o758
     |        ^^^^^
  
  midnite: could not compile bases.nite
  [123]
  $ cat > bases.nite << EOF
  > half = 0x1.8
  > EOF
  $ midnite check bases.nite
  bases.nite:1:8: error: `0x1.8` is not a valid number: a hexadecimal number is an Int and has no point; a Float is written in decimal
  
   1 | half = 0x1.8
     |        ^^^^^
  
  midnite: could not compile bases.nite
  [123]

A pattern, a generic comparison and a list all distinguish adjacent Ints
that a Float would round to the same value.

  $ cat > bases.nite << EOF
  > fun label(n) =
  >   match n with
  >   | 0x20_0000_0000_0000 -> "even"
  >   | 0x20_0000_0000_0001 -> "odd"
  >   | _ -> "outside"
  >   end
  > fun before?(a, b) = a < b
  > a1 = 2 ^ 53
  > a2 = a1 + 1
  > main = Pair(Pair([a1, a2], List.map([a1, a2], label)),
  >             Pair(before?(a1, a2), [a1] == [a2]))
  > EOF
  $ midnite run bases.nite
  Pair(Pair([9007199254740992, 9007199254740993], ["even", "odd"]), Pair(True, False))

The smallest Int is the same in every base, in a pattern too. Parentheses
around the whole number put the minus inside a power.

  $ cat > minimum.nite << EOF
  > fun smallest?(n) =
  >   match n with
  >   | - 0o1_000_000_000_000_000_000_000 -> True
  >   | _ -> False
  >   end
  > low = -0x8000_0000_0000_0000
  > bits = -0b10000000_00000000_00000000_00000000_00000000_00000000_00000000_00000000
  > main = Pair([low, (-9223372036854775808) ^ 0], List.map([low, bits, (-2) ^ 63, low + 1], smallest?))
  > EOF
  $ midnite run minimum.nite
  Pair([-9223372036854775808, 1], [True, True, True, False])
  $ cat > minimum.nite << EOF
  > main = -9223372036854775808 ^ 0
  > EOF
  $ midnite check minimum.nite
  minimum.nite:1:9: error: the integer `9223372036854775808` is too large; the largest Int is 9223372036854775807
  
   1 | main = -9223372036854775808 ^ 0
     |         ^^^^^^^^^^^^^^^^^^^
  
  hint: a power binds more tightly than `-`; write `(-9223372036854775808) ^ …` to use the smallest Int as the base
  
  midnite: could not compile minimum.nite
  [123]
  $ cat > minimum.nite << EOF
  > main = -(-9223372036854775808)
  > EOF
  $ midnite run minimum.nite
  runtime error: integer overflow
  midnite: the program exited with code 1
  [123]

Combine masks with a function passed to `List.fold`, toggle one bit and
move the four bits to the top of the Int. Shifting them back copies the
sign bit or fills with zeros.

  $ cat > flags.nite << EOF
  > import Bitwise as Bits exposing (bor)
  > high =
  >   [0b0011, 0b1000]
  >   |> List.fold(bor, ~initial = 0)
  >   |> Bits.bxor(~mask = 0b0010)
  >   |> Bits.shift_left(~by = 60)
  > main = Pair(Bits.shift_right(high, ~by = 60), Bits.shift_right_logical(high, ~by = 60))
  > EOF
  $ midnite run flags.nite
  Pair(-7, 9)

Unlike `and`, `band` always evaluates both arguments. The count is checked
before shifting, even though the mask will not change the answer.

  $ cat > flags.nite << EOF
  > import Bitwise
  > main = Bitwise.band(0, ~mask = Bitwise.shift_left(1, ~by = 64))
  > EOF
  $ midnite run flags.nite
  runtime error: shift count must be between 0 and 63
  midnite: the program exited with code 1
  [123]

A Float can have an exponent after its digits, and it keeps its point. A
large Float is still written the way JavaScript writes it, which a literal
does not take and `String.to_float` reads.

  $ midnite run exponents.nite
  Report(thousand = 1000.0, thousandth = 0.0025, negative = -1000500.0, avogadro = 6.02214076e+23, written = ["1e+21", "1e-7"], read = [Some(1000.0), Some(1000.0)], same = True)
  $ midnite check exponents.nite
  type Report = Report(thousand : Float, thousandth : Float, negative : Float, avogadro : Float, written : List<String>, read : List<Option<Float>>, same : Bool)
  main : Report
  $ midnite build exponents.nite
  Compiled exponents.nite to exponents.mjs
  $ grep -e '^const main' exponents.mjs
  const main = Report(1000.0, 0.0025, -1000500.0, 6.02214076e+23, $list([$float_to_string(1e+21), $float_to_string(1e-07)]), $list([$String.to_float("1e3"), $String.to_float("1.0E+3")]), $equal($String.to_float($float_to_string(1e+21)), $Option.Some(1e+21)));

An exponent that the language does not take is an error that writes the
number as it does.

  $ cat > exponent.nite << EOF
  > main = 1e3
  > EOF
  $ midnite run exponent.nite
  exponent.nite:1:8: error: `1e3` is not a valid number: a Float keeps its point, with a digit on each side of it; write `1.0e3`
  
   1 | main = 1e3
     |        ^^^
  
  midnite: could not compile exponent.nite
  [123]
  $ cat > exponent.nite << EOF
  > large = 1E+21
  > EOF
  $ midnite check exponent.nite
  exponent.nite:1:9: error: `1E+21` is not a valid number: a Float keeps its point, with a digit on each side of it; write `1.0e21`
  
   1 | large = 1E+21
     |         ^^^^^
  
  midnite: could not compile exponent.nite
  [123]
  $ cat > exponent.nite << EOF
  > small = 1.0e
  > EOF
  $ midnite check exponent.nite
  exponent.nite:1:9: error: `1.0e` is not a valid number: an exponent has at least one digit after its `e`, as in `1.0e3`
  
   1 | small = 1.0e
     |         ^^^^
  
  midnite: could not compile exponent.nite
  [123]

A literal writes a number that a Float holds: none beyond the largest, and
none but zero that would be read as zero.

  $ cat > exponent.nite << EOF
  > main = 1.0e400
  > EOF
  $ midnite run exponent.nite
  exponent.nite:1:8: error: the Float `1.0e400` is too large; the largest Float is 1.7976931348623157e308
  
   1 | main = 1.0e400
     |        ^^^^^^^
  
  midnite: could not compile exponent.nite
  [123]
  $ cat > exponent.nite << EOF
  > main = -1.0e-400
  > EOF
  $ midnite run exponent.nite
  exponent.nite:1:9: error: the Float `1.0e-400` is too small to tell from zero; the smallest Float above zero is 5.0e-324
  
   1 | main = -1.0e-400
     |         ^^^^^^^^
  
  midnite: could not compile exponent.nite
  [123]

Functions are values. They can be passed, returned and written in place with
`fn`, and the module exports them as JavaScript functions.

  $ midnite run functions.nite
  52
  $ midnite build functions.nite
  Compiled functions.nite to functions.mjs
  $ cat functions.mjs
  // Generated by the Midnite compiler. Do not edit.
  
  function $in_range(value) {
    return -9223372036854775808n <= value && value <= 9223372036854775807n;
  }
  
  function $checked(value) {
    if (!$in_range(value)) {
      throw new Error("integer overflow");
    }
    return value;
  }
  
  function twice(f, x) {
    return f(f(x));
  }
  
  function adder(n) {
    return (x) => $checked(x + n);
  }
  
  function square(n) {
    return $checked(n * n);
  }
  
  const main = $checked($checked(twice(adder(3n), 10n) + twice(square, 2n)) + twice((x) => $checked(x * 2n), 5n));
  
  export { twice, adder, square, main };
  $ node --input-type=module -e '
  > import { adder, twice } from "./functions.mjs";
  > console.log(adder(1n)(2n), twice((x) => x * 3n, 2n));
  > console.log(twice((x) => x + 1n, 9007199254740993n));
  > '
  3n 18n
  9007199254740995n

A call works out the function first, then its arguments from left to right,
even the ones it does not use. A pipe is the same call. In a chain, the
last function is chosen first but called last. A `let` can put the input
first. A stateful handler and a plain callback must see the same calls,
including the ones before a failed binding and in a loop. Suspending in
every answer must not change the trace.

  $ midnite run evaluation.nite > handled.txt
  $ midnite build evaluation.nite -o evaluation/evaluation.mjs
  Compiled evaluation.nite to evaluation/evaluation.mjs
  $ node --input-type=module -e '
  > import * as test from "./evaluation/evaluation.mjs";
  > if (test.suspended !== test.main) throw new Error(test.suspended);
  > const calls = ["direct", "piped", "bound", "chain", "parts", "update", "branches"];
  > for (const name of [...calls, "callbacks", "searches", "options", "results", "loop"]) {
  >   const seen = [];
  >   test[name](value => { seen.push(value); return value; });
  >   console.log(name + ":", seen.join(", "));
  > }
  > ' > callbacks.txt
  $ cmp callbacks.txt handled.txt
  $ cat handled.txt
  direct: first, input, extra, call first
  piped: first, input, extra, call first
  bound: input, first, extra, call first
  chain: second, first, input, a, call first, b, call second
  parts: 1, 2, 3, 4, 5, 6, 7
  update: 1, 2, 3, 4, 5
  branches: 1, 3, 5, 7
  callbacks: 1, 2, 3, 4, 5, 6, 1, 2, 4, 6, 5
  searches: 1, 2, 4, 6, 7
  options: 1, 2
  results: 1, 2, 3
  loop: 2, 3, 1, 2, 0, 1

Even without a callback, which expression stops the program tells the order.

  $ cat > stop.nite << EOF
  > fun add(n) = fn (x) -> x + n
  > main = (1 div 0) |> add(2 ^ -1)()
  > EOF
  $ midnite run stop.nite
  runtime error: negative exponent
  midnite: the program exited with code 1
  [123]
  $ cat > stop.nite << EOF
  > fun add(n) = fn (x) -> x + n
  > main = let input = 1 div 0 in input |> add(2 ^ -1)()
  > EOF
  $ midnite run stop.nite
  runtime error: division by zero
  midnite: the program exited with code 1
  [123]

Type annotations are optional, and a function can work for more than one
type. In JavaScript it is an ordinary function.

  $ midnite run generic.nite
  26
  $ midnite build generic.nite
  Compiled generic.nite to generic.mjs
  $ node --input-type=module -e 'import { identity, twice, compose } from "./generic.mjs"; console.log(identity("any"), twice((x) => x + "!", "hi"), compose((x) => x + 1n, (x) => x * 2n)(5n));'
  any hi!! 11n

Checking a program prints what was inferred, written the way annotations are.
Nothing is compiled.

  $ rm generic.mjs
  $ midnite check generic.nite
  fun identity(x : a) : a
  fun compose(f : (a) uses e -> b, g : (c) uses e -> a) : (c) uses e -> b
  fun twice(f : (a) uses e -> a, x : a) uses e : a
  fun apply(f : (a) -> b, x : a) : b
  main : Int
  $ test -e generic.mjs
  [1]

A program can declare types of its own, build their values with constructors
and take them apart with `match`.

  $ midnite run shapes.nite
  11

Checking a program lists its types as well. A type with more than one
constructor has a line for each, the way a file is laid out, whether the
file has a `|` in front of the first one, as this one has, or not.

  $ midnite check shapes.nite
  type Shape =
    | Circle(Float)
    | Rectangle(Float, Float)
  type Tree<a> =
    | Leaf
    | Node(Tree<a>, a, Tree<a>)
  fun area(shape : Shape) : Float
  fun insert(tree : Tree<Int>, value : Int) : Tree<Int>
  fun smallest(tree : Tree<a>) : Option<a>
  fun with_default(option : Option<a>, fallback : a) : a
  main : Int

A constructor is exported like any other declaration. One that carries data
is a JavaScript function, and one that carries none is a value. `Some` and
`None` are not declared here: they are the standard library's, and a value
built with them is the same wherever it comes from.

  $ midnite build shapes.nite
  Compiled shapes.nite to shapes.mjs
  $ node --input-type=module -e '
  > import { Circle, Rectangle, Leaf, area, insert, smallest, with_default } from "./shapes.mjs";
  > console.log(area(Circle(2)), area(Rectangle(2, 3)));
  > const some = smallest(insert(insert(Leaf, 5n), 3n));
  > console.log(some.$, some.$0);
  > console.log(with_default(smallest(Leaf), "empty"));
  > '
  12 6
  Some 3n
  empty

A `main` of a declared type is printed the way it is written. A function
inside it is not written out.

  $ midnite run show.nite
  Report(Some(Rectangle(2.0, 3.5)), -2, True, <function>)

The data of a constructor can have names. A value is then built and matched
by name, in the order the type declares the names, and a variable with the
name of a field stands for both. It is printed with the names.

  $ midnite run records.nite
  Report(shapes = [Circle(centre = Point(x = 0.0, y = 0.0), radius = 1.5), Box(from = Point(x = 0.0, y = 0.0), to = Point(x = 4.0, y = 0.0))], widths = [3.0, 4.0])
  $ midnite check records.nite
  type Point = Point(x : Float, y : Float)
  type Shape =
    | Circle(centre : Point, radius : Float)
    | Box(from : Point, to : Point)
  fun moved(point : Point, dx : Float) : Point
  fun width(shape : Shape) : Float
  origin : Point
  shapes : List<Shape>
  main : Report
  type Report = Report(shapes : List<Shape>, widths : List<Float>)

Without the names it is an error.

  $ midnite run unnamed.nite
  unnamed.nite:3:14: error: the data of `Point` is given by name
  
   3 | main = Point(0.0, 0.0)
     |              ^^^
  
  hint: write `Point(x = …, y = …)`
  
  midnite: could not compile unnamed.nite
  [123]

In JavaScript the names are gone: the value is the object it would be without
them, and its constructor takes the data in order.

  $ midnite build records.nite
  Compiled records.nite to records.mjs
  $ node --input-type=module -e '
  > import { Point, Box, moved, width } from "./records.mjs";
  > console.log(JSON.stringify(moved(Point(1, 2), 3)), width(Box(Point(0, 0), Point(4, 1))));
  > '
  {"$":"Point","$0":4,"$1":2} 4

A dot reads a field of a type with one constructor, and `..` copies a value
with some of its fields changed. What `label` reads from `user` is all that
says what a `user` is.

  $ midnite run fields.nite
  Report(place = Point(x = 3.5, y = 2.0), boss = "Ada", labels = ["(gone)", "Ada"], count = 3)
  $ midnite check fields.nite
  type Point = Point(x : Float, y : Float)
  type User = User(name : String, active : Bool, visits : Int)
  type Company = Company(name : String, owner : User)
  fun moved(point : Point, dx : Float) : Point
  fun label(user : User) : String
  fun owner_of(company : Company) : String
  fun visited(user : User) : User
  ada : User
  acme : Company
  main : Report
  type Report = Report(place : Point, boss : String, labels : List<String>, count : Int)

When two records share a field name, the annotation goes in the definition,
not at the call site.

  $ midnite run shared.nite
  shared.nite:5:19: error: the `name` field could belong to `Company` or `User`
  
   5 | fun name_of(it) = it.name
     |                   ^^^^^^^
  
  hint: give `it` a type in `name_of`, for example `it : Company`
  
  midnite: could not compile shared.nite
  [123]

In JavaScript a field is read by its place, and an update is a new object:
the old one is as it was.

  $ midnite build fields.nite
  Compiled fields.nite to fields.mjs
  $ node --input-type=module -e '
  > import { Point, moved } from "./fields.mjs";
  > const point = Point(1, 2);
  > console.log(JSON.stringify(moved(point, 3)), JSON.stringify(point));
  > '
  {"$":"Point","$0":4,"$1":2} {"$":"Point","$0":1,"$1":2}
  $ grep -A 2 "^function moved" fields.mjs
  function moved(point, dx) {
    return { ...point, $0: point.$0 + dx };
  }

A `~` in front of a parameter gives it a name that every call has to write,
and a variable with that name is passed with the `~` alone.

  $ midnite run padding.nite
  ["007", "...total"]
  $ midnite check padding.nite
  fun pad(text : String, ~width : Int, ~fill : String) : String
  fun column(text : String, ~width : Int) : String
  main : List<String>

A call that leaves the names out is an error.

  $ midnite run positional.nite
  positional.nite:4:17: error: the argument `width` of `pad` is passed by name
  
   4 | main = pad("7", 2, "0")
     |                 ^
  
  hint: write `~width = …`
  
  midnite: could not compile positional.nite
  [123]

The names are a check on the call and no more: in JavaScript the function
takes its arguments in order.

  $ midnite build padding.nite
  Compiled padding.nite to padding.mjs
  $ node --input-type=module -e '
  > import { pad } from "./padding.mjs";
  > console.log(pad("7", 2n, "0"));
  > '
  007

Two values of a declared type are equal when they were built by the same
constructor from equal parts. A `NaN` inside one is not equal to itself, as it
is not on its own.

  $ midnite run equality.nite
  Answers(True, False, False, True, False)
  $ midnite build equality.nite
  Compiled equality.nite to equality.mjs
  $ node --input-type=module -e '
  > import { same, Rectangle } from "./equality.mjs";
  > import { Some, None } from "./midnite/Option.mjs";
  > const shape = Some(Rectangle(1, 2));
  > console.log(same(shape, shape), same(shape, Some(Rectangle(1, 2))), same(shape, Some(Rectangle(2, 1))), same(None, None));
  > '
  true true false true

A function can compare values of a type that it leaves open. What it needs of
that type is a constraint, written in a `where` clause or inferred, and
`check` prints it either way.

  $ midnite run constraints.nite
  14
  $ midnite check constraints.nite
  type Tree<a> =
    | Leaf
    | Node(Tree<a>, a, Tree<a>)
  fun max(a : t, b : t) : t where t : Comparable
  fun insert(tree : Tree<a>, value : a) : Tree<a> where a : Comparable
  fun contains(tree : Tree<a>, value : a) : Bool where a : Eq
  main : Int

What a type is applied to stands between angle brackets, where it is declared
and where it is used, and `check` prints it that way. The `>` that closes
them can touch the `=` after it. Parentheses there, as other languages write
them, are an error that says what to write.

  $ cat > angles.nite << EOF
  > type Box<a>= Box(a)
  > fun unbox(box : Box<List<a>>) : List<a>=
  >   match box with | Box(inside) -> inside end
  > main : List<Int>= unbox(Box([1, 2]))
  > EOF
  $ midnite run angles.nite
  [1, 2]
  $ midnite check angles.nite
  type Box<a> = Box(a)
  fun unbox(box : Box<List<a>>) : List<a>
  main : List<Int>
  $ cat > round.nite << EOF
  > fun first(pairs : List(Pair(a, b))) : Option(a) = None
  > main = 1
  > EOF
  $ midnite check round.nite
  round.nite:1:23: error: the arguments of a type go in angle brackets
  
   1 | fun first(pairs : List(Pair(a, b))) : Option(a) = None
     |                       ^
  
  hint: write `List<Pair<a, b>>`
  
  midnite: could not compile round.nite
  [123]
  $ cat > names.nite << EOF
  > type Names = List<String>
  > main = 1
  > EOF
  $ midnite check names.nite
  names.nite:1:18: error: angle brackets apply a type, and what stands here is a constructor
  
   1 | type Names = List<String>
     |                  ^
  
  hint: if `List` is a constructor, its data goes in parentheses: `List(String)`; if `List<String>` is meant as a type, there are no type aliases, and a constructor gives it a name of its own: `Names(List<String>)`
  
  midnite: could not compile names.nite
  [123]

At an open type the caller supplies the order. Equality still compares
part by part. The JavaScript exports keep their ordinary arity for numbers
and strings.

  $ midnite build constraints.nite
  Compiled constraints.nite to constraints.mjs
  $ grep -c "\$equal(here, value)" constraints.mjs
  1
  $ grep -Fc '$relation($e1, a, b) > 0 ? a : b' constraints.mjs
  1
  $ node --input-type=module -e '
  > import { max, insert, contains, Leaf } from "./constraints.mjs";
  > console.log(max(1n, 2n), max(2.5, 1.5), max("b", "a"), contains(insert(insert(Leaf, 3n), 1n), 1n), contains(insert(Leaf, 3n), 4n));
  > '
  2n 2.5 b true false

A use that does not meet a constraint is a type error.

  $ midnite run unmet.nite 2> unmet.txt
  [123]
  $ grep . unmet.txt
  unmet.nite:4:12: error: argument 1 of `max` must be a value whose type implements `Comparable`, but this is a Bool
   4 | main = max(True, False)
     |            ^^^^
  hint: there is no implementation of `Comparable` for `Bool`
  midnite: could not compile unmet.nite

The entry imports only `Report`. It can still sort opaque ranks, in
highest-first order, and encode them or whole lists of them. The same
function orders plain integers from lowest to highest.

  $ midnite check evidence/indirect.nite
  fun show(xs : List<a>) : Codec.Value where a : Codec.Encodable, a : Comparable
  main : List<Codec.Value>
  $ midnite run evidence/indirect.nite
  [Codec.Array([Codec.Number(4), Codec.Number(3), Codec.Number(1)]), Codec.Array([Codec.Number(1), Codec.Number(3), Codec.Number(4)]), Codec.Array([Codec.Number(3), Codec.Number(1), Codec.Number(4)])]
  $ midnite test evidence/indirect.nite
  The example of evidence/indirect.nite is `True`

An implementation can change the order of its prerequisites, supply one
at a concrete type or leave one unused. Functions passed as values, local
functions, recursive calls at new types and calls under a handler all use
implementations selected at the point of use.

  $ midnite run evidence/bindings.nite
  [True, True, True, True, True]
  $ midnite run evidence/functions.nite
  [True, True, True, True, True, True, True, True, True, True, True]

A constructor can have the name of a JavaScript global, such as `Error`. The
module exports it under its own name, and JavaScript keeps its global.

  $ midnite run globals.nite
  Error(7)
  $ midnite build globals.nite
  Compiled globals.nite to globals.mjs
  $ node --input-type=module -e '
  > import { Error as Failure, Fine, halve } from "./globals.mjs";
  > for (const value of [halve(8n), halve(7n), Failure(1n), Fine(2n)]) {
  >   console.log(value.$, value.$0);
  > }
  > console.log(new Error("still the global").message);
  > '
  Fine 4n
  Error 7n
  Error 1n
  Fine 2n
  still the global

The functions of `Int` and `Float` can be passed like any other.

  $ midnite run conversions.nite
  2728

A program can work with text and with lists. A String is joined to another
with `<>`, a list is taken apart with `match`, and a function over a list works
for a list of anything.

  $ midnite run greetings.nite
  hello, Ada; hello, stranger; hello, Grace!
  $ midnite check greetings.nite
  fun length(list : List<a>) : Int
  fun map(list : List<a>, f : (a) uses e -> b) uses e : List<b>
  fun contains?(list : List<a>, wanted : a) : Bool where a : Eq
  fun join(words : List<String>, separator : String) : String
  fun greeting(name : String) : String
  main : String

A `main` that is a String is printed as the text it is.

  $ midnite run text.nite
  café 😀
    a second line, with a "quote", a \ and a tab:	.

A String inside another value is printed the way it is written, and so is a
list.

  $ midnite run quoted.nite
  [Some("a \"quoted\" word"), Some("two\nlines, café"), Some(""), None]
  $ midnite run lists.nite
  Summary([1, 2, 3, 4], [[1.0, 2.5], []], ["7 and 2.0", "-1 and 0.30000000000000004"], True)
  $ midnite check lists.nite
  type Summary = Summary(List<Int>, List<List<Float>>, List<String>, Bool)
  fun push(list : List<a>, element : a) : List<a>
  fun append(a : List<a>, b : List<a>) : List<a>
  fun same(a : a, b : a) : Bool where a : Eq
  fun first(list : List<a>, otherwise : a) : a
  fun describe(n : Int, x : Float) : String
  main : Summary

In JavaScript a String is a string, and a list is a chain of cells, each built
like a value of a declared type: `::` carries the first element and the rest,
and `[]` carries nothing. Appending, comparing and printing go along a list in
a loop, so a long list is no deeper than a short one.

  $ midnite build lists.nite
  Compiled lists.nite to lists.mjs
  $ node --input-type=module -e '
  > import { push, append, same, first, describe } from "./lists.mjs";
  > const empty = { $: "[]" };
  > const digits = (_, value) => typeof value === "bigint" ? String(value) : value;
  > console.log(JSON.stringify(push(push(empty, 2n), 1n), digits), describe(3n, 4));
  > let long = empty;
  > for (let n = 0n; n < 200000n; n++) long = push(long, n);
  > console.log(first(append(long, long), -1n), same(append(long, long), append(long, long)), same(long, push(long, 0n)));
  > '
  {"$":"::","$0":"1","$1":{"$":"::","$0":"2","$1":{"$":"[]"}}} 3 and 4.0
  199999n true false
  $ midnite run long.nite
  True

Int operations that have no answer stop the program, and so does converting a
Float whose rounded value an Int cannot hold.

  $ node --input-type=module -e '
  > import { quotient, remainder, power, nearest, down } from "./integers.mjs";
  > const attempts = [
  >   () => quotient(1n, 0n),
  >   () => remainder(1n, 0n),
  >   () => power(2n, -1n),
  >   () => nearest(0 / 0),
  >   () => down(1e300),
  > ];
  > for (const attempt of attempts) {
  >   try { console.log(attempt()); } catch (error) { console.log(error.message); }
  > }
  > '
  division by zero
  mod by zero
  negative exponent
  cannot convert NaN to an Int
  cannot convert 1e+300 to an Int

Building writes an ES module next to the source file. Every top-level
declaration is exported, so other JavaScript can import it.

  $ midnite build math.nite
  Compiled math.nite to math.mjs
  $ cat math.mjs
  // Generated by the Midnite compiler. Do not edit.
  
  function $in_range(value) {
    return -9223372036854775808n <= value && value <= 9223372036854775807n;
  }
  
  function $checked(value) {
    if (!$in_range(value)) {
      throw new Error("integer overflow");
    }
    return value;
  }
  
  function square(n) {
    return $checked(n * n);
  }
  
  function factorial(n) {
    return n <= 1n ? 1n : $checked(n * factorial($checked(n - 1n)));
  }
  
  function sum_of_squares(a, b) {
    const a2 = square(a);
    const b2 = square(b);
    return $checked(a2 + b2);
  }
  
  const main = $checked(factorial(5n) + sum_of_squares(3n, 4n));
  
  export { square, factorial, sum_of_squares, main };
  $ node --input-type=module -e 'import { factorial, main } from "./math.mjs"; console.log(factorial(10n), main);'
  3628800n 145n

The output path can be chosen.

  $ midnite build logic.nite -o out.js
  Compiled logic.nite to out.js
  $ grep -c is_even out.js
  3

A directory on the way to it is made if it is not there, also for a program
of one file, which has no other module to write there. Nothing is made for a
program that does not compile.

  $ cat > one.nite << EOF
  > main = 1
  > EOF
  $ midnite build one.nite -o fresh/one.mjs
  Compiled one.nite to fresh/one.mjs
  $ midnite build one.nite -o a/b/one.mjs
  Compiled one.nite to a/b/one.mjs
  $ find fresh a -type f | LC_ALL=C sort
  a/b/one.mjs
  fresh/one.mjs
  $ node --input-type=module -e 'import { main } from "./a/b/one.mjs"; console.log(main);'
  1n
  $ midnite build type_error.nite -o absent/out.mjs 2> /dev/null
  [123]
  $ test -d absent
  [1]

A type error is reported with the offending source, and nothing is run.

  $ midnite run type_error.nite
  type_error.nite:2:6: error: the condition of an `if` must be a Bool, but this is an Int
  
   2 |   if n then 1 else 2
     |      ^
  
  midnite: could not compile type_error.nite
  [123]

Two definitions can share a line. The new one is underlined first.

  $ cat > shadow.nite <<'EOF'
  > fun process(items, count) = let count = List.length(items) in count
  > EOF
  $ midnite check shadow.nite 2> shadow.txt
  [123]
  $ grep . shadow.txt
  shadow.nite:1:33: error: `count` is already defined
   1 | fun process(items, count) = let count = List.length(items) in count
     |                                 ^^^^^
     |                    ^^^^^ defined here
  hint: give this definition a different name
  midnite: could not compile shadow.nite

A conflicting import points back to the name the first import brought in.

  $ cat > clash.nite <<'EOF'
  > import Int exposing (to_string)
  > import Float exposing (to_string)
  > main = 0
  > EOF
  $ midnite check clash.nite 2> clash.txt
  [123]
  $ grep . clash.txt
  clash.nite:2:24: error: `to_string` is already imported
   2 | import Float exposing (to_string)
     |                        ^^^^^^^^^
   1 | import Int exposing (to_string)
     |                      ^^^^^^^^^ imports `to_string` from `Int`
  hint: leave it out of this list and write `Float.to_string` for this one
  midnite: could not compile clash.nite

If the signature promises any type, show the constraint the comparison needs.

  $ cat > same.nite <<'EOF'
  > fun same(left : a, right : a) = left == right
  > EOF
  $ midnite check same.nite 2> same.txt
  [123]
  $ grep . same.txt
  same.nite:1:33: error: `a` can be any type, but `==` needs `Eq`
   1 | fun same(left : a, right : a) = left == right
     |                                 ^^^^
  hint: add `where a : Eq` to the signature of `same`
  midnite: could not compile same.nite

If the type is unknown, show an annotation for one side instead.

  $ midnite run compare.nite
  compare.nite:1:11: error: `==` needs a type for `a` in `Option<a>`
  
   1 | main = if None == None then 1 else 0
     |           ^^^^
  
  hint: give one side a type, for example `x : Option<Int> = None`, or use `match` instead
  
  midnite: could not compile compare.nite
  [123]

A `match` that leaves a case out is rejected, with a value that would get
past it.

  $ midnite run missing_case.nite
  missing_case.nite:4:3: error: this `match` does not cover every case: nothing matches `Dot`
  
   4 |   match shape with
     |   ^^^^^
  
  hint: add a branch for it, or finish with `| _ -> …` to match whatever is left
  
  midnite: could not compile missing_case.nite
  [123]

Brackets match a list of one length, so a `match` on a list needs a branch
with `::` or with a name to cover the longer ones.

  $ midnite run rest.nite
  rest.nite:2:3: error: this `match` does not cover every case: nothing matches `_ :: _ :: _`
  
   2 |   match list with
     |   ^^^^^
  
  hint: add a branch for it, or finish with `| _ -> …` to match whatever is left
  
  midnite: could not compile rest.nite
  [123]

An empty list at the top level needs an element type.

  $ midnite run empty.nite
  empty.nite:1:1: error: the empty list `empty` needs an element type
  
   1 | empty = []
     | ^^^^^
  
  hint: try `empty : List<Int> = []`, or write `[]` where you need it
  
  midnite: could not compile empty.nite
  [123]

Equality is unavailable even if only one constructor can hold a function.

  $ midnite run handlers.nite
  handlers.nite:3:45: error: `==` can't compare values of type `Handler`
  
   3 | fun same(a : Handler, b : Handler) : Bool = a == b
     |                                             ^
  
  hint: the `Handler` constructor can hold functions; compare their results instead
  
  midnite: could not compile handlers.nite
  [123]

A parse error can carry a hint.

  $ midnite build parse_error.nite
  parse_error.nite:3:13: error: expected `=` after `b`, but found `in`
  
   3 |     sum = a b
     |             ^
  
  hint: if `b` was meant to continue the expression before it, an operator or `,` is missing
  
  midnite: could not compile parse_error.nite
  [123]
  $ test -e parse_error.mjs
  [1]

Operators that Midnite spells differently are pointed out.

  $ midnite run slash.nite
  slash.nite:1:18: error: `/` is not an operator in Midnite; write `div` to divide Ints or `/.` to divide Floats
  
   1 | main : Float = 7 / 2
     |                  ^
  
  midnite: could not compile slash.nite
  [123]

So are strings and lists written the way another language writes them:
single quotes, a value put into a string, `+` to join two strings, semicolons
between the elements of a list and one colon in front of a list. A column
counts characters, so text that is not ASCII does not move the marker.

  $ midnite run quotes.nite
  quotes.nite:1:8: error: `'hello'` is not a string in Midnite; write `"hello"`, with double quotes
  
   1 | main = 'hello'
     |        ^^^^^^^
  
  midnite: could not compile quotes.nite
  [123]
  $ midnite run interpolation.nite
  interpolation.nite:3:16: error: `${` does not put a value into a string; join the parts with `<>`, as in `"hello, " <> name`, or write `\u{24}{` for the two characters themselves
  
   3 | main = "héllo, ${name}"
     |                ^^
  
  midnite: could not compile interpolation.nite
  [123]
  $ midnite run plus.nite
  plus.nite:3:8: error: `+` needs an Int on each side, but this is a String
  
   3 | main = "hello, " + name
     |        ^^^^^^^^^
  
  hint: `+` works on Ints; use `<>` to join Strings
  
  midnite: could not compile plus.nite
  [123]
  $ midnite run semicolons.nite
  semicolons.nite:1:10: error: the elements of a list are separated by `,`, not `;`
  
   1 | main = [1; 2; 3]
     |          ^
  
  hint: write a comma, as in `[1, 2, 3]`
  
  midnite: could not compile semicolons.nite
  [123]
  $ midnite run colon.nite
  colon.nite:4:22: error: `:` is not an operator in Midnite; write `::` to put an element in front of a list
  
   4 |   | x :: xs -> x * 2 : double(xs)
     |                      ^
  
  midnite: could not compile colon.nite
  [123]

So is a match written the way another language writes it.

  $ midnite run case_of.nite
  case_of.nite:2:3: error: `case` is not a keyword in Midnite; a match is written `match … with | pattern -> … end`
  
   2 |   case Some(1) of
     |   ^^^^
  
  midnite: could not compile case_of.nite
  [123]

A failure while the program runs is reported in one line.

  $ midnite run crash.nite
  runtime error: mod by zero
  midnite: the program exited with code 1
  [123]

A function that calls itself as the last thing it does is compiled to a loop,
so it goes round as often as it has to: ten million times here, and once for
each of a million elements. A function that is made in one turn of a loop
keeps what that turn gave it.

  $ midnite run loop.nite
  Summary(50000005000000, True, [13, 12, 11])

The loop is in the module, so it does not depend on what runs the module.

  $ midnite build loop.nite
  Compiled loop.nite to loop.mjs
  $ node --input-type=module -e '
  > import { sum_to } from "./loop.mjs";
  > console.log(sum_to.toString());
  > console.log(sum_to(1000000n, 0n));
  > '
  function sum_to(n, total) {
    while (true) {
      if (n === 0n) {
        return total;
      } else {
        const $next_n = $checked(n - 1n);
        total = $checked(total + n);
        n = $next_n;
        continue;
      }
    }
  }
  500000500000n

A function that calls itself and then does something with the answer goes as
deep as it is called. `midnite run` gives the program a stack that is large
enough for a million calls inside one another.

  $ midnite run deep.nite
  1000000

That stack has an end too, and reaching it is reported in one line as well.

  $ midnite run endless.nite
  runtime error: the recursion went too deep for the JavaScript stack
  midnite: the program exited with code 1
  [123]

A program can give its own values and functions the names that Node.js
defines globally, such as `console` and `process`. Printing `main` and
reporting a failure both still work.

  $ midnite run node_names.nite
  42
  $ midnite run node_names_crash.nite
  runtime error: mod by zero
  midnite: the program exited with code 1
  [123]

A program can be several files. A file that starts with a header is a module,
and a file reaches the names of a module it imports. A type that the import
lists is printed by its own name, and any other with its module in front.

  $ midnite run geometry/report.nite
  Report(UserId.UserId(7), [Circle(1.0), Rectangle(2.0, 3.0)], ["a circle", "a rectangle"], 9.0, True)
  $ midnite check geometry/report.nite
  type Report = Report(UserId.UserId, List<Shape>, List<String>, Float, Bool)
  owner : UserId.UserId
  shapes : List<Shape>
  drawing : Drawing.Drawing
  fun names(remaining : List<Shape>) : List<String>
  main : Report

A module is found beside the file that the command names, wherever the
command runs.

  $ (cd geometry && midnite run report.nite)
  Report(UserId.UserId(7), [Circle(1.0), Rectangle(2.0, 3.0)], ["a circle", "a rectangle"], 9.0, True)

Building writes a JavaScript module for each file. One module imports another
by the name of its file, and exports what its header exposes.

  $ mkdir out
  $ midnite build geometry/report.nite -o out/app.mjs
  Compiled geometry/report.nite to out/app.mjs
  $ ls out | LC_ALL=C sort
  Drawing.mjs
  Shape.mjs
  UserId.mjs
  app.mjs
  $ grep -e '^import' -e '^export' out/app.mjs out/Drawing.mjs out/Shape.mjs out/UserId.mjs
  out/app.mjs:import * as $Drawing from "./Drawing.mjs";
  out/app.mjs:import * as $Shape from "./Shape.mjs";
  out/app.mjs:import * as $UserId from "./UserId.mjs";
  out/app.mjs:export { Report, names, owner, shapes, drawing, main };
  out/Drawing.mjs:import * as $Shape from "./Shape.mjs";
  out/Drawing.mjs:import * as $UserId from "./UserId.mjs";
  out/Drawing.mjs:export { by, of_shapes, total_area, main };
  out/Shape.mjs:export { Circle, Rectangle, area, describe };
  out/UserId.mjs:export { from_int, to_int };
  $ node --input-type=module -e '
  > import { Circle, area } from "./out/Shape.mjs";
  > import * as Shape from "./out/Shape.mjs";
  > import { main } from "./out/app.mjs";
  > console.log(area(Circle(2)), Object.keys(Shape).join(" "), main.$);
  > '
  12 Circle Rectangle area describe Report

The module of the entry cannot take the place of another module's.

  $ midnite build geometry/report.nite -o out/shape.mjs
  midnite: out/shape.mjs is where the module `Shape` of this program goes; choose another name with -o
  [123]

A module can be checked, built and run on its own. `midnite check` lists what
it keeps private too, and `midnite run` prints the `main` that it exposes.

  $ midnite check geometry/Drawing.nite
  type Drawing = Drawing(UserId, List<Shape.Shape>)
  fun by(owner : UserId, shapes : List<Shape.Shape>) : Drawing
  fun of_shapes(drawing : Drawing) : List<Shape.Shape>
  fun total_area(drawing : Drawing) : Float
  fun sum(shapes : List<Shape.Shape>, total : Float) : Float
  main : Drawing
  $ midnite run geometry/Drawing.nite
  Drawing(UserId.UserId(1), [Shape.Circle(1.0)])
  $ midnite build geometry/Shape.nite -o out/alone.mjs
  Compiled geometry/Shape.nite to out/alone.mjs
  $ midnite run geometry/UserId.nite
  geometry/UserId.nite:13:1: error: this file has no `main`
  
   13 | 
      | ^
  
  hint: add an entry point, for example `main : Int = 42`, and list `main` in the header: `midnite run` uses the `main` that a module exposes
  
  midnite: could not compile geometry/UserId.nite
  [123]

What a module does not expose stays inside it: a value it keeps private, and
the constructors of a type it exposes by name only.

  $ midnite run geometry/private.nite
  geometry/private.nite:3:14: error: `Shape` does not expose `three`
  
   3 | main = Shape.three
     |              ^^^^^
  
  hint: `three` is private to `Shape`; to use it in another file, add it to the list in `module Shape exposing (…)`
  
  midnite: could not compile geometry/private.nite
  [123]
  $ midnite run geometry/opaque.nite
  geometry/opaque.nite:3:15: error: the constructor `UserId` is private to `UserId`
  
   3 | main = UserId.UserId(7)
     |               ^^^^^^
  
  hint: `UserId` exposes the type `UserId` without its constructors, so only `UserId` can build a value of it or take one apart; use the functions that `UserId` exposes for that
  
  midnite: could not compile geometry/opaque.nite
  [123]

An error in a module is reported with the source of its own file.

  $ midnite run broken/main.nite
  broken/Wrong.nite:5:16: error: argument 1 of `double` must be an Int, but this is a String
  
   5 | limit = double("ten")
     |                ^^^^^
  
  midnite: could not compile broken/main.nite
  [123]
  $ test -e broken/main.mjs
  [1]

A module that is not there is reported with where it would be, and so is a
file whose name differs only in its capitals.

  $ midnite run geometry/missing.nite
  geometry/missing.nite:1:8: error: there is no module named `Colour`
  
   1 | import Colour
     |        ^^^^^^
  
  hint: it would be the file `geometry/Colour.nite`: a module is looked for in the directory of the file that the command names
  
  midnite: could not compile geometry/missing.nite
  [123]
  $ midnite run casing/main.nite
  casing/main.nite:1:8: error: there is no module named `Shape`
  
   1 | import Shape
     |        ^^^^^
  
  hint: there is a file `casing/shape.nite`, but a module has the name of its file letter for letter: rename the file to `Shape.nite`
  
  midnite: could not compile casing/main.nite
  [123]

A file with no header cannot be imported, a header has to name its file, and
two modules cannot import each other.

  $ midnite run broken/uses_plain.nite
  broken/uses_plain.nite:1:8: error: `broken/Plain.nite` has no header, so it cannot be imported
  
   1 | import Plain
     |        ^^^^^
  
  hint: a file that others import starts with what it exposes: add `module Plain exposing (…)` as its first line
  
  midnite: could not compile broken/uses_plain.nite
  [123]
  $ midnite run broken/misnamed.nite
  broken/Named.nite:1:8: error: this header names the module `Name`, but the file is `Named.nite`
  
   1 | module Name exposing (name)
     |        ^^^^
  
  hint: a module has the name of its file: write `module Named`, or rename the file to `Name.nite`
  
  midnite: could not compile broken/misnamed.nite
  [123]
  $ midnite run broken/cycle.nite
  broken/Pong.nite:3:8: error: this import closes a cycle: `Ping` imports `Pong` and `Pong` imports `Ping`
  
   3 | import Ping
     |        ^^^^
  
  hint: modules cannot import each other: declare what needs each other in one module, or move what both need into a module that both import
  
  midnite: could not compile broken/cycle.nite
  [123]

The standard library comes with the compiler. `Option` and `Result` are in
every file without an import, and a function of `Int` or `Float` is written
with its module in front.

  $ midnite run library/halves.nite
  Summary(Ok(4), Err("7 is odd"), Some(3.0), None)
  $ midnite check library/halves.nite
  type Summary = Summary(Result<Int, String>, Result<Int, String>, Option<Float>, Option<Float>)
  fun half(n : Int) : Result<Int, String>
  fun first(list : List<a>) : Option<a>
  fun or_zero(result : Result<Int, a>) : Int
  main : Summary

An import of one of those modules adds names that are then written on their
own. Without one, a program is free to use such a name for something else.

  $ midnite run library/listed.nite
  33
  $ midnite run library/rounding.nite
  3

Building writes the modules of the standard library that the program builds
values with into `midnite`, beside the output. A function that the compiler
supplies is compiled where it is called, so `Int` has no file.

  $ mkdir halves
  $ midnite build library/halves.nite -o halves/halves.mjs
  Compiled library/halves.nite to halves/halves.mjs
  $ find halves -type f | LC_ALL=C sort
  halves/halves.mjs
  halves/midnite/Option.mjs
  halves/midnite/Result.mjs
  $ grep -e '^import' -e '^export' halves/halves.mjs halves/midnite/Option.mjs halves/midnite/Result.mjs
  halves/halves.mjs:import * as $Option from "./midnite/Option.mjs";
  halves/halves.mjs:import * as $Result from "./midnite/Result.mjs";
  halves/halves.mjs:export { Summary, half, first, or_zero, main };
  halves/midnite/Option.mjs:export { Some, None, with_default, map, and_then };
  halves/midnite/Result.mjs:export { Ok, Err, with_default, map, and_then, map_error };
  $ node --input-type=module -e '
  > import { half, first, or_zero } from "./halves/halves.mjs";
  > import { Ok, Err } from "./halves/midnite/Result.mjs";
  > const digits = (_, value) => typeof value === "bigint" ? String(value) : value;
  > console.log(JSON.stringify([half(8n), half(7n), first(Err("no")), or_zero(Ok(5n))], digits));
  > '
  [{"$":"Ok","$0":"4"},{"$":"Err","$0":"7 is odd"},{"$":"Some","$0":"no"},"5"]

A program that builds no value of those types is still one file.

  $ mkdir listed
  $ midnite build library/listed.nite -o listed/listed.mjs
  Compiled library/listed.nite to listed/listed.mjs
  $ find listed -type f | LC_ALL=C sort
  listed/listed.mjs

The output cannot have the name of that directory.

  $ midnite build library/halves.nite -o halves/midnite
  midnite: halves/midnite is where the modules of the standard library go; choose another name with -o
  [123]

A function of the standard library is not in scope without its module, an
import that adds nothing is left out, and a name that every file has cannot be
declared again.

  $ midnite run library/flat.nite
  library/flat.nite:1:8: error: there is no function named `round` in scope
  
   1 | main = round(2.5)
     |        ^^^^^
  
  hint: `Float` exposes `round`: write `Float.round`, or list it in the import, as in `import Float exposing (round)`
  
  midnite: could not compile library/flat.nite
  [123]
  $ midnite run library/redundant.nite
  library/redundant.nite:1:8: error: `Float` is imported in every file
  
   1 | import Float
     |        ^^^^^
  
  hint: leave this line out; to use a name of `Float` without the module in front, list it, as in `import Float exposing (ceiling)`
  
  midnite: could not compile library/redundant.nite
  [123]
  $ midnite run library/taken.nite
  library/taken.nite:1:19: error: the constructor `Ok` is already defined
  
   1 | type Validation = Ok | Invalid(String)
     |                   ^^
  
  hint: `Ok` is a constructor of `Result`, a type of the standard library that every file has without an import; give this one another name
  
  midnite: could not compile library/taken.nite
  [123]

The functions over lists and strings are in `List` and `String`, which every
file has as well. A function that may have no answer gives an `Option`.

  $ midnite run library/lists.nite
  Report([[1, 4, 9, 16, 25, 36, 49, 64, 81, 100], [2, 4, 6, 8, 10], [10, 9, 8, 7, 6, 5, 4, 3, 2, 1], [1, 2, 3], [8, 9, 10], [], [], [1, 2, 3], [], [-1, 0, 1]], [Some(1), Some(10), Some(2), Some(1), Some(10), None, None, Some(5), None, None], [False, True, True, False, True, False, False, True], [10, 0, 55], ["1, 2, 3, 4, 5, 6, 7, 8, 9, 10", "only", "", ">abc"])
  $ midnite check library/lists.nite
  type Report = Report(List<List<Int>>, List<Option<Int>>, List<Bool>, List<Int>, List<String>)
  numbers : List<Int>
  fun even?(n : Int) : Bool
  fun squares(list : List<Int>) : List<Int>
  fun second(list : List<a>) : Option<a>
  fun has_both?(list : List<a>, one : a, other : a) : Bool where a : Eq
  main : Report
  $ midnite run library/strings.nite
  yes no yes yes yes no yes no yes no yes yes
  =-=-=-=-=

A `Char` is one character, written between single quotes. `midnite run`
prints one the way it is written, also when it is all there is to print, and
`Int.to_char` has no character for a number that is not one's.

  $ midnite run library/chars.nite
  Report(codes = [44, 39, 128512], chars = ['a', 'é', '\n', '\t', '\'', '\\', '"', '\u{7}', '😀'], made = [Some('a'), Some('é'), None, None, None], text = "a!😀", same = True)
  $ midnite check library/chars.nite
  type Report = Report(codes : List<Int>, chars : List<Char>, made : List<Option<Char>>, text : String, same : Bool)
  comma : Char
  quote : Char
  smile : Char
  fun code(char : Char) : Int
  fun shout(char : Char) : String
  main : Report
  $ cat > letter.nite << EOF
  > main = '\u{e9}'
  > EOF
  $ midnite run letter.nite
  'é'

In JavaScript a `Char` is the number of its character, so two of them are
compared as numbers are, and `Char.to_int` converts that number to a bigint.

  $ midnite build library/chars.nite -o chars/chars.mjs
  Compiled library/chars.nite to chars/chars.mjs
  $ grep -e '^const [a-z]' -e 'return.*char' chars/chars.mjs
    return BigInt(char);
    return String.fromCodePoint(char) + "!";
  const comma = 44;
  const quote = 39;
  const smile = 128512;
  const main = Report($list([code(comma), code(quote), code(smile)]), $list([97, 233, 10, 9, quote, 92, 34, 7, smile]), $list([$Int.to_char(97n), $Int.to_char(233n), $Int.to_char($checked(-1n)), $Int.to_char(55296n), $Int.to_char(1114112n)]), shout(97) + String.fromCodePoint(smile), comma === 44 && quote !== comma);
  $ find chars -type f | LC_ALL=C sort
  chars/chars.mjs
  chars/midnite/Int.mjs
  chars/midnite/Option.mjs

A `Char` is exactly one character, so none between the quotes is an error.
More than one is still how another language writes a string.

  $ cat > several.nite << EOF
  > main = ['a', '']
  > EOF
  $ midnite run several.nite
  several.nite:1:14: error: `''` holds no character, and a Char is exactly one; the empty String is `""`
  
   1 | main = ['a', '']
     |              ^^
  
  midnite: could not compile several.nite
  [123]

A `Char` can be a pattern, and two of them have an order, the one of their
numbers. `Char.digit?` and `Char.whitespace?` say what a `Char` is.

  $ midnite run library/letters.nite
  Pair(["a space", "the end of a line", "a digit", "a small letter", "white space", "white space", "something else", "something else"], 'z')
  $ midnite check library/letters.nite
  fun kind(char : Char) : String
  fun largest(a : a, b : a) : a where a : Comparable
  kinds : List<String>
  main : Pair<List<String>, Char>

In JavaScript a `Char` pattern tests the number, and `<=` is JavaScript's own.

  $ midnite build library/letters.nite -o letters/letters.mjs
  Compiled library/letters.nite to letters/letters.mjs
  $ grep -e 'char [=<]' letters/letters.mjs
    if (char === 32) {
    } else if (char === 10) {
      return $Char.digit$q(char) ? "a digit" : 97 <= char && char <= 122 ? "a small letter" : $Char.whitespace$q(char) ? "white space" : "something else";

No list of characters covers every `Char`, and a range is not a pattern.

  $ cat > vowel.nite << EOF
  > fun vowel?(char) =
  >   match char with
  >   | 'a' -> True
  >   | 'e' -> True
  >   end
  > main = vowel?('a')
  > EOF
  $ midnite run vowel.nite
  vowel.nite:2:3: error: this `match` does not cover every case: nothing matches `'b'`
  
   2 |   match char with
     |   ^^^^^
  
  hint: no list of characters covers every Char; match the rest with a name or with `_`, as in `| _ -> …`
  
  midnite: could not compile vowel.nite
  [123]
  $ cat > small.nite << EOF
  > fun small?(char) =
  >   match char with
  >   | 'a'..'z' -> True
  >   | _ -> False
  >   end
  > main = small?('a')
  > EOF
  $ midnite run small.nite
  small.nite:3:5: error: a range cannot be a pattern
  
   3 |   | 'a'..'z' -> True
     |     ^^^^^^^^
  
  hint: match a name and compare it in the branch, as in `| c -> if 'a' <= c and c <= 'z' then … else …`
  
  midnite: could not compile small.nite
  [123]

What takes a `String` apart counts characters: `String.length`, `String.at`,
`String.take` and `String.drop` as their twins of `List` count elements, and
the two pads. `String.to_list` gives the characters as a list, and
`List.to_string` makes a `String` of one.

  $ midnite run library/counting.nite
  Pair(["******", "desserts", "dni", "Ada......12", "Grace.....7", "b😀a"], Pair([3, 2, 0], [Some('😀'), Some('b'), None, None]))
  $ midnite check library/counting.nite
  fun stars(password : String) : String
  fun backwards(text : String) : String
  fun middle(text : String) : String
  fun row(name : String, score : Int) : String
  smile : String
  main : Pair<List<String>, Pair<List<Int>, List<Option<Char>>>>

A character is one however many units JavaScript stores it in, so what counts
them is a helper that walks the `String`.

  $ midnite build library/counting.nite -o counting/counting.mjs
  Compiled library/counting.nite to counting/counting.mjs
  $ grep -A 1 -e '^function [a-z]' counting/counting.mjs | grep return
    return $String.repeat("*", $length(password));
    return $List.to_string($List.reverse($list(Array.from(text, (char) => char.codePointAt(0)))));
    return $take($drop(text, 2n), 3n);
    return $String.pad_end(name, 7n, 46) + $String.pad_start(String(score), 4n, 46);
  $ grep -A 6 -e '^function .length' counting/counting.mjs
  function $length(text) {
    let count = 0;
    for (const _ of text) {
      count++;
    }
    return BigInt(count);
  }
  $ find counting -type f | LC_ALL=C sort
  counting/counting.mjs
  counting/midnite/Function.mjs
  counting/midnite/List.mjs
  counting/midnite/Option.mjs
  counting/midnite/Order.mjs
  counting/midnite/Pair.mjs
  counting/midnite/String.mjs

A `String` is not a list, and neither has methods.

  $ cat > size.nite << EOF
  > main = List.length("abc")
  > EOF
  $ midnite run size.nite
  size.nite:1:20: error: argument 1 of `List.length` must be a List<a>, but this is a String
  
   1 | main = List.length("abc")
     |                    ^^^^^
  
  hint: `List.length` takes a List<a>; for a String, use `String.length(…)`
  
  midnite: could not compile size.nite
  [123]
  $ cat > method.nite << EOF
  > fun long?(text : String) = text.length > 80
  > main = long?("abc")
  > EOF
  $ midnite run method.nite
  method.nite:1:33: error: `text` is a String, not a record
  
   1 | fun long?(text : String) = text.length > 80
     |                                 ^^^^^^
  
  hint: write `String.length(text)` or `text |> String.length()`
  
  midnite: could not compile method.nite
  [123]
  $ cat > slice.nite << EOF
  > main = String.slice("midnite", 2, 5)
  > EOF
  $ midnite run slice.nite
  slice.nite:1:15: error: the module `String` has no value named `slice`
  
   1 | main = String.slice("midnite", 2, 5)
     |               ^^^^^
  
  hint: there is no slice: drop what comes before the part and take the part, as in `text |> String.drop(~count = 2) |> String.take(~count = 3)` for the three characters from position 2 on
  
  midnite: could not compile slice.nite
  [123]

`String.split` gives the parts of a `String` between the places where a
separator is found, one more than the times it is found, and `List.join`
undoes it. `String.replace` is the two together, and the three that trim take
white space off the ends.

  $ midnite run library/scores.nite
  Pair("Ada......12\nGrace.....7\nnot an entry: nobody\nnot an entry: Lin: 3: 4", Pair([["a", "b", "", "c"], [""], ["", "a"], ["", "a", "😀", "b", ""]], ["a+b+c", "-a-b-c-", "5 $&", "a  |", "  a|", "a b"]))
  $ midnite check library/scores.nite
  type Entry = Entry(name : String, score : String)
  fun parse(line : String) : Option<Entry>
  fun row(entry : Entry) : String
  fun show(line : String) : String
  table : String
  main : Pair<String, Pair<List<List<String>>, List<String>>>

White space is the 25 characters that `Char.whitespace?` says, for the
functions that trim as well: the program asks about every character there is.

  $ midnite run library/whitespace.nite
  Pair(True, 25)

In JavaScript a split is JavaScript's own but for the empty separator, and a
trim goes by the white space of Midnite and not by JavaScript's.

  $ midnite build library/scores.nite -o scores/scores.mjs
  Compiled library/scores.nite to scores/scores.mjs
  $ grep -A 2 -e '^function .split' scores/scores.mjs
  function $split(text, separator) {
    return $list(separator === "" ? ["", ...text, ""] : text.split(separator));
  }
  $ grep -e '^const table' scores/scores.mjs
  const table = $List.join($List.map($split(" Ada : 12\nGrace:7\nnobody\nLin: 3: 4", "\n"), show), "\n");
  $ grep -A 1 -e 'function replace' scores/midnite/String.mjs
  function replace(text, each, by) {
    return $List.join($split(text, each), by);
  $ grep -A 1 -e 'function trim(' scores/midnite/String.mjs
  function trim(text) {
    return $trim_end($trim_start(text));

What another language calls one of them, or one of their arguments, is an
error that names it.

  $ cat > swap.nite << EOF
  > main = String.replace("a-b", ~each = "-", ~with = "+")
  > EOF
  $ midnite run swap.nite
  swap.nite:1:44: error: `with` is a reserved word, so no argument is given by that name
  
   1 | main = String.replace("a-b", ~each = "-", ~with = "+")
     |                                            ^^^^
  
  hint: `String.replace` takes what it puts in as `~by`: `String.replace(text, ~each = "a", ~by = "b")`
  
  midnite: could not compile swap.nite
  [123]
  $ cat > lines.nite << EOF
  > main = String.lines("a\nb")
  > EOF
  $ midnite run lines.nite
  lines.nite:1:15: error: the module `String` has no value named `lines`
  
   1 | main = String.lines("a\nb")
     |               ^^^^^
  
  hint: split the text where a line ends: `String.split(text, ~separator = "\n")`
  
  midnite: could not compile lines.nite
  [123]

`String.to_upper` and `String.to_lower` use Unicode's default mappings,
including expansions and the final form of Greek sigma.

  $ midnite run library/casing.nite
  Cases(upper = ["", "STRASSE", "FFI", "II", "ĀĀĂĂ", "CAFÉ😀"], lower = ["", "i", "āāăă", "σ", "σσς", "a σ", "a'ς!", "aσ'b", "aς😀b"], marks = True, supplementary = True, unicode_18 = True)
  $ cat > shout.nite << EOF
  > main = String.upcase("a")
  > EOF
  $ midnite run shout.nite
  shout.nite:1:15: error: the module `String` has no value named `upcase`
  
   1 | main = String.upcase("a")
     |               ^^^^^^
  
  hint: the function is `String.to_upper`
  
  midnite: could not compile shout.nite
  [123]

`String.to_int` and `String.to_float` read a number from a `String`, and each
is `None` for a text that does not write one: nothing around the number is
skipped, and nothing but the digits `0` to `9` is a digit.

  $ midnite run library/numbers.nite
  Pair([Some(30), None, None], Pair([Some(42), Some(-7), Some(7), None, None, None, None, None, None, None, None, None, None, None, None, None, None, None, None, None, None], [Some(42.0), Some(-7.0), Some(7.0), Some(2.5), Some(1000.0), Some(1000.0), None, None, None, None, None, None, None, None, None, None, None, None, None, None, None]))
  $ midnite check library/numbers.nite
  fun third_number(line : String) : Option<Int>
  texts : List<String>
  main : Pair<List<Option<Int>>, Pair<List<Option<Int>>, List<Option<Float>>>>

Both endpoints read back, even after many leading zeros. A number one
past either endpoint, or a text of thousands of significant digits, gives
`None`.

  $ midnite run library/limits.nite
  Pair(Pair(True, True), Pair([Some(9223372036854775807), Some(-9223372036854775808), None, None, None, Some(0)], [None, Some(0.0), Some(0.0), Some(0.1)]))

`List.range` stops before it would step below the smallest Int. A short
string can have an extreme width or index without overflowing either.

  $ midnite run library/count_limits.nite
  Report(ranges = [[-9223372036854775808], [-9223372036854775808, -9223372036854775807], [9223372036854775807], []], lengths = [2, 3], positions = [None, None, None, None], cuts = ["a😀", "", "", "a😀"], pads = ["a", "b"], characters = [None, None, Some('😀')])

With the functions that split, trim and pad, the two read a text line by line
and write it out again.

  $ midnite run library/entries.nite
  Ada......12
  Grace.....7
  not an entry: nobody
  not an entry: Lin: x
  $ midnite check library/entries.nite
  type Entry = Entry(name : String, score : Int)
  fun parse(line : String) : Option<Entry>
  fun row(entry : Entry) : String
  fun show(line : String) : String
  main : String

Both JavaScript readers take more than Midnite does. Check the spelling
before either one reads the text.

  $ midnite build library/numbers.nite -o numbers/numbers.mjs
  Compiled library/numbers.nite to numbers/numbers.mjs
  $ grep -A 2 -e '^function .is_' numbers/midnite/String.mjs
  function $is_int(text) {
    return /^-?0*[0-9]{1,19}$/.test(text) && $in_range(BigInt(text));
  }
  --
  function $is_float(text) {
    return /^-?[0-9]+(\.[0-9]+)?([eE][+-]?[0-9]+)?$/.test(text) && Number.isFinite(Number(text));
  }
  $ grep -A 1 -e '^function to_' numbers/midnite/String.mjs
  function to_int(text) {
    return $is_int(text) ? $Option.Some(BigInt(text)) : $Option.None;
  --
  function to_float(text) {
    return $is_float(text) ? $Option.Some(Number(text)) : $Option.None;

A name that another language has for one of them is an error that names it,
and a literal in quotes where a number is needed is told to lose them.

  $ cat > parse.nite << EOF
  > main = Int.parse("5")
  > EOF
  $ midnite run parse.nite
  parse.nite:1:12: error: the module `Int` has no value named `parse`
  
   1 | main = Int.parse("5")
     |            ^^^^^
  
  hint: the function is `String.to_int`
  
  midnite: could not compile parse.nite
  [123]
  $ cat > global.nite << EOF
  > main = parseFloat("2.5")
  > EOF
  $ midnite run global.nite
  global.nite:1:8: error: there is no function named `parseFloat` in scope
  
   1 | main = parseFloat("2.5")
     |        ^^^^^^^^^^
  
  hint: the function is `String.to_float`
  
  midnite: could not compile global.nite
  [123]
  $ cat > in_quotes.nite << EOF
  > main = Float.round("2.5")
  > EOF
  $ midnite run in_quotes.nite
  in_quotes.nite:1:20: error: argument 1 of `Float.round` must be a Float, but this is a String
  
   1 | main = Float.round("2.5")
     |                    ^^^^^
  
  hint: a Float is written without quotes: `2.5`
  
  midnite: could not compile in_quotes.nite
  [123]
  $ cat > twice.nite << EOF
  > main = String.to_int(5)
  > EOF
  $ midnite run twice.nite
  twice.nite:1:22: error: argument 1 of `String.to_int` must be a String, but this is an Int
  
   1 | main = String.to_int(5)
     |                      ^
  
  hint: this is already an Int, so there is nothing to convert
  
  midnite: could not compile twice.nite
  [123]

A pattern matches the start of a `String`: a literal, `<>`, and a name for
what follows, which may be nothing. It nests inside other patterns, and binds
more tightly than `::`.

  $ midnite run library/commands.nite
  Pair(42, Pair(["verbose", "", "out"], ["42", "", "?", "", "😀!", "only a smile", "é", ""]))
  $ midnite check library/commands.nite
  fun amount(text : String) : Int
  fun step(total : Int, command : String) : Int
  fun flags(arguments : List<String>) : List<String>
  fun id(field : Option<String>) : String
  fun after_smile(text : String) : String
  main : Pair<Int, Pair<List<String>, List<String>>>

In JavaScript the test is `startsWith`, and the rest is cut after the UTF-16
units of the literal, which the compiler counts.

  $ midnite build library/commands.nite -o commands/commands.mjs
  Compiled library/commands.nite to commands/commands.mjs
  $ grep -B 1 -A 2 -e 'startsWith' commands/commands.mjs
  function step(total, command) {
    if (command.startsWith("add ")) {
      const text = command.slice(4);
      return $checked(total + amount(text));
    } else if (command.startsWith("sub ")) {
      const text = command.slice(4);
      return $checked(total - amount(text));
  --
        return $empty;
      } else if (arguments$.$ === "::" && arguments$.$0.startsWith("--")) {
        const flag = arguments$.$0.slice(2);
        const rest = arguments$.$1;
  --
  function id(field) {
    if (field.$ === "Some" && field.$0.startsWith("id:")) {
      const number = field.$0.slice(3);
      return number;
  --
  function after_smile(text) {
    if (text.startsWith("😀é")) {
      const rest = text.slice(3);
      return rest;
    } else if (text.startsWith("😀")) {
      return "only a smile";
    } else {

A branch under a shorter start that it has can never be chosen, no list of
starts covers every `String`, and only a literal can stand on the left.

  $ cat > scheme.nite << EOF
  > fun scheme(url) =
  >   match url with
  >   | "http" <> _ -> "web"
  >   | "https:" <> _ -> "safe web"
  >   | _ -> "other"
  >   end
  > main = scheme("https://midnite.dev")
  > EOF
  $ midnite run scheme.nite 2> scheme.txt
  [123]
  $ grep . scheme.txt
  scheme.nite:4:5: error: this branch can never be chosen
   4 |   | "https:" <> _ -> "safe web"
     |     ^^^^^^^^^^^^^
   3 |   | "http" <> _ -> "web"
     |     ^^^^^^^^^^^ already matches everything this pattern matches
  hint: put the more specific pattern first
  midnite: could not compile scheme.nite
  $ cat > starts.nite << EOF
  > fun kind(line) =
  >   match line with
  >   | "#" <> _ -> "a comment"
  >   | "-" <> _ -> "an item"
  >   end
  > main = kind("# a")
  > EOF
  $ midnite run starts.nite
  starts.nite:2:3: error: this `match` does not cover every case: nothing matches `""`
  
   2 |   match line with
     |   ^^^^^
  
  hint: no list of strings covers every String; match the rest with a name or with `_`, as in `| _ -> …`
  
  midnite: could not compile starts.nite
  [123]
  $ cat > ending.nite << EOF
  > fun source?(file) =
  >   match file with
  >   | name <> ".nite" -> True
  >   | _ -> False
  >   end
  > main = source?("main.nite")
  > EOF
  $ midnite run ending.nite
  ending.nite:3:5: error: only a String literal can stand on the left of `<>` in a pattern
  
   3 |   | name <> ".nite" -> True
     |     ^^^^
  
  hint: a name there has nowhere to stop: `"http:" <> rest` matches a String that starts with `http:`; `String.ends_with?(text, ~suffix = ".nite")` asks about the end of one
  
  midnite: could not compile ending.nite
  [123]
  $ cat > joined.nite << EOF
  > fun local?(url) =
  >   match url with
  >   | "http:" <> "//localhost" <> _ -> True
  >   | _ -> False
  >   end
  > main = local?("http://localhost:8000")
  > EOF
  $ midnite run joined.nite
  joined.nite:3:5: error: two literals that are joined in a pattern are written as one
  
   3 |   | "http:" <> "//localhost" <> _ -> True
     |     ^^^^^^^^^^^^^^^^^^^^^^^^
  
  hint: write `"http://localhost" <> _`
  
  midnite: could not compile joined.nite
  [123]

Two `String`s have an order: that of the first characters in which they
differ, by their numbers, with a `String` that another starts with before it.
A function that is generic in what it compares takes `String`s, and is the same
function for numbers.

  $ midnite run library/order.nite
  Pair(Pair(["peach", "Zebra", "a"], [True, False, False]), Pair([[True, True, False, False], [False, True, False, True], [False, False, True, True], [True, True, False, False], [False, True, True]], [[True, True, False, False], [False, False, True, True], [False, False, False, False], [False, True, False, True]]))
  $ midnite check library/order.nite
  fun first_of(a : a, b : a) : a where a : Comparable
  fun small?(c : Char) : Bool
  fun snake_case?(name : String) : Bool
  fun order(a : a, b : a) : List<Bool> where a : Comparable
  nan : Float
  main : Pair<Pair<List<String>, List<Bool>>, Pair<List<List<Bool>>, List<List<Bool>>>>

JavaScript orders two strings by their UTF-16 units, which puts a character
above `\u{FFFF}` before some that are below it, so `<` on two `String`s is a
helper that goes by characters. On numbers it stays JavaScript's own.

  $ midnite build library/order.nite -o order/order.mjs
  Compiled library/order.nite to order/order.mjs
  $ grep -A 11 -e '^function .compare' order/order.mjs
  function $compare(a, b) {
    if (typeof a !== "string") {
      return a < b ? -1 : a > b ? 1 : a === b ? 0 : NaN;
    }
    const length = Math.min(a.length, b.length);
    for (let index = 0; index < length; index++) {
      if (a.charCodeAt(index) !== b.charCodeAt(index)) {
        return a.codePointAt(index) - b.codePointAt(index);
      }
    }
    return a.length - b.length;
  }
  $ grep -A 2 -e '^function first_of' -e '^function small' order/order.mjs
  function first_of($e1, a, b) {
    return $relation($e1, a, b) < 0 ? a : b;
  }
  --
  function small$q(c) {
    return 97 <= c && c <= 122;
  }

The four operators say about two `String`s what the order of their characters
says, also where JavaScript's own order differs: the program asks about every
two of 57 `String`s.

  $ midnite run library/agree.nite
  Pair(True, 3249)

A list of `String`s has no built-in order.

  $ cat > lists_order.nite << EOF
  > main = ["a", "b"] < ["a", "c"]
  > EOF
  $ midnite run lists_order.nite
  lists_order.nite:1:8: error: `<` needs a type that implements `Comparable`, but this is a List<String>
  
   1 | main = ["a", "b"] < ["a", "c"]
     |        ^^^^^^^^^^
  
  hint: to order two lists, take them apart with `match` and compare what is inside
  
  midnite: could not compile lists_order.nite
  [123]

What a function of the library works on comes first, and every other value
is given by name, so a call says what each of them is.

  $ cat > range.nite << EOF
  > main = List.range(1, 5)
  > EOF
  $ midnite run range.nite
  range.nite:1:22: error: the argument `through` of `List.range` is passed by name
  
   1 | main = List.range(1, 5)
     |                      ^
  
  hint: write `~through = …`
  
  midnite: could not compile range.nite
  [123]

A `|>` passes the value before it to the call after it, as the first argument
of that call, so a chain of calls reads from the top down. An argument with a
name keeps its name.

  $ midnite run library/pipes.nite
  2, 4, 6; 13; 1000000; two
  $ midnite check library/pipes.nite
  fun even?(n : Int) : Bool
  fun adder(n : Int) : (Int) -> Int
  fun evens(numbers : List<Int>) : String
  fun count(list : List<a>, so_far : Int) : Int
  main : String

The JavaScript is that of the calls, one inside the next, and a function that
calls itself through a pipe as the last thing it does goes round a loop.

  $ midnite build library/pipes.nite -o pipes/pipes.mjs
  Compiled library/pipes.nite to pipes/pipes.mjs
  $ grep -A 2 "^function evens" pipes/pipes.mjs
  function evens(numbers) {
    return $List.join($List.map($List.take($List.filter(numbers, even$q), 3n), (x) => String(x)), ", ");
  }
  $ grep -A 11 "^function count" pipes/pipes.mjs
  function count(list, so_far) {
    while (true) {
      if (list.$ === "[]") {
        return so_far;
      } else {
        const rest = list.$1;
        list = rest;
        so_far = $checked(so_far + 1n);
        continue;
      }
    }
  }

The call after `|>` needs parentheses, even with no other arguments.

  $ cat > bare.nite << EOF
  > main = [1, 2, 3] |> List.length
  > EOF
  $ midnite run bare.nite
  bare.nite:1:21: error: `List.length` needs parentheses after `|>`
  
   1 | main = [1, 2, 3] |> List.length
     |                     ^^^^^^^^^^^
  
  hint: write `[1, 2, 3] |> List.length()`; the pipe supplies the first argument
  
  midnite: could not compile bare.nite
  [123]

Show how to put the pipeline in parentheses before adding to its result.

  $ cat > after.nite << EOF
  > main = [1, 2, 3] |> List.length() + 1
  > EOF
  $ midnite run after.nite
  after.nite:1:21: error: `|>` needs a call on the right, not `List.length() + 1`
  
   1 | main = [1, 2, 3] |> List.length() + 1
     |                     ^^^^^^^^^^^^^^^^^
  
  hint: put the pipeline in parentheses before `+`: `([1, 2, 3] |> List.length()) + 1`
  
  midnite: could not compile after.nite
  [123]

A message counts the value before the `|>` among the arguments, and says that
it is there.

  $ cat > passes.nite << EOF
  > main = [1, 2, 3] |> List.length(1)
  > EOF
  $ midnite run passes.nite
  passes.nite:1:21: error: `List.length` takes 1 argument, but this call passes 2: the value before the `|>` and 1 between the parentheses
  
   1 | main = [1, 2, 3] |> List.length(1)
     |                     ^^^^^^^^^^^^^^
  
  midnite: could not compile passes.nite
  [123]

What other languages write for a pipe is an error that says what to write
here: a `|` on its own, a method, a function applied with an operator, and
two functions made into one.

  $ cat > bar.nite << EOF
  > main = [1, 2, 3] | List.length()
  > EOF
  $ midnite run bar.nite
  bar.nite:1:18: error: `|` is not an operator in Midnite; write `|>` to pass a value to a function, or `or` between two Bools
  
   1 | main = [1, 2, 3] | List.length()
     |                  ^
  
  midnite: could not compile bar.nite
  [123]
  $ cat > method.nite << EOF
  > numbers = [1, 2, 3]
  > 
  > main = numbers.take(2)
  > EOF
  $ midnite run method.nite
  method.nite:3:16: error: `numbers` is a List<Int>, not a record
  
   3 | main = numbers.take(2)
     |                ^^^^
  
  hint: write `List.take(numbers, ~count = 2)` or `numbers |> List.take(~count = 2)`
  
  midnite: could not compile method.nite
  [123]
  $ cat > applied.nite << EOF
  > fun double(n) = n * 2
  > 
  > main = double <| 3
  > EOF
  $ midnite run applied.nite
  applied.nite:3:15: error: `<|` is not an operator in Midnite; write the call with its parentheses, as in `f(x)`
  
   3 | main = double <| 3
     |               ^^
  
  midnite: could not compile applied.nite
  [123]
  $ cat > composed.nite << EOF
  > fun double(n) = n * 2
  > 
  > fun negate(n) = 0 - n
  > 
  > main = List.map([1, 2, 3], double >> negate)
  > EOF
  $ midnite run composed.nite
  composed.nite:5:35: error: `>>` is not an operator in Midnite
  
   5 | main = List.map([1, 2, 3], double >> negate)
     |                                   ^^
  
  hint: no operator makes one function of two: for `f >> g`, write `fn (x) -> g(f(x))`, or pipe a value through both, `x |> f() |> g()`
  
  midnite: could not compile composed.nite
  [123]

The value before a `|>` is the first argument, and nothing moves it.

  $ cat > mark.nite << EOF
  > main = 2 |> List.take([1, 2, 3], ~count = _)
  > EOF
  $ midnite run mark.nite
  mark.nite:1:43: error: `|>` passes the first argument, not the one marked `_`
  
   1 | main = 2 |> List.take([1, 2, 3], ~count = _)
     |                                           ^
  
  hint: call the function directly: `List.take([1, 2, 3], ~count = 2)`
  
  midnite: could not compile mark.nite
  [123]

`Option` and `Result` have functions too: a default for a value that is not
there, and a function over the one that is. For a `Result` that goes for the
error as well.

  $ midnite run library/options.nite
  Report([7, 0, 16, 4, -1], [Some("7"), None], [Ok("4"), Err("7 is odd"), Ok("4"), Err("no: 7 is odd")])
  $ midnite check library/options.nite
  type Report = Report(List<Int>, List<Option<String>>, List<Result<String, String>>)
  fun half(n : Int) : Result<Int, String>
  fun or_zero(option : Option<Int>) : Int
  fun explained(result : Result<a, String>) : Result<a, String>
  main : Report

`and_then` is for a next step that can fail in its turn: each module has
one, and a chain of them stops at the first step that has no answer.

  $ midnite run library/chains.nite
  Pair([Ok(5), Err("3 is odd"), Err("7 is odd")], ["bob", "nobody", "nobody"])
  $ midnite check library/chains.nite
  fun half(n : Int) : Result<Int, String>
  fun eighth(n : Int) : Result<Int, String>
  fun chosen(places : List<Int>, names : List<String>) : String
  main : Pair<List<Result<Int, String>>, List<String>>

What another language calls it is told the name here.

  $ cat > flat.nite << EOF
  > main = Some(1) |> Option.flat_map(fn (n) -> Some(n + 1))
  > EOF
  $ midnite run flat.nite
  flat.nite:1:26: error: the module `Option` has no value named `flat_map`
  
   1 | main = Some(1) |> Option.flat_map(fn (n) -> Some(n + 1))
     |                          ^^^^^^^^
  
  hint: the function is `Option.and_then`
  
  midnite: could not compile flat.nite
  [123]

A `Pair` is two values together, for a function that has two things to
return and for a `match` on two values at once. Every file has it.

  $ midnite run library/pairs.nite
  Pair([1, 2, 3, 4, 9, 10], Pair(1, 8))
  $ midnite check library/pairs.nite
  fun merge(left : List<a>, right : List<a>) : List<a> where a : Comparable
  fun bounds(first : a, rest : List<a>) : Pair<a, a> where a : Comparable
  main : Pair<List<Int>, Pair<Int, Int>>

Two values in parentheses are not a pair.

  $ cat > tuple.nite << EOF
  > main = (1, "one")
  > EOF
  $ midnite run tuple.nite
  tuple.nite:1:10: error: expected `)` to close this `(`, but found `,`
  
   1 | main = (1, "one")
     |          ^
  
  hint: parentheses around a value only group; two values together are a pair, written `Pair(first, second)`, and three or more belong in a type that names each one
  
  midnite: could not compile tuple.nite
  [123]

`List` has the functions with two things to return, and they return a pair:
`List.partition`, and `List.zip` with its opposite. A `zip` goes as far as the
shorter list.

  $ midnite run library/zipped.nite
  Report(halves = Pair([2, 4, 6], [1, 3, 5, 7]), none = Pair([], []), zipped = [Pair("a", 0), Pair("b", 1), Pair("c", 2)], shorter = [Pair(1, "a"), Pair(2, "b"), Pair(3, "c")], empty = [], unzipped = Pair(["a", "b", "c"], [0, 1, 2]))
  $ midnite check library/zipped.nite
  type Report = Report(halves : Pair<List<Int>, List<Int>>, none : Pair<List<Int>, List<Int>>, zipped : List<Pair<String, Int>>, shorter : List<Pair<Int, String>>, empty : List<Pair<Int, Int>>, unzipped : Pair<List<String>, List<Int>>)
  names : List<String>
  fun even?(n : Int) : Bool
  fun numbered(list : List<a>) : List<Pair<a, Int>>
  main : Report

A binding in a `let` block takes a value apart with the pattern on its left,
where that pattern matches every value: a pair, or a value of any type with
one constructor.

  $ midnite run library/apart.nite
  Pair("3 even, 4 odd", 25.0)
  $ midnite check library/apart.nite
  type Point = Point(x : Float, y : Float)
  fun even?(n : Int) : Bool
  fun describe(numbers : List<Int>) : String
  fun norm(point : Point) : Float
  main : Pair<String, Float>

`Unit` names no part, but each call still happens, once and in order. The
last call in the block can still go round a loop.

  $ midnite check library/unit.nite
  fun count_down(n : Int, step : (Int) uses e -> Unit) uses e : Unit
  main : Unit
  $ midnite run library/unit.nite
  Unit
  $ midnite build library/unit.nite -o unit/unit.mjs
  Compiled library/unit.nite to unit/unit.mjs
  $ node --input-type=module -e '
  > import { count_down, main } from "./unit/unit.mjs";
  > count_down(3n, n => { console.log(n); return main; });
  > '
  3n
  2n
  1n

With `=` the pattern must cover the whole answer, not just a success.

  $ midnite run library/some.nite
  library/some.nite:2:7: error: this pattern does not match every value: it leaves out `None`
  
   2 |   let Some(n) = List.first(numbers) in n
     |       ^^^^^^^
  
  hint: write `Some(value) <- …` to pass on `None` from this `let`, or use a `match` to handle both cases
  
  midnite: could not compile library/some.nite
  [123]

The names are constants in JavaScript, and nothing is tested.

  $ midnite build library/apart.nite -o apart/apart.mjs
  Compiled library/apart.nite to apart/apart.mjs
  $ grep -A 4 "^function norm" apart/apart.mjs
  function norm(point) {
    const x = point.$0;
    const y = point.$1;
    return x * x + y * y;
  }

`<-` binds a success. The first `None` or `Err` gives that `let` its answer.
The successes can all be different types. The errors cannot.

  $ midnite check library/fallible.nite
  fun dimensions(width : String, height : String) : Option<Pair<Int, Int>>
  type Problem =
    | First
    | Second
  fun pair_results(first : Result<a, b>, second : Result<c, b>) : Result<Pair<a, c>, b>
  fun divide(read : () uses e -> Result<String, a>, divisor : Int, note : (Option<Int>) uses e -> Unit) uses e : Result<Int, a>
  fun count_down(n : Int, step : (Int) uses e -> Result<Unit, a>) uses e : Result<Unit, a>
  main : Pair<List<Option<Pair<Int, Int>>>, List<Result<Pair<Int, String>, Problem>>>
  $ midnite run library/fallible.nite
  Pair([Some(Pair(3, 4)), None, None], [Ok(Pair(1, "a")), Err(First), Err(Second)])

A failed parse skips the division by zero, not the rest of the outer block.
A failed read skips both, and gives back the very same error.

  $ midnite build library/fallible.nite -o fallible/fallible.mjs
  Compiled library/fallible.nite to fallible/fallible.mjs
  $ node --input-type=module -e '
  > import { divide, First } from "./fallible/fallible.mjs";
  > import { Ok, Err } from "./fallible/midnite/Result.mjs";
  > import { Unit } from "./fallible/midnite/Unit.mjs";
  > const note = n => { console.log("note", n.$); return Unit; };
  > const missing = divide(() => { console.log("read"); return Ok("?"); }, 0n, note);
  > console.log(missing.$, missing.$0);
  > const error = Err(First);
  > console.log(divide(() => error, 0n, note) === error);
  > '
  read
  note None
  Ok 0n
  true

A final call after `Ok(Unit) <- …` is still a loop, and the first failure
stops it.

  $ node --input-type=module -e '
  > import { count_down, Second } from "./fallible/fallible.mjs";
  > import { Ok, Err } from "./fallible/midnite/Result.mjs";
  > import { Unit } from "./fallible/midnite/Unit.mjs";
  > let calls = 0;
  > const counted = count_down(100000n, n => { calls++; return Ok(Unit); });
  > console.log(counted.$, calls);
  > const stopped = count_down(3n, n => { console.log(n); return n === 2n ? Err(Second) : Ok(Unit); });
  > console.log(stopped.$, stopped.$0.$);
  > '
  Ok 100000
  3n
  2n
  Err Second

Where the error type changes, the arrow is where a choice has to be made.

  $ midnite check library/different_errors.nite 2> different_errors.txt
  [123]
  $ grep . different_errors.txt
  library/different_errors.nite:7:14: error: this step has error type `Problem`, but the rest of this `let` has error type `Invalid`
   7 |     Ok(text) <- input
     |              ^^
  hint: `<-` passes the error on unchanged; use `Result.map_error` to change it, or handle it with a `match`
  midnite: could not compile library/different_errors.nite

A function made by `snapshot` needs no clock, but making it does. For
`live` it is the other way around. Filtering needs what the predicate
needs. `twice` takes the same callbacks as `timed` and passes on only
what they need. Storing the operation in a list needs nothing.

  $ midnite check library/requirements.nite
  effect Time =
    fun now() : Int
  end
  fun snapshot() uses Time : (Int) -> Bool
  fun live() : (Int) uses Time -> Bool
  fun overdue(deadlines : List<Int>) uses Time : List<Int>
  fun timed(step : () uses e -> Int) uses e : Int where e fits (Time)
  fun twice(step : () uses e -> Int) uses e : Int where e fits (Time)
  main : List<() uses Time -> Int>

An invocation error points first to the call, then to the promise it breaks.

  $ cat > stamp.nite <<'EOF'
  > effect Time = fun now() : Int end
  > fun timestamp() : Int =
  >     now()
  > EOF
  $ midnite check stamp.nite 2> stamp.txt
  [123]
  $ grep . stamp.txt
  stamp.nite:3:5: error: this call needs `Time`
   3 |     now()
     |     ^^^^^
   2 | fun timestamp() : Int =
     |                   ^^^ this signature promises a pure call
  hint: to pass this requirement on to the caller, write `uses Time` after the parameters
  midnite: could not compile stamp.nite

The callback needs one effect variable. Keep its parameter, result and
qualified group in the example.

  $ cat > invocation/choose.nite <<'EOF'
  > import Device.Clock as C
  > fun run(job : (Int) uses C.Time, read, write -> Bool) = job(0)
  > main = 0
  > EOF
  $ midnite check invocation/choose.nite 2> choose.txt
  [123]
  $ grep . choose.txt
  invocation/choose.nite:2:40: error: Midnite can't tell whether this callback's requirements belong to `read` or `write`
   2 | fun run(job : (Int) uses C.Time, read, write -> Bool) = job(0)
     |                                        ^^^^^
  hint: use one effect variable here, as in `(Int) uses C.Time, read -> Bool`
  midnite: could not compile invocation/choose.nite

With no type on the callback, point at its name and show the annotation.

  $ cat > invocation/infer.nite <<'EOF'
  > import Device.Clock as C
  > fun run(n : Int, job) uses C.Time, read, write : Bool = job(n)
  > main = 0
  > EOF
  $ midnite check invocation/infer.nite 2> infer.txt
  [123]
  $ grep . infer.txt
  invocation/infer.nite:2:18: error: Midnite can't tell which effect variable to use for `job`
   2 | fun run(n : Int, job) uses C.Time, read, write : Bool = job(n)
     |                  ^^^
  hint: choose `read` or `write`, for example `job : (Int) uses C.Time, read -> Bool`
  midnite: could not compile invocation/infer.nite
  $ cat > invocation/annotated.nite <<'EOF'
  > import Device.Clock as C
  > fun run(n : Int, job : (Int) uses C.Time, read -> Bool) uses C.Time, read, write : Bool = job(n)
  > main = 0
  > EOF
  $ midnite check invocation/annotated.nite
  fun run(n : Int, job : (Int) uses C.Time, read -> Bool) uses C.Time, read, write : Bool
  main : Int

A callback can break a promise in a different source file.

  $ cat > invocation/Policy.nite <<'EOF'
  > module Policy exposing (run)
  > fun run(job : () uses e -> Int) uses e : Int where e fits () = job()
  > EOF
  $ cat > invocation/reject.nite <<'EOF'
  > import Policy
  > import Device.Clock as C
  > fun fail() = Policy.run(C.now)
  > EOF
  $ midnite check invocation/reject.nite 2> reject.txt
  [123]
  $ grep . reject.txt
  invocation/reject.nite:3:25: error: this needs `C.Time`
   3 | fun fail() = Policy.run(C.now)
     |                         ^^^^^
  invocation/Policy.nite:2:52:
   2 | fun run(job : () uses e -> Int) uses e : Int where e fits () = job()
     |                                                    ^^^^^^^^^ this `fits` bound does not allow it
  midnite: could not compile invocation/reject.nite

Lint reports the same compiler error, including the imported source.

  $ midnite lint invocation/reject.nite 2> lint-reject.txt
  [123]
  $ grep -v '^midnite: ' reject.txt > expected.txt
  $ grep -v '^midnite: ' lint-reject.txt | cmp expected.txt -

Loading the module and printing `main` call no operation. Supply clocks to
its functions from the test. Only `snapshot` remembers the first reading;
the function from `live` uses the clock of each call.

  $ midnite run library/requirements.nite
  [<function>]
  $ midnite build library/requirements.nite -o requirements/clock.mjs
  Compiled library/requirements.nite to requirements/clock.mjs
  $ node --input-type=module -e '
  > import { main, snapshot, live, twice } from "./requirements/clock.mjs";
  > const clock = n => ({ groups: { Time: [() => n] } });
  > const first = clock(1n), second = clock(3n);
  > const fixed = snapshot(first), current = live(first);
  > console.log(fixed(2n, second), current(2n, first), current(2n, second), current(2n, first));
  > console.log(twice(main.$0, second), twice(() => 4n));
  > try { main.$0(); } catch (error) { console.log(error.message); }
  > '
  false false true false
  6n 8n
  no handler for effect group `Time`

`Jobs` is the same module whether it is built on its own or with a caller
that passes it operations. `Device.Clock.Time` is not the entry's `Time`.
An answer runs with the parent of the frame that supplied it: the middle
clock sees 7 and 11, not the innermost 40 or itself. The callback passed
to `sample` remembers 40 but reads 7 when the answer calls it.

  $ midnite test invocation/main.nite
  The example of invocation/main.nite is `True`
  $ midnite build invocation/main.nite -o calls/main.mjs
  Compiled invocation/main.nite to calls/main.mjs
  $ midnite build invocation/Jobs.nite -o jobs.mjs
  Compiled invocation/Jobs.nite to jobs.mjs
  $ cmp jobs.mjs calls/Jobs.mjs
  $ node --input-type=module -e '
  > import * as app from "./calls/main.mjs";
  > import * as clock from "./calls/Device/Clock.mjs";
  > const time = (now, step) => [now, (n, limit) => n > limit, n => n + step, () => clock.advance];
  > const outer = { groups: { Time: [() => 7n], "Device.Clock.Time": time(() => 11n, 1n) } };
  > const forward = parent => app.now(parent) + clock.now(parent);
  > const sample = (read, parent) => read(parent);
  > const middle = { parent: outer, groups: { "Device.Clock.Time": time(forward, 2n), Sampling: [sample] } };
  > const inner = { parent: middle, groups: { Time: [() => 40n] } };
  > const pair = app.readings(inner);
  > console.log(pair.$0, pair.$1, app.late$q(outer), app.late$q(inner), app.sampled(inner));
  > const job = app.schedule(inner);
  > console.log(job(outer), job(inner), job(outer));
  > console.log(app.main.$0(10n, outer), app.main.$0(10n, inner), app.returned(10n, inner));
  > console.log(app.mapped(inner), app.repeated(100000n, outer), app.wrapped(inner).$0);
  > '
  40n 18n true false 47n
  41n 42n 41n
  11n 12n 12n
  18n 100000n 3

A fixed clock answers every operation. A shifted clock passes calls on,
so it still needs a clock. The job that `split` returns keeps its original
requirements. The reference says the same thing as `check`.

  $ midnite check invocation/Clocks.nite
  fun fixed(instant : Int, job : () uses C.Time, e -> a) uses e : a
  fun shifted(offset : Int, job : () uses C.Time, e -> a) uses C.Time, e : a
  fun split(job : () uses e -> a) uses rest : Pair<a, () uses e -> a> where e fits (C.Time, rest)
  fun watch() uses C.Time : () uses C.Time -> Bool
  $ midnite docs invocation/Clocks.nite -o clocks --format markdown
  Documented invocation/Clocks.nite in clocks
  $ grep 'fun split' clocks/Clocks.md
  fun split(job : () uses e -> a) uses rest : Pair<a, () uses e -> a> where e fits (C.Time, rest)

The same calls with Midnite handlers. The callback captures 40 but reads
7 in the answer, whose other reading is also 7. The job returned by
`split` is called under several clocks, as is the comparison returned by
`watch`. All four recursive handlers answer, and `Jobs.repeat` still loops.

  $ midnite test invocation/Clocks.nite
  The 2 examples of invocation/Clocks.nite are `True`
  $ midnite run invocation/handled.nite
  Pair(Pair(Pair(54, 11), Pair([7, 10, 3, 7], [False, True, False])), [15, 9, 100000])

The initializer runs once before the target even with no calls to answer.
The nested counters both advance, but setting the inner one does not set
the outer one. A failed binding leaves the shared state at 7. Functions
returned by `remember` keep 1, 2 and 3 and use a new counter on each run.
The final state can itself be a function. The last pair counts the steps
of a long loop, once in a parameter and once in the handler.

  $ midnite run invocation/state.nite
  Results(idle = Pair(Pair(11, 10), 12), nested = Pair(Pair(Pair(3, 15), 20), 6), failed = Pair(Err(Stopped(5)), 7), snapshots = Pair(4, [Pair([11, 13, 15], 13), Pair([2, 4, 6], 4)]), saved = Pair(7, 5), loop = Pair(100000, 100000))

Even a handler that calls only `now` has to answer the other operations.
The message uses the names the import gives them, in declaration order.

  $ cat > invocation/partial.nite << EOF
  > import Device.Clock as C exposing (now, advance)
  > main = handle now() with | now() -> 3 end
  > EOF
  $ midnite check invocation/partial.nite 2> partial.txt
  [123]
  $ grep . partial.txt
  invocation/partial.nite:2:8: error: this `handle` does not answer `C.after?`, `advance` and `C.next` of `C.Time`
   2 | main = handle now() with | now() -> 3 end
     |        ^^^^^^
  hint: answer every operation of the group once; to pass one on, call it in its own branch
  midnite: could not compile invocation/partial.nite

The library functions are written in Midnite, so a program that calls one
gets its module. `List` uses `Function.identity`, `Option` and `Pair`, so
it brings their modules. A search in a `String` is compiled where it is
called.

  $ mkdir lists strings
  $ midnite build library/lists.nite -o lists/lists.mjs
  Compiled library/lists.nite to lists/lists.mjs
  $ midnite build library/strings.nite -o strings/strings.mjs
  Compiled library/strings.nite to strings/strings.mjs
  $ find lists strings -type f | LC_ALL=C sort
  lists/lists.mjs
  lists/midnite/Function.mjs
  lists/midnite/List.mjs
  lists/midnite/Option.mjs
  lists/midnite/Order.mjs
  lists/midnite/Pair.mjs
  strings/midnite/Function.mjs
  strings/midnite/List.mjs
  strings/midnite/Option.mjs
  strings/midnite/Order.mjs
  strings/midnite/Pair.mjs
  strings/midnite/String.mjs
  strings/strings.mjs
  $ grep -e '^import' lists/lists.mjs lists/midnite/List.mjs strings/strings.mjs
  lists/lists.mjs:import * as $List from "./midnite/List.mjs";
  lists/midnite/List.mjs:import * as $Function from "./Function.mjs";
  lists/midnite/List.mjs:import * as $Option from "./Option.mjs";
  lists/midnite/List.mjs:import * as $Order from "./Order.mjs";
  lists/midnite/List.mjs:import * as $Pair from "./Pair.mjs";
  strings/strings.mjs:import * as $String from "./midnite/String.mjs";
  strings/strings.mjs:import * as $List from "./midnite/List.mjs";
  $ grep -A 2 'function framed' strings/strings.mjs
  function framed$q(text) {
    return text.startsWith("<") && text.endsWith(">");
  }

A function that returns a `Bool` can end its name in `?`, as the ones of the
library do and as `framed?` does here. No JavaScript name holds a `?`, so the
module exports it as `framed$q`.

  $ node --input-type=module -e '
  > import { framed$q } from "./strings/strings.mjs";
  > import { empty$q } from "./strings/midnite/List.mjs";
  > console.log(framed$q("<p>"), framed$q("p"), empty$q({ $: "[]" }));
  > '
  true false true

The `?` says that the function returns a `Bool`, and only a function has such
a name.

  $ midnite run library/longest.nite
  library/longest.nite:1:23: error: `longest?` ends in `?`, so it returns a Bool, but its body is an Int
  
   1 | fun longest?(words) = List.length(words)
     |                       ^^^^^^^^^^^^^^^^^^
  
  hint: a function whose name ends in `?` answers with `True` or `False`; leave the `?` out of the name if `longest?` is meant to return something else
  
  midnite: could not compile library/longest.nite
  [123]
  $ midnite run library/named.nite
  library/named.nite:1:1: error: `empty?` is a value, and only the name of a function can end in `?`
  
   1 | empty? = List.empty?([1])
     | ^^^^^^
  
  hint: a `?` says that a function returns a Bool, as in `fun empty?(…) = …`; name this one `empty`
  
  midnite: could not compile library/named.nite
  [123]

None of them is bounded by the stack, whatever runs the module: each walks a
list of a million elements here, first on the large stack of `midnite run`
and then on the one that Node.js has by default.

  $ midnite run library/million.nite
  Report([1000000, 500000500000, 1000000, 500000, 999999, 999999, 2000000, 1000000, 500000, 1000000, 1000000], [True, True, True, True, True, True, True, True, True])
  $ mkdir million
  $ midnite build library/million.nite -o million/million.mjs
  Compiled library/million.nite to million/million.mjs
  $ node --input-type=module -e '
  > import { main, total } from "./million/million.mjs";
  > console.log(total, main.$1.$0);
  > '
  500000500000n true

Bulk construction, sorting and set operations on long lists work on the
stack of a built module too.

  $ midnite build library/CollectionStack.nite -o ordered/collections.mjs
  Compiled library/CollectionStack.nite to ordered/collections.mjs
  $ node --input-type=module -e '
  > import { large$q } from "./ordered/collections.mjs";
  > console.log(large$q());
  > '
  true

The dotted JSON module and its dependency are both in the library. An Int
beyond the precision of a JavaScript Number reaches the client intact. Long
strings and arrays work on the stack of a built module too.

  $ midnite run library/decode.nite
  Ok(9007199254740993)
  $ midnite build library/decode.nite -o json/client.mjs
  Compiled library/decode.nite to json/client.mjs
  $ node --input-type=module -e '
  > import { main } from "./json/client.mjs";
  > import * as Json from "./json/midnite/Json.mjs";
  > import * as Decode from "./json/midnite/Json.Decode.mjs";
  > import { length } from "./json/midnite/List.mjs";
  > const numbers = Decode.parse("[" + "0,".repeat(50000) + "1]", v => Decode.array(v, Decode.int));
  > const text = "\"" + "🌙".repeat(100000) + "\"";
  > console.log(main.$0, length(numbers.$0), Json.to_string(Json.parse(text).$0) === text);
  > '
  9007199254740993n 50001n true

Run the same regressions under different host zones. Reading an instant
requires an offset, never the host's time zone. Named zones use the
selected snapshot, not the host's rules.

  $ TZ=America/New_York midnite test ../Library/TimestampTest.nite > new_york
  $ TZ=Asia/Kathmandu midnite test ../Library/TimestampTest.nite > kathmandu
  $ diff new_york kathmandu
  $ TZ=UTC midnite test ../Library/TimeZoneTest.nite > utc
  $ TZ=Pacific/Apia midnite test ../Library/TimeZoneTest.nite > apia
  $ diff utc apia

A name that another language has for one of them is told the function, a
function without its module is told the module, and brackets after a list are
told `List.at`.

  $ midnite run library/head.nite
  library/head.nite:1:13: error: the module `List` has no value named `head`
  
   1 | main = List.head([1, 2, 3])
     |             ^^^^
  
  hint: the function is `List.first`
  
  midnite: could not compile library/head.nite
  [123]
  $ midnite run library/length.nite
  library/length.nite:1:8: error: there is no function named `length` in scope
  
   1 | main = length([1, 2, 3])
     |        ^^^^^^
  
  hint: `List` and `String` each expose a `length`: write `List.length` or `String.length`
  
  midnite: could not compile library/length.nite
  [123]
  $ midnite run library/position.nite
  library/position.nite:3:15: error: Midnite doesn't support indexing with brackets
  
   3 | main = letters[1]
     |               ^
  
  hint: use `List.at(letters, ~index = 1)` for a list or `String.at` for text. The first index is 0; an invalid index gives `None`
  
  midnite: could not compile library/position.nite
  [123]

Only the standard library declares a function that the compiler supplies.

  $ midnite run library/foreign.nite
  library/foreign.nite:1:1: error: only the standard library can declare a foreign function
  
   1 | foreign fun sqrt(x : Float) : Float
     | ^^^^^^^
  
  hint: a foreign function is one that each backend of the compiler supplies; define `sqrt` in Midnite, with `fun sqrt(…) = …`
  
  midnite: could not compile library/foreign.nite
  [123]

A dot in the name of a module is a directory, from the directory of the file
that the command names. An import can give a module another name, and the
file then writes that one in front of the module's names.

  $ midnite run nested/solids.nite
  Report(Some(Circle(1.0)), [3.0, 4.0, 3.0], Geometry.Solid.Cube.Cube(2.0))
  $ midnite check nested/solids.nite
  type Report = Report(Option<Shape>, List<Float>, Geometry.Solid.Cube.Cube)
  box : Geometry.Solid.Cube.Cube
  shapes : List<Shape>
  main : Report

Building writes each module where its name puts it, and a module in a
directory goes back up for what it imports.

  $ midnite build nested/solids.nite -o nested_out/app.mjs
  Compiled nested/solids.nite to nested_out/app.mjs
  $ find nested_out -type f | LC_ALL=C sort
  nested_out/Geometry/Shape.mjs
  nested_out/Geometry/Solid/Cube.mjs
  nested_out/app.mjs
  nested_out/midnite/Function.mjs
  nested_out/midnite/List.mjs
  nested_out/midnite/Option.mjs
  nested_out/midnite/Order.mjs
  nested_out/midnite/Pair.mjs
  $ grep -e '^import' nested_out/app.mjs nested_out/Geometry/Solid/Cube.mjs
  nested_out/app.mjs:import * as $List from "./midnite/List.mjs";
  nested_out/app.mjs:import * as $Geometry$Shape from "./Geometry/Shape.mjs";
  nested_out/app.mjs:import * as $Geometry$Solid$Cube from "./Geometry/Solid/Cube.mjs";
  nested_out/Geometry/Solid/Cube.mjs:import * as $Geometry$Shape from "../../Geometry/Shape.mjs";
  $ node --input-type=module -e '
  > import { main } from "./nested_out/app.mjs";
  > import { volume, Cube } from "./nested_out/Geometry/Solid/Cube.mjs";
  > console.log(main.$, volume(Cube(3)));
  > '
  Report 27

The output cannot have the name of a directory of the program.

  $ midnite build nested/solids.nite -o nested_out/Geometry
  midnite: nested_out/Geometry is the directory that the module `Geometry.Shape` of this program goes into; choose another name with -o
  [123]

Nor can a module of the program go where a module of the standard library
does, which a file system that ignores case would make one file of.

  $ midnite run nested/same_file.nite
  midnite: midnite/Option.mjs and Midnite/Option.mjs would be one file where a file system ignores case; give the module `Midnite.Option` another name
  [123]

The entry can be in a directory too. Its name says how far down it is, so
its path ends the way its name does, and the other modules are found from
the directory above.

  $ midnite run nested/Geometry/Demo.nite
  8.0
  $ (cd nested && midnite run ./Geometry/Demo.nite)
  8.0
  $ (cd nested/Geometry && midnite run Demo.nite)
  Demo.nite:1:8: error: this header names the module `Geometry.Demo`, but the file is `Demo.nite`
  
   1 | module Geometry.Demo exposing (main)
     |        ^^^^^^^^^^^^^
  
  hint: `Geometry.Demo` is the file `Geometry/Demo.nite` from the directory that holds the program: give the command the file as `Geometry/Demo.nite`, from that directory, or write `module Demo`
  
  midnite: could not compile Demo.nite
  [123]

Without `-o`, the JavaScript module of every file goes beside the file.

  $ midnite build nested/Geometry/Demo.nite
  Compiled nested/Geometry/Demo.nite to nested/Geometry/Demo.mjs
  $ find nested -name '*.mjs' | LC_ALL=C sort
  nested/Geometry/Demo.mjs
  nested/Geometry/Shape.mjs
  nested/Geometry/Solid/Cube.mjs
  $ grep -e '^import' nested/Geometry/Demo.mjs
  import * as $Geometry$Solid$Cube from "../Geometry/Solid/Cube.mjs";
  $ node --input-type=module -e '
  > import { main } from "./nested/Geometry/Demo.mjs";
  > console.log(main);
  > '
  8

The name that an import gives a module is its only name in the file, and the
last part of a name is not a name for the module without one.

  $ midnite run nested/full_name.nite
  nested/full_name.nite:3:8: error: `Geometry.Shape` is called `Shape` in this file
  
   3 | main = Geometry.Shape.area(Shape.unit)
     |        ^^^^^^^^^^^^^^
  
  hint: write `Shape.area`: the import gives the module that name, and it is its only name in this file
  
  midnite: could not compile nested/full_name.nite
  [123]
  $ midnite run nested/last_name.nite
  nested/last_name.nite:3:8: error: the module `Shape` is not imported
  
   3 | main = Shape.area(Geometry.Shape.unit)
     |        ^^^^^
  
  hint: this file imports `Geometry.Shape` under its whole name: write `Geometry.Shape.area`, or call the module `Shape` with `import Geometry.Shape as Shape`
  
  midnite: could not compile nested/last_name.nite
  [123]

A module that every file has keeps its name.

  $ midnite run nested/renamed.nite
  nested/renamed.nite:1:17: error: `Float` cannot be given another name
  
   1 | import Float as F
     |                 ^
  
  hint: every file has `Float` without an import, and it would still be there beside `F`; leave this line out, and write `Float.name` for a name of the module
  
  midnite: could not compile nested/renamed.nite
  [123]

A module that is not there is reported with the directory it would be in.

  $ midnite run nested/absent.nite
  nested/absent.nite:1:8: error: there is no module named `Geometry.Circle`
  
   1 | import Geometry.Circle
     |        ^^^^^^^^^^^^^^^
  
  hint: it would be the file `nested/Geometry/Circle.nite`: the dots in the name of a module are directories, from the directory of the file that the command names
  
  midnite: could not compile nested/absent.nite
  [123]

A doc comment starts each of its lines with `##` and stands directly above
what it documents: the header of a module, a type, a function or a top-level
value. The program is what it would be without one, and so is its JavaScript.

  $ midnite run documented/report.nite
  Celsius(100.0)
  $ midnite check documented/Temperature.nite
  type Temperature =
    | Celsius(Float)
    | Fahrenheit(Float)
  freezing : Temperature
  fun to_celsius(temperature : Temperature) : Temperature
  fun scale(degrees : Float) : Float
  $ midnite build documented/report.nite -o documented/out/report.mjs
  Compiled documented/report.nite to documented/out/report.mjs
  $ grep -h -e '//' -e '#' documented/out/report.mjs documented/out/Temperature.mjs
  // Generated by the Midnite compiler. Do not edit.
  // Generated by the Midnite compiler. Do not edit.

An empty line between a doc comment and a declaration leaves it documenting
nothing, and a doc comment is not for the end of a line of code.

  $ midnite check documented/apart.nite
  documented/apart.nite:1:1: error: this doc comment is not directly above a declaration
  
   1 | ## Twice a number.
     | ^^^^^^^^^^^^^^^^^^
  
  hint: no empty line and no `#` comment comes between a doc comment and what it documents; remove the line after this one, or start its lines with one `#`
  
  midnite: could not compile documented/apart.nite
  [123]
  $ midnite check documented/trailing.nite
  documented/trailing.nite:1:22: error: a doc comment stands on lines of its own
  
   1 | fun twice(n) = n * 2 ## Twice a number.
     |                      ^^^^^^^^^^^^^^^^^^
  
  hint: move it to the line above the declaration it documents, or write one `#` for a comment after code
  
  midnite: could not compile documented/trailing.nite
  [123]

A line of a doc comment that starts with `@` and a name is kept for tags,
which it does not have yet.

  $ midnite check documented/tagged.nite
  documented/tagged.nite:3:4: error: `@since` starts a line of this doc comment, and a doc comment has no tags yet
  
   3 | ## @since 0.1.0
     |    ^^^^^^
  
  hint: a line that starts with `@` and a name is kept for them; say it in a sentence, or put another word first
  
  midnite: could not compile documented/tagged.nite
  [123]

`midnite docs` writes the reference of a module from its doc comments: a page
for the module, one for each module of the program that it reaches, and an
index.

  $ midnite docs documented/Weather.nite -o reference
  Documented documented/Weather.nite in reference
  $ ls reference | LC_ALL=C sort
  Temperature.html
  Weather.html
  index.html

A page shows what the header exposes, in its order: each declaration as
`midnite check` prints it, and the doc comment under it. As Markdown, the
text is as it was written.

  $ midnite docs documented/Weather.nite -o reference/markdown --format markdown
  Documented documented/Weather.nite in reference/markdown
  $ cat reference/markdown/index.md
  # Modules
  
  - [Temperature](Temperature.md): Temperatures, and what they are in another scale.
  - [Weather](Weather.md): What the weather is like.
  $ cat reference/markdown/Weather.md
  # Weather
  
  What the weather is like.
  
  - `Weather`: The weather at one moment.
  - `at`: The weather at a temperature.
  - `mild?`: Whether it is neither cold nor hot: from 10 to 25 degrees Celsius.
  
  ## `Weather`
  
  ```midnite
  type Weather
  ```
  
  The weather at one moment.
  
  ## `at`
  
  ```midnite
  fun at(temperature : Temperature) : Weather
  ```
  
  The weather at a temperature.
  
  The temperature is given in either scale, and `Temperature.to_celsius`
  brings it to one. See `mild?` for what it is like then.
  
  ## `mild?`
  
  ```midnite
  fun mild?(weather : Weather) : Bool
  ```
  
  Whether it is neither cold nor hot: from 10 to 25 degrees Celsius.

In HTML, a name between backticks that the reference documents leads to it:
on its own page, on the page of another module, or from the index.

  $ grep -o -e '<title>[^<]*</title>' -e '<a href="[^"]*">' reference/Weather.html | LC_ALL=C sort -u
  <a href="#Weather">
  <a href="#at">
  <a href="#mild?">
  <a href="Temperature.html#to_celsius">
  <a href="index.html">
  <title>Weather</title>
  $ grep -o '<a href="[^"]*">' reference/index.html
  <a href="Temperature.html">
  <a href="Weather.html">

A module without doc comments has its declarations, and a type that keeps
its constructors to itself is shown without them.

  $ midnite docs geometry/Drawing.nite -o reference/geometry --format markdown
  Documented geometry/Drawing.nite in reference/geometry
  $ ls reference/geometry | LC_ALL=C sort
  Drawing.md
  Shape.md
  UserId.md
  index.md
  $ cat reference/geometry/UserId.md
  # UserId
  
  - `UserId`
  - `from_int`
  - `to_int`
  
  ## `UserId`
  
  ```midnite
  type UserId
  ```
  
  ## `from_int`
  
  ```midnite
  fun from_int(number : Int) : UserId
  ```
  
  ## `to_int`
  
  ```midnite
  fun to_int(id : UserId) : Int
  ```

The reference of the standard library comes out of the compiler.

  $ midnite docs --library -o reference/library --format markdown
  Documented the standard library in reference/library
  $ ls reference/library | LC_ALL=C sort
  Bitwise.md
  Char.md
  Cli.md
  Clock.md
  Console.md
  Date.md
  Env.md
  File.md
  Float.md
  Function.md
  Http.Server.md
  Http.md
  Int.md
  Json.Decode.md
  Json.md
  List.md
  Map.md
  Option.md
  Order.md
  Pair.md
  Result.md
  Set.md
  String.md
  Task.md
  Test.md
  Time.md
  TimeZone.md
  Timestamp.md
  Tzdb.md
  Unit.md
  index.md
  $ cat reference/library/Pair.md
  # Pair
  
  Two values together.
  
  A `Pair` is for a function that has two things to give back, as
  `List.partition` has. More than two belong in a type that names each of
  them. Every file has `Pair` without an import.
  
  - `Pair`: Two values, side by side.
  - `first`: The first of the two.
  - `second`: The second of the two.
  
  ## `Pair`
  
  ```midnite
  type Pair<a, b> = Pair(a, b)
  ```
  
  Two values, side by side.
  
  ```
  Pair(1, "one") /= Pair(2, "two")
  List.partition([1, 2, 3], fn (n) -> n > 1) == Pair([2, 3], [1])
  ```
  
  ## `first`
  
  ```midnite
  fun first(pair : Pair<a, b>) : a
  ```
  
  The first of the two.
  
  ```
  Pair.first(Pair(1, "one")) == 1
  ```
  
  ## `second`
  
  ```midnite
  fun second(pair : Pair<a, b>) : b
  ```
  
  The second of the two.
  
  ```
  Pair.second(Pair(1, "one")) == "one"
  ```

An indexer in Midnite. The plan reads up to four sources concurrently;
a write is a function inside its result. Updating needs both permissions.
In the simulation handlers supply the answers from memory. Starting
without an index, two updates write exactly once. The examples also try
a stale index, two malformed sources that answer out of order, a draft,
a single staged write under two different permissions and a denied index read.

  $ midnite check index/Indexer.nite | tail -n 4
  fun render() uses File.Read, Task.Concurrent : Result<String, Problem>
  fun plan() uses File.Read, Task.Concurrent : Result<Option<() uses File.Write -> Result<Unit, File.Error>>, Problem>
  fun check() uses File.Read, Task.Concurrent : Result<Bool, Problem>
  fun update() uses File.Read, File.Write, Task.Concurrent : Result<Change, Problem>
  $ midnite run index/Example.nite
  Report(before = Ok(False), updates = [Ok(Index.Updated), Ok(Index.Unchanged)], writes = 1, after = Ok(True))
  $ midnite docs index/Example.nite -o reference/indexer --format markdown
  Documented index/Example.nite in reference/indexer
  $ grep '^fun with_' reference/indexer/Memory.md
  fun with_sources(files : Map<String, String>, run : () uses F.Read, e -> a) uses e : a
  fun with_files(initial : Map<String, String>, run : () uses F.Read, F.Write, e -> a) uses e : Pair<a, Map<String, String>>
  fun with_draft(draft : Source, run : () uses F.Read, e -> a) uses F.Read, e : a
  $ midnite test index/Example.nite
  The 5 examples of index/Example.nite are `True`

Run the same indexer against real files in a scratch tree. Check promises
not to write. Update imports no File itself but needs File.Read and File.Write.
Both commands need to read the previous index. A denied read is not evidence
that it is missing, even with permission to write it.

  $ midnite check index/Check.nite
  fun start() uses File.Read, Task.Concurrent : Cli.Exit
  main : Cli.Program<() uses File.Read, Task.Concurrent -> Cli.Exit>
  $ midnite check index/Update.nite
  fun start() uses File.Read, File.Write, Task.Concurrent : Cli.Exit
  main : Cli.Program<() uses File.Read, File.Write, Task.Concurrent -> Cli.Exit>
  $ mkdir -p stdlib docs/library
  $ cp ../../stdlib/*.nite stdlib/
  $ echo 'Not a module' > stdlib/README.md
  $ midnite run index/Check.nite
  Cannot read stdlib: permission denied.
  [1]
  $ midnite run index/Update.nite --allow-read=stdlib --allow-write=docs/library/index.md
  Cannot read docs/library/index.md: permission denied.
  [1]
  $ midnite run index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md
  The library index is out of date.
  [1]
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md
  Cannot write docs/library/index.md: permission denied.
  [1]
  $ test ! -e docs/library/index.md

Grant the one write, then take it away. The entire page must match both the
one generated above and the checked-in reference. Updating again needs no
write permission because the index is current.

  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  $ cmp reference/library/index.md docs/library/index.md
  $ cmp ../../docs/library/index.md docs/library/index.md
  $ midnite run index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md

A stale page fails the check without changing it. An error in a source
stops even a permitted update. Fix it and the update replaces the page.

  $ echo stale > docs/library/index.md
  $ midnite run index/Check.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  The library index is out of date.
  [1]
  $ echo 'module Broken' > stdlib/Broken.nite
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  No module summary in stdlib/Broken.nite.
  [1]
  $ cat docs/library/index.md
  stale
  $ rm stdlib/Broken.nite
  $ midnite run index/Update.nite --allow-read=stdlib --allow-read=docs/library/index.md --allow-write=docs/library/index.md
  $ cmp reference/library/index.md docs/library/index.md

The library reference as HTML, too.

  $ midnite docs --library -o reference/library
  Documented the standard library in reference/library
  $ grep -c '<section' reference/library/List.html
  25

A script exposes nothing, so it has no reference. The command wants a file or
the library, and a place to write to.

  $ midnite docs math.nite -o reference
  midnite: math.nite has no header, so it is a script and exposes nothing to document
  [123]
  $ midnite docs -o reference
  midnite: name the file of the module to document, or write --library for the standard library
  [123]
  $ midnite docs documented/Weather.nite --library -o reference
  midnite: --library writes the reference of the standard library, and takes no file
  [123]
  $ midnite docs documented/Weather.nite 2>&1 | grep -v Usage | grep -v OPTION
  midnite: required option --output is missing

A mistake in a doc comment stops it, as it stops every command.

  $ midnite docs documented/tagged.nite -o reference
  documented/tagged.nite:3:4: error: `@since` starts a line of this doc comment, and a doc comment has no tags yet
  
   3 | ## @since 0.1.0
     |    ^^^^^^
  
  hint: a line that starts with `@` and a name is kept for them; say it in a sentence, or put another word first
  
  midnite: could not compile documented/tagged.nite
  [123]

An example in a doc comment is a line of a code block that says nothing about
what it holds. `midnite docs` checks each one as a file that imports the
module would, so a call that the function no longer takes gets into no
reference. `midnite test` runs them, and no other command reads one.

  $ midnite check documented/Rounding.nite
  fun nearest(degrees : Float, ~step : Int) : Int
  $ midnite docs documented/Rounding.nite -o reference/rounding
  documented/Rounding.nite:8:27: error: the argument `step` of `Rounding.nearest` is passed by name
  
   8 | ## Rounding.nearest(23.0, 5) == 25
     |                           ^
  
  hint: write `~step = …`
  
  midnite: could not compile documented/Rounding.nite
  [123]
  $ test -e reference/rounding
  [1]

An example is `True`, so one that is not a `Bool` says nothing.

  $ midnite docs documented/Halves.nite -o reference/halves
  documented/Halves.nite:7:4: error: an example in a doc comment is `True`, but this is an Int
  
   7 | ## Halves.half(7)
     |    ^^^^^^^^^^^^^^
  
  hint: write what the expression gives after `==`, as in `List.length([1, 2]) == 2`; a block of code that is not a list of examples names what it holds, as in ```` ```midnite ````
  
  midnite: could not compile documented/Halves.nite
  [123]

`midnite test` runs the examples of a program: those of the module in the
file that it is given, and of every module that the file reaches. A script
has none of its own.

  $ midnite test documented/Weather.nite
  The 2 examples of documented/Weather.nite are `True`
  $ midnite test documented/report.nite
  The 2 examples of documented/report.nite are `True`
  $ midnite test documented/Index.nite
  documented/Index.nite has no examples to run

An example that is not `True` is reported where it is written, and the
others are run all the same. One that is an `==` shows what its two sides
are, and one that stops the program says why.

  $ midnite test documented/Sums.nite
  documented/Sums.nite:18:4: error: this example is `False`
  
   18 | ## Sums.total([]) == Sums.Sum(total = 0, count = 1)
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  left:  Sums.Sum(total = 0, count = 0)
  right: Sums.Sum(total = 0, count = 1)
  
  documented/Sums.nite:30:4: error: this example stops the program: division by zero
  
   30 | ## Sums.mean(Sums.total([])) == 0
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  documented/Sums.nite:39:4: error: this example is `False`
  
   39 | ## Sums.positive?(Sums.total([-1]))
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  documented/Sums.nite:47:4: error: this example is `False`
  
   47 | ## Sums.label(Sums.total([1, 2])) < "4"
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  documented/Sums.nite:48:4: error: this example is `False`
  
   48 | ## Sums.label(Sums.total([1, 2]))
      |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  left:  "sum: 3"
  right: "the sum\tis 3"
  
  midnite: 5 of the 9 examples of documented/Sums.nite are not `True`
  [1]

An example that overflows stops only itself. The next example shows the
exact decimal values on both sides of the comparison.

  $ cat > Limits.nite <<'EOF'
  > module Limits exposing (next)
  > ## Add one.
  > ##
  > ## ```
  > ## Limits.next(9223372036854775807) == 0
  > ## Limits.next(9007199254740992) == 9007199254740992
  > ## ```
  > fun next(n) = n + 1
  > EOF
  $ midnite test Limits.nite
  Limits.nite:5:4: error: this example stops the program: integer overflow
  
   5 | ## Limits.next(9223372036854775807) == 0
     |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  Limits.nite:6:4: error: this example is `False`
  
   6 | ## Limits.next(9007199254740992) == 9007199254740992
     |    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  
  left:  9007199254740993
  right: 9007199254740992
  
  midnite: 2 of the 2 examples of Limits.nite are not `True`
  [1]

The examples have to pass the type checker first, as they do for
`midnite docs`, and then none is run.

  $ midnite test documented/Halves.nite
  documented/Halves.nite:7:4: error: an example in a doc comment is `True`, but this is an Int
  
   7 | ## Halves.half(7)
     |    ^^^^^^^^^^^^^^
  
  hint: write what the expression gives after `==`, as in `List.length([1, 2]) == 2`; a block of code that is not a list of examples names what it holds, as in ```` ```midnite ````
  
  midnite: could not compile documented/Halves.nite
  [123]

No file can import a script, so an example in a doc comment of one is a line
that nothing could run.

  $ midnite test documented/noted.nite
  documented/noted.nite:4:4: error: this example is in the doc comment of `twice`, and a script exposes nothing
  
   4 | ## twice(2) == 4
     |    ^^^^^^^^^^^^^
  
  hint: an example is written the way a file that uses the module writes it, and no file can import a script; give the file a header that lists `twice`, or name what the block holds if it is not a list of examples, as in ```` ```midnite ````
  
  midnite: could not compile documented/noted.nite
  [123]

An empty project isn't a passing test run. The library is selected alone.

  $ mkdir empty-project
  $ (cd empty-project && midnite test)
  midnite: no tests or documentation examples found; put a module such as `CounterTest` in `test/CounterTest.nite`
  [123]
  $ midnite test documented/Weather.nite --library
  midnite: --library runs the examples of the standard library, and takes no file
  [123]

The examples of the standard library hold.

  $ midnite test --library
  The 397 examples of the standard library are `True`

Every page is written beside the index, so no module can have its name.

  $ midnite docs documented/Index.nite -o reference/book
  midnite: Index.html and index.html would be one file where a file system ignores case, and the second is the list of the modules; give the module `Index` another name
  [123]

Only Midnite source files are accepted.

  $ midnite run math.mjs
  midnite: math.mjs is not a .nite file
  [123]
