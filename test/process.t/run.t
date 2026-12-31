The action in Check needs a handler that the host does not have.
Checking, building and importing the program do not run it, nor does
running another program that imports it.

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
  $ echo 'import Cli main = Cli.program(fn () -> let assert False in Cli.Failure("unreachable"))' > ordinary.nite
  $ midnite run ordinary.nite
  runtime error: assertion failed at ordinary.nite:1:51: False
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
  $ NO_COLOR=1 midnite run command/lookup.nite --allow-env= 2>&1 | grep '^midnite:'
  midnite: option '--allow-env': expected a non-empty UTF-8 name without '='
  $ NO_COLOR=1 midnite run command/lookup.nite --allow-env=X=Y 2>&1 | grep '^midnite:'
  midnite: option '--allow-env': expected a non-empty UTF-8 name without '='

The same command accepts exact decimal input at the terminal and both
integer and decimal totals in its examples. Only the price in cents rounds.
An invalid amount or a count of zero is a command failure, not a crash.

  $ midnite test command/Price.nite
  The 3 examples of command/Price.nite are `True`
  $ midnite docs command/Price.nite --format markdown -o prices
  Documented command/Price.nite in prices
  $ grep '^fun each' prices/Price.md
  fun each(total : a, ~count : Int) : Option<Rational> where a : Exact
  $ midnite run command/Price.nite -- 19.99 3
  1999/300 per unit; to cents: 6.66
  $ midnite run command/Price.nite -- 5.01 2
  2.505 per unit; to cents: 2.50
  $ midnite run command/Price.nite -- 9007199254740993.03 2
  4503599627370496.515 per unit; to cents: 4503599627370496.52
  $ midnite run command/Price.nite -- 19.99 0
  Expected a total and a positive count.
  [1]
  $ midnite run command/Price.nite -- 1/0 2
  Expected a total and a positive count.
  [1]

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

A failure while the program runs is reported in one line.

  $ midnite run crash.nite
  runtime error: assertion failed at crash.nite:2:14: b /= 0
  midnite: the program exited with code 1
  [123]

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
  runtime error: assertion failed at node_names_crash.nite:5:19: process /= 0
  midnite: the program exited with code 1
  [123]
