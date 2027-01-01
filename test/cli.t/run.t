Running a program prints the value of main.

  $ midnite run math.nite
  145

A Float is printed with a decimal point and a Bool as its constructor.

  $ midnite run numbers.nite
  2.0
  $ midnite run whole.nite
  2.0
  $ midnite run logic.nite
  True

Building writes an ES module next to the source file. Every top-level
declaration is exported, so other JavaScript can import it.

  $ midnite build math.nite
  Compiled math.nite to math.mjs
  $ node --input-type=module -e '
  > import * as math from "./math.mjs";
  > console.log(Object.keys(math).join(" "));
  > console.log(math.factorial(10n), math.main);
  > '
  factorial main square sum_of_squares
  3628800n 145n

The output path can be chosen.

  $ midnite build logic.nite -o out.js
  Compiled logic.nite to out.js
  $ test -s out.js
  $ test ! -e logic.mjs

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

Int division rounds down and `mod` is the remainder that goes with it. A
power binds tighter than the minus in front of it, and `NearestAway` takes halves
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
  >   console.log(`${x}: round ${nearest(x).$0}, floor ${down(x).$0}, ceiling ${up(x).$0}, truncate ${whole_part(x).$0}`);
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

A compiled module takes and gives back bigints, including values well
outside the range of a machine word.

  $ node --input-type=module < integer_limits.mjs
  $ cat > exact.nite << EOF
  > main = 2 ^ 53 + 1 == 2 ^ 53
  > EOF
  $ midnite run exact.nite
  False

Intermediate results are exact too. The result of the unselected branch
would be too large to store.

  $ cat > exact.nite << EOF
  > large = 2 ^ 100
  > main = [9223372036854775807 + 1 - 1, large + 1 - large, if True then large else 2 ^ large]
  > EOF
  $ midnite run exact.nite
  [9223372036854775807, 1, 1267650600228229401496703205376]

Pass opaque fractions through JavaScript. Check both parts after a million
small steps, after repeated halving has grown the denominator to 2^65536
and after adding fractions with all denominators from 1 to 4096.

  $ midnite build ../Language/Fractions.nite -o fractions.mjs
  Compiled ../Language/Fractions.nite to fractions.mjs
  $ node --input-type=module < rational_limits.mjs

A binding evaluates its right side even if nothing uses the answer.
Failure in the pure local call comes before the callback.

  $ cat > unused.nite << EOF
  > fun seven(n, observe) =
  >   let
  >     fun check(x) = let assert x == 0 in x
  >     unused = Pair(check(n), observe(n))
  >   in 7
  > main = seven(1, fn (n) -> let assert False in n)
  > EOF
  $ midnite run unused.nite
  runtime error: assertion failed at unused.nite:3:31: x == 0
  midnite: the program exited with code 1
  [123]

An assertion is checked in a built module too. On failure the diagnostic
uses the original condition, not a second call. The next binding never runs.

  $ cat > invariant.nite <<'EOF'
  > fun verify(note : (String) uses e -> Int) =
  >   let
  >     first = note("first")
  >     assert note("check") == # one more
  >       first + 1
  >     last = note("last")
  >   in last
  > main = let assert True in 42
  > EOF
  $ midnite build invariant.nite
  Compiled invariant.nite to invariant.mjs
  $ node --input-type=module -e '
  > import { main, verify } from "./invariant.mjs";
  > console.log(main);
  > try { verify(label => { console.log(label); return 0n; }); }
  > catch (error) { console.log(error.message); }
  > '
  42n
  first
  check
  assertion failed at invariant.nite:4:12: note("check") == first + 1

A condition can suspend. Its failure stops the group before the peer can
wake, skips the later `<-` and still waits for cleanup. Both failures count.

  $ cat > stopped.nite <<'EOF'
  > import Task
  > fun ready?() = let Unit = Task.yield() in False
  > fun work() =
  >   let
  >     assert ready?()
  >     Some(_) <- None
  >   in Some(1)
  > fun release() =
  >   let
  >     Unit = Task.sleep(~milliseconds = 5)
  >     assert False
  >   in Unit
  > fun guarded() = Task.ensure(work, ~cleanup = release)
  > fun peer() = let Unit = Task.sleep(~milliseconds = 1) assert False in 0
  > main = Task.simulate(fn () -> Task.both(guarded, peer))
  > EOF
  $ midnite run stopped.nite
  runtime error: assertion failed at stopped.nite:5:12: ready?(); during cleanup: assertion failed at stopped.nite:11:12: False
  midnite: the program exited with code 1
  [123]

A large value survives a wait. The addition finishes exactly before the
first failing operation, and the failure doesn't skip cleanup.

  $ cat > resumed.nite << EOF
  > import Task
  > fun one() = let Unit = Task.yield() in 1
  > fun work() = let n = 2 ^ 100 + one() assert n == 2 ^ 100 assert False in n
  > fun release() = let assert False in Unit
  > main = Task.simulate(fn () -> Task.ensure(work, ~cleanup = release))
  > EOF
  $ midnite run resumed.nite
  runtime error: assertion failed at resumed.nite:3:45: n == 2 ^ 100; during cleanup: assertion failed at resumed.nite:4:28: False
  midnite: the program exited with code 1
  [123]

The guards on these Int operations run even when called from JavaScript.
By contrast, rounding a non-finite Float to an Int returns `None`.

  $ node --input-type=module -e '
  > import { quotient, remainder, power, nearest, down } from "./integers.mjs";
  > const attempts = [
  >   () => quotient(1n, 0n),
  >   () => remainder(1n, 0n),
  >   () => power(2n, -1n),
  >   () => nearest(0 / 0).$,
  >   () => down(Infinity).$,
  > ];
  > for (const attempt of attempts) {
  >   try { console.log(attempt()); } catch (error) { console.log(error.message); }
  > }
  > '
  assertion failed at integers.nite:14:51: b /= 0
  assertion failed at integers.nite:16:52: b /= 0
  assertion failed at integers.nite:18:58: exponent >= 0
  None
  None

A plain JavaScript callback sees the same calls as the handlers in
Language.EvaluationTest. The caller doesn't supply any handlers itself.

  $ midnite build ../Language/Evaluation.nite -o evaluation.mjs
  Compiled ../Language/Evaluation.nite to evaluation.mjs
  $ node --input-type=module -e '
  > import * as examples from "./evaluation.mjs";
  > const calls = [
  >   "direct", "piped", "piped_values", "ordered", "bound", "chain", "parts",
  >   "update", "branches", "patterns", "callbacks", "searches", "options",
  >   "results", "fallible_argument", "loop"
  > ];
  > for (const name of calls) {
  >   const seen = [];
  >   examples[name](value => { seen.push(value); return value; });
  >   console.log(name + ":", seen.join(", "));
  > }
  > '
  direct: first, input, extra, call first
  piped: first, input, extra, call first
  piped_values: first, input, extra
  ordered: first, input, extra, call first
  bound: input, first, extra, call first
  chain: second, first, input, a, call first, b, call second
  parts: 1, 2, 3, 4, 5, 6, 7
  update: 1, 2, 3, 4, 5
  branches: 1, 3, 5, 7
  patterns: 1, 2, 3, -1
  callbacks: 1, 2, 3, 4, 5, 6, 1, 2, 4, 6, 5
  searches: 1, 2, 4, 6, 7
  options: 1, 2
  results: 1, 2, 3
  fallible_argument: 1, 3
  loop: 2, 3, 1, 2, 0, 1

A pure local call and a callback can both return large integers.

  $ node --input-type=module -e '
  > import { sample } from "./evaluation.mjs";
  > const observe = n => { console.log("observed", n); return n; };
  > const answer = sample(2n ** 64n, observe);
  > console.log(answer.$0, answer.$1);
  > '
  observed 18446744073709551616n
  18446744073709551617n 18446744073709551616n

Even without a callback, which expression stops the program tells the order.

  $ cat > stop.nite << EOF
  > fun add(n) = fn (x) -> x + n
  > main = (let assert 1 == 0 in 1) |> add(let assert 2 == 0 in 2)()
  > EOF
  $ midnite run stop.nite
  runtime error: assertion failed at stop.nite:2:51: 2 == 0
  midnite: the program exited with code 1
  [123]
  $ cat > stop.nite << EOF
  > fun add(n) = fn (x) -> x + n
  > main = let input = let assert 1 == 0 in 1 in input |> add(let assert 2 == 0 in 2)()
  > EOF
  $ midnite run stop.nite
  runtime error: assertion failed at stop.nite:2:31: 1 == 0
  midnite: the program exited with code 1
  [123]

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

Simulated deadlines can exceed 64 bits. Two delays a millisecond apart
stay distinct and both extreme limits on a traversal work.

  $ midnite run tasks/limits.nite
  Pair(Some(Unit), Pair(["1267650600228229401496703205376", "-1267650600228229401496703205377"], ["1267650600228229401496703205376", "-1267650600228229401496703205377"]))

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
  runtime error: assertion failed at tasks/defect.nite:9:12: False
  midnite: the program exited with code 1
  $ node tasks/io.mjs

When a defect stops the group, do not hide a second defect in cleanup.

  $ cat > failures.nite <<'EOF'
  > import Task
  > fun fail() = let Unit = Task.yield() assert False in 1
  > fun release() = let assert False in Unit
  > fun other() = Task.ensure(fn () -> Task.sleep(~milliseconds = 10), ~cleanup = release)
  > main = Task.simulate(fn () -> Task.both(fail, other))
  > EOF
  $ midnite run failures.nite
  runtime error: job 1: assertion failed at failures.nite:2:45: False; job 2: assertion failed at failures.nite:3:28: False
  midnite: the program exited with code 1
  [123]

A defect closes even the outer group before waiting for cleanup. The
peer must not reach its assertion while the failing job is cleaning up.

  $ cat > cleanup.nite <<'EOF'
  > import Task
  > fun fail() = Task.ensure(fn () -> let assert False in 1, ~cleanup = fn () -> Task.sleep(~milliseconds = 5))
  > fun peer() = let Unit = Task.sleep(~milliseconds = 1) assert False in 1
  > fun inner() = Task.both(fail, fn () -> 0)
  > main = Task.simulate(fn () -> Task.both(inner, peer))
  > EOF
  $ midnite run cleanup.nite
  runtime error: assertion failed at cleanup.nite:2:46: False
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
  > console.log(sum_to(1000000n, 0n));
  > '
  500000500000n

The list functions walk a million elements without growing the stack,
first on the large stack of `midnite run` and then on the one that
Node.js has by default.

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

Only Midnite source files are accepted.

  $ midnite run math.mjs
  midnite: math.mjs is not a .nite file
  [123]
