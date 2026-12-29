Run sum_to at -O0 with sibling-call elimination disabled, then at -O2.
Check each build against the expected answers and exit codes.

  $ fixture=sum_to
  $ both() {
  >   for program in "./$fixture" "./${fixture}_opt"; do
  >     printf '%s: ' "$program"
  >     "$program" "$@" || echo "exit $?"
  >   done
  > }

Each turn adds the old n, not the n for the next turn.

  $ both 10000000 0
  ./sum_to: 50000005000000
  ./sum_to_opt: 50000005000000

On the last turn, adding one either just fits or overflows.

  $ both 3 9223372036854775801
  ./sum_to: 9223372036854775807
  ./sum_to_opt: 9223372036854775807
  $ both 3 9223372036854775802
  ./sum_to: runtime error: integer overflow
  exit 1
  ./sum_to_opt: runtime error: integer overflow
  exit 1

The smallest integer is a valid answer. Subtracting one from it isn't.

  $ both 0 -9223372036854775808
  ./sum_to: -9223372036854775808
  ./sum_to_opt: -9223372036854775808
  $ both -9223372036854775808 0
  ./sum_to: runtime error: integer overflow
  exit 1
  ./sum_to_opt: runtime error: integer overflow
  exit 1

plain calls a general function value twice, passing a plain callback.
Neither call can leave the invocation parked.

  $ fixture=plain
  $ both
  ./plain: 8
  ./plain_opt: 8

For sample the first callback answers immediately. The next two wait and
get different answers in reverse order. Only the result of inc survives in
each suspended caller. Overflow in inc must prevent observe from running.

  $ fixture=sample
  $ both
  ./sample: observe(41)
  Pair(42, 43)
  observe(41)
  observe(9223372036854775806)
  Pair(9223372036854775807, -7)
  Pair(42, 43)
  ./sample_opt: observe(41)
  Pair(42, 43)
  observe(41)
  observe(9223372036854775806)
  Pair(9223372036854775807, -7)
  Pair(42, 43)
  $ both overflow
  ./sample: runtime error: integer overflow
  exit 1
  ./sample_opt: runtime error: integer overflow
  exit 1

In piped_values the first wait has two unfinished callers. The selected
function then survives two more waits. Interleave two invocations, always
answering the second one first. Dropping either a pending select or a
capturing closure must not affect the other invocation. Reuse one Run after
each completed result. Its cells are reusable, its old tickets are not.

  $ fixture=piped_values
  $ both
  ./piped_values: 8 combinations of immediate and delayed answers on one Run
  Pair(red, Pair(green, blue))
  Pair(first!, Pair(input!, extra!))
  cancelled at each wait; late replies rejected even after reuse
  ./piped_values_opt: 8 combinations of immediate and delayed answers on one Run
  Pair(red, Pair(green, blue))
  Pair(first!, Pair(input!, extra!))
  cancelled at each wait; late replies rejected even after reuse

In nested_choices there are two ways to build the inner pair but one
place to build the outer pair. In nested_argument both failures and the
success path lead to the same fifth callback site.

  $ grep -c 'pair(run,' nested_choices.inc
  3
  $ grep -c 'invoke(run,' nested_argument.inc
  5

Try every combination of immediate and delayed answers on each path. Count
schedules with identical traces and results. A failed inner step still
reaches note(4); all exits reach note(5). Shift the answers by ten to catch
using an argument instead of an answer. In pending_caller the second wait
keeps the outer caller in both arms, even when pick itself can forward.
Finally, wrap one reply first under context 2, then under context 1.

  $ for program in ./paths ./paths_opt; do
  >   echo "$program:"
  >   "$program" > answers || echo "exit $?"
  >   uniq -c answers | awk '{$1=$1; print}'
  > done
  ./paths:
  2 [0] -> Pair(Pair(0, 0), 6)
  4 [0, 1] -> Pair(Pair(0, 5), 6)
  8 [0, 1, 2] -> Pair(Pair(12, 5), 6)
  4 [1, 5] -> Pair(Err(1), 5)
  16 [1, 2, 4, 5] -> Pair(Ok(Pair(Err(2), 4)), 5)
  32 [1, 2, 3, 4, 5] -> Pair(Ok(Pair(Ok(True), 4)), 5)
  32 [1, 2, 13, 14, 5] -> Pair(Ok(Pair(Ok(False), 24)), 15)
  4 [1, 2] -> Pair(12, 17)
  4 [1, 3] -> Pair(13, 17)
  1 contexts: Pair(1, Pair(2, 3))
  ./paths_opt:
  2 [0] -> Pair(Pair(0, 0), 6)
  4 [0, 1] -> Pair(Pair(0, 5), 6)
  8 [0, 1, 2] -> Pair(Pair(12, 5), 6)
  4 [1, 5] -> Pair(Err(1), 5)
  16 [1, 2, 4, 5] -> Pair(Ok(Pair(Err(2), 4)), 5)
  32 [1, 2, 3, 4, 5] -> Pair(Ok(Pair(Ok(True), 4)), 5)
  32 [1, 2, 13, 14, 5] -> Pair(Ok(Pair(Ok(False), 24)), 15)
  4 [1, 2] -> Pair(12, 17)
  4 [1, 3] -> Pair(13, 17)
  1 contexts: Pair(1, Pair(2, 3))

Try every schedule when two locals overlap only while running and when each
belongs to a different arm. A local function can call itself before or after
a wait, even in a loop. Exercise wide, narrow and interleaved payloads.
Distinguish a loop that can wait twice per turn from a deep unfinished chain
built one reply at a time.

  $ fixture=storage
  $ both
  ./storage: local recursion: on return, across waits, across turns
  five chains: immediate, every wait, each first wait, mixed
  loop: 64 schedules, 50001 immediate or waiting turns
  50000 callers: drained, waited again, cancelled
  ./storage_opt: local recursion: on return, across waits, across turns
  five chains: immediate, every wait, each first wait, mixed
  loop: 64 schedules, 50001 immediate or waiting turns
  50000 callers: drained, waited again, cancelled

Check powers against binary64 words, including the sign of zero. Start
without scratch space and fill it with unrelated data before each retry.
Some near-midpoints must ask the caller for more than the initial 128 bits.

  $ fixture=power
  $ both
  ./power: powers: 16 direct, 19 at 128 bits, 4 refined
  ./power_opt: powers: 16 direct, 19 at 128 bits, 4 refined

Nesting the rest of the let under each successful step made even the
indentation quadratic. So did nesting a long chain of choices in the then
arm. With fixed-size payloads, four times as many steps should produce
well under eight times the C, whichever way the choices nest.

  $ bytes() {
  >   awk -v shape="$1" -v n="$2" 'BEGIN {
  >     if (shape == "steps") {
  >       print "fun many(f, x0) = Pair(let"
  >       for (i = 1; i <= n; ++i) printf "  Ok(x%d) <- f(x%d)\n", i, i - 1
  >       print "in Ok(x" n "), f(0))"
  >     } else {
  >       print "fun many(f, flag) = Pair("
  >       for (i = 1; i <= n; ++i)
  >         printf (shape == "then" ? "if flag then " : "if flag then f(1) else ")
  >       printf "f(0)"
  >       if (shape == "then") for (i = 1; i <= n; ++i) printf " else f(1)"
  >       print ", f(2))"
  >     }
  >     print "main = 0"
  >   }' > many.nite
  >   ./emit.exe many.nite many > many.inc && wc -c < many.inc
  > }
  $ growth() {
  >   small=$(bytes "$1" 64) && large=$(bytes "$1" 256) && test "$large" -lt "$((8 * small))"
  > }
  $ growth steps
  $ growth then
  $ growth else

Count the emitted storage descriptions too. Summing every answer used to
emit a triangular number of individual saves and restores.

  $ ./emit.exe --chains 64 > small.inc
  $ ./emit.exe --chains 256 > large.inc
  $ test "$(wc -c < large.inc)" -lt "$((8 * $(wc -c < small.inc)))"
