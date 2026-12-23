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
capturing closure must not affect the other invocation.

  $ fixture=piped_values
  $ both
  ./piped_values: 8 combinations of immediate and delayed answers
  Pair(red, Pair(green, blue))
  Pair(first!, Pair(input!, extra!))
  cancelled at each wait; late replies rejected even after reuse
  ./piped_values_opt: 8 combinations of immediate and delayed answers
  Pair(red, Pair(green, blue))
  Pair(first!, Pair(input!, extra!))
  cancelled at each wait; late replies rejected even after reuse
