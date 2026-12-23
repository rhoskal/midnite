Run sum_to at -O0 with sibling-call elimination disabled, then at -O2.
Check each build against the expected answers and exit codes.

  $ both() {
  >   for program in ./sum_to ./sum_to_opt; do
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
