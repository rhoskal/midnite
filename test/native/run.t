The same sum_to as in cli.t/loop.nite, with no JavaScript or scheduler.
Each turn adds the old n, not the n for the next turn.

  $ ./sum_to 10000000 0
  50000005000000

On the last turn, adding one either just fits or overflows.

  $ ./sum_to 3 9223372036854775801
  9223372036854775807
  $ ./sum_to 3 9223372036854775802
  runtime error: integer overflow
  [1]

The smallest integer is a valid answer. Subtracting one from it isn't.

  $ ./sum_to 0 -9223372036854775808
  -9223372036854775808
  $ ./sum_to -9223372036854775808 0
  runtime error: integer overflow
  [1]
