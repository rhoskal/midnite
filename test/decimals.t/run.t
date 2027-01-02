A decimal displays its value, not its scaled integer or the original spelling.

  $ midnite run decimal.nite
  Pair(Some(-170141183460469231731.687303715884105728), Some(19.9))
  $ echo 'main = Int.to_dec(-9223372036854775808)' > whole.nite
  $ midnite run whole.nite
  -9223372036854775808.0

An importer can reject an overflowing row and an inexact price separately,
then keep printing totals to two places. The fourth price fits when tripled
but rounding that total to cents overflows.

  $ printf '19.90\n100000000000000000000\n1.0e-19\n56713727820156410577.229\n6.665\n0.01' > prices
  $ midnite run rows.nite --allow-read=prices
  59.70
  out of range
  invalid price
  out of range
  20.00
  0.03

With Dec.format instead of Dec.try_format, invalid places stop the program
at the formatting call.

  $ printf 'import Arithmetic\nmain = Dec.format(7, ~places = 19, ~mode = Arithmetic.TiesToEven)\n' > places.nite
  $ midnite run places.nite
  runtime error: decimal places must be between 0 and 18 at places.nite:2:8
  midnite: the program exited with code 1
  [123]

A zero divisor in a single-rounding calculation points to the call.

  $ printf 'import Arithmetic\nmain = Dec.mul_div(1, 2, ~over = 0, ~places = 2, ~mode = Arithmetic.Floor)\n' > share.nite
  $ midnite run share.nite
  runtime error: division by zero at share.nite:2:8
  midnite: the program exited with code 1
  [123]

A later operation cannot bring an intermediate result back into range.

  $ echo 'main = 170141183460469231731.687303715884105727 + 1.0e-18 - 1.0e-18' > overflow.nite
  $ midnite run overflow.nite
  runtime error: decimal overflow at overflow.nite:1:8
  midnite: the program exited with code 1
  [123]
  $ echo 'main = 1.0 / (1.0e-10 * 1.0e-10)' > zero.nite
  $ midnite run zero.nite
  runtime error: division by zero at zero.nite:1:8
  midnite: the program exited with code 1
  [123]

Run the compiled operators, try_ functions, rounded Float conversion and
fixed-width native reference against one set of exact answers.

  $ midnite build decimal.nite
  Compiled decimal.nite to decimal.mjs
  $ node --input-type=module < check.mjs
