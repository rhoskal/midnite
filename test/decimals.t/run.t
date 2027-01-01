A decimal displays its value, not its scaled integer or the original spelling.

  $ midnite run decimal.nite
  Pair(Some(-170141183460469231731.687303715884105728), Some(19.9))
  $ echo 'main = Int.to_dec(-9223372036854775808)' > whole.nite
  $ midnite run whole.nite
  -9223372036854775808.0

An importer can reject an overflowing row and an inexact price separately,
then keep calculating with the rows that follow them.

  $ printf '19.99\n100000000000000000000\n1.0e-19\n0.01' > prices
  $ midnite run rows.nite --allow-read=prices
  59.97
  out of range
  invalid price
  0.03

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

Run the compiled operators, checked functions and fixed-width native reference against
one set of exact answers, including failures at individual steps.

  $ midnite build decimal.nite
  Compiled decimal.nite to decimal.mjs
  $ node --input-type=module < check.mjs
