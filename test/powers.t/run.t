The low bits of a large Int exponent can decide whether the result is finite.

  $ midnite run powers.nite
  Pair(1.7976931348623155e+308, Infinity)

Compare the compiled operator and named function with the native reference
on the same binary64 inputs, without going through decimal text or host pow.

  $ midnite build powers.nite
  Compiled powers.nite to powers.mjs
  $ node --input-type=module < check.mjs
