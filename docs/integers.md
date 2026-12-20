# Checked 64-bit integers

**Status.** This is the design. The
[JavaScript backend](language.md#javascript-output) still uses `Number` for
`Int`, and the lexer still rejects the digits of the smallest `Int` even
after a minus. The two changes can be made and tested separately. Neither
adds a type, operator or library function.

```midnite
main = 2 ^ 53 + 1 == 2 ^ 53
```

This must print `False`. Both numbers fit. Today it prints `True`, even
though the backend rejects either number written out in decimal.

## What a program can observe

An `Int` is a whole number from −9,223,372,036,854,775,808 to
9,223,372,036,854,775,807 inclusive. The limits below are called `low` and
`high` for brevity. These are not new names in scope.

- **Check the answer of each operation when it runs.** `high + 1 - 1`
  stops at the addition. An unchosen branch does not stop. Keep the usual
  [evaluation order](language.md#evaluation-order), including across waits.
  Overflow stops the program with `runtime error: integer overflow`. It is
  not an effect or a value, and follows the same rules for cleanup and
  [examples](language.md#running-the-examples) as division by zero.
- **Check `+`, binary and unary `-`, `*`, `div` and `^`.** Neither wrap nor
  saturate. `-low` overflows, as does `low div -1`.
- **`div` rounds down.** A nonzero `mod` has the sign of the divisor.
  `low mod -1` gives `0`: only the remainder needs to fit, not the quotient
  or the product in `(a div b) * b + a mod b`. Division and remainder by
  zero keep their own errors.
- **Powers bind more tightly than negation.** `(-2) ^ 63` gives `low`;
  `-2 ^ 63` overflows before the minus. Keep `0 ^ 0 == 1` and the error
  for a negative exponent. Use exponentiation by squaring, checking each
  multiplication. Do not square the last factor after it has been used or
  construct a huge power just to find out it does not fit.
- **Reading a number from text is still fallible.** `String.to_int` reads
  decimal only, including leading zeros and `-0`. Check the spelling and
  range before converting, without passing through a `Float` or constructing
  an unbounded integer from a long input. Invalid or out-of-range text gives
  `None`. `Int.to_string`, `midnite run` and failed examples write decimal.
- **Conversions are explicit.** `Int.to_float` gives the nearest `Float`
  (ties to even on JavaScript). A conversion back rounds, floors, takes the
  ceiling or truncates first, then checks the resulting whole number. Reject
  non-finite results and anything outside the range with the existing
  conversion error. `Int.to_float(high)` rounds to 2^63 on JavaScript,
  which does **not** convert back. `Int.to_char` still gives `None` for
  anything outside the Unicode scalar values.

## JavaScript boundary

Use a `bigint` for **every** Midnite `Int`, including small values, literals
and patterns, elements of lists, constructor data, handler state, operation
arguments and callback results. Check the range at the operation, not at the
next use. A temporary product can be wider than 64 bits; a Midnite value
cannot. The same rule applies to the embedded library.

This changes the interface of modules written by `midnite build`. Rebuild
all modules together. For `fun next(n) = n + 1`, a JavaScript caller writes
`next(41n)` and receives `42n`. The caller supplies values of the declared
types, including in-range `bigint`s, just as it supplies a valid constructor
or callback. There is no adapter for `number` arguments. Midnite source and
printed values never have JavaScript's `n` suffix.

| Boundary | Rule |
|---|---|
| `Float`, `Char` | Stay `number`s. Convert a character to `bigint` at `Char.to_int` and back only after the scalar check in `Int.to_char`. |
| Generic comparisons and patterns | Compare exact values, including inside declared types. Do not subtract and narrow to compare. |
| Strings | `String.length` returns a `bigint` counting characters. Bound a count by the string before using it as a host index. UTF-16 offsets stay host numbers. |
| Lists and padding | Stop `List.range` at the inclusive lower endpoint, before subtracting one. Return no padding for a width below the length without subtracting from `low`. |
| `Task.map` | A limit of one or less still means one. Compare the active count to the limit without rounding the limit. |
| Timers | Keep delays and simulated deadlines exact. A host timer may take a bounded `number` of milliseconds at a time. A deadline can exceed `high`: it is internal to the scheduler. |
| Compiler and host data | Operation slots, type parameter positions, array indices and file descriptors are not Midnite `Int`s. Keep them as host numbers. |

## Writing the minimum

The magnitude 9,223,372,036,854,775,808 is **not** a positive `Int`. Keep it
available to the parser only to recognize this one case. The `-` stays a
separate token. When the magnitude immediately follows a **prefix** `-` and
is its entire operand, the two together give `low`. In a pattern the same
pair matches `low`. Blanks between tokens make no difference. Use the value
of the digits, not a particular spelling or length.

| Source | Answer |
|---|---|
| `-9223372036854775808`, `- 9_223_372_036_854_775_808` | `low` |
| `-0x8000_0000_0000_0000`, `-0o1_000_000_000_000_000_000_000` | `low` |
| `-0b1` followed by 63 zeros | `low` |
| `(-9223372036854775808) ^ 0` | `1` |
| `-(-9223372036854775808)` | Runtime overflow |
| `9223372036854775808`, `0 - 9223372036854775808`, `-(9223372036854775808)` | Compile error at the positive number |
| `-9223372036854775808 ^ 0` | Compile error: the positive number is the base of the power |
| `-9223372036854775809`, `0xFFFF_FFFF_FFFF_FFFF` | Compile error: the magnitude is too large |

Only a signed, representable value reaches the type checker or code
generator. Neither taking the absolute value of `low` nor negating it in a
signed 64-bit host integer produces its positive magnitude.

## Acceptance checks

1. **Backend and library.** Use `high = 9223372036854775807` and
   `low = -high - 1` so these tests do not need the new spelling. Check
   arithmetic at both ends, including `high ^ 1`, `(-1) ^ high`, `2 ^ high`,
   `low * -1`, `low - 1`, `high + 1`, and both signs of `div` and `mod`.
   Run the opening example, match adjacent integers above 2^53, and check
   their printed values inside a list. Import a built module from Node and
   pass a large integer into and out of a callback.
2. **Conversions and host calls.** Round-trip both endpoints through text;
   reject one beyond either. Check `Float` rounding at the boundaries,
   non-BMP characters, extreme counts and widths, and
   `List.range(low, ~through = low)`. Race two simulated delays of 2^53 + 1
   and 2^53 milliseconds, starting the slower one first. Exercise a real,
   cancellable long wait. A failing arithmetic example must not prevent
   the next example from running.
3. **Frontend.** Exercise the table above in expressions and the applicable
   rows in patterns. Check the diagnostic and location for the positive
   magnitude in each base. Two spellings of `low` in a `match` must make
   the second branch unreachable. Keep the tests for ordinary negation,
   powers, malformed digits and separator placement.

Operations on bits and shifts need a separate design. No decision here
changes the Boolean operators, adds base conversions to the library or
changes file permissions.
