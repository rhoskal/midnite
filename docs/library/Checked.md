# Checked

Decimal and integer arithmetic with failures as values.

Write `import Checked`. Choose `_dec` for `Dec` arithmetic or `_int`
for `Int` arithmetic. Join steps with `<-` to stop at the first error.
A failure in an argument is not caught by the call.

```
(let
   Ok(items) <- Checked.multiply_dec(19.99, 3)
 in Checked.add_dec(items, 4.0)) == Ok(63.97)
```

- `Error`: The result does not fit, a divisor is zero, an `Int` power has a negative exponent, or the number of decimal places is outside 0 through 18. Rounding itself is not a failure, even when the answer rounds to zero.
- `abs_dec`: Like `Dec.abs`, but return the error for the smallest `Dec`.
- `abs_int`: Like `Int.abs`, but return the error for the smallest `Int`.
- `add_dec`: The exact sum, if it fits.
- `add_int`: The integer sum, if it fits.
- `divide_dec`: Divide, rounding once to 18 decimal places, nearest with ties to even.
- `divide_int`: Like `div`, round down. A zero divisor and the smallest `Int` divided by `-1` are errors.
- `gcd_int`: The nonnegative greatest common divisor, if it fits. Two zeros give zero.
- `lcm_int`: The nonnegative least common multiple, if it fits. A zero on either side gives zero.
- `multiply_dec`: Multiply, rounding once to 18 decimal places, nearest with ties to even. Only the rounded product needs to fit.
- `multiply_int`: The integer product, if it fits.
- `negate_dec`: Reverse the sign. Only the smallest `Dec` overflows.
- `negate_int`: Reverse the sign. Only the smallest `Int` overflows.
- `power_dec`: Raise `base` to an integer power. For a negative exponent, first divide one by the base. Square from the low bit of the exponent's magnitude, multiplying the answer by each power selected. Round and check every multiplication. An exponent of zero always gives one.
- `power_int`: Raise an `Int` to a non-negative power. An exponent of zero gives one.
- `remainder_int`: Like `mod`, give a nonzero remainder the divisor's sign. The quotient need not fit, but the divisor must not be zero.
- `round_dec`: Like `Dec.round`, but return the error instead of stopping.
- `subtract_dec`: The exact difference, if it fits.
- `subtract_int`: The integer difference. Only the difference must fit, not `-right`.
- `sum_dec`: Add from left to right, starting at `0.0`. Stop at the first running total that overflows, even if a later amount would bring it back in range.
- `sum_int`: Add from left to right, starting at `0`. Stop at the first running total that overflows, even if the final sum would fit.

## `Error`

```midnite
type Error =
  | Overflow
  | DivisionByZero
  | NegativeExponent
  | InvalidPlaces
# derives Eq
```

The result does not fit, a divisor is zero, an `Int` power has a
negative exponent, or the number of decimal places is outside 0 through
18. Rounding itself is not a failure, even when the answer rounds to zero.

```
Checked.power_dec(0.0, ~exponent = -1) == Err(Checked.DivisionByZero)
```

## `abs_dec`

```midnite
fun abs_dec(n : Dec) : Result<Dec, Error>
```

Like `Dec.abs`, but return the error for the smallest `Dec`.

```
Checked.abs_dec(-170141183460469231731.687303715884105728) == Err(Checked.Overflow)
```

## `abs_int`

```midnite
fun abs_int(n : Int) : Result<Int, Error>
```

Like `Int.abs`, but return the error for the smallest `Int`.

```
Checked.abs_int(-9223372036854775808) == Err(Checked.Overflow)
```

## `add_dec`

```midnite
fun add_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

The exact sum, if it fits.

```
Checked.add_dec(0.1, 0.2) == Ok(0.3)
```

## `add_int`

```midnite
fun add_int(left : Int, right : Int) : Result<Int, Error>
```

The integer sum, if it fits.

```
Checked.add_int(9223372036854775807, 1) == Err(Checked.Overflow)
```

## `divide_dec`

```midnite
fun divide_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

Divide, rounding once to 18 decimal places, nearest with ties to even.

```
Checked.divide_dec(1.0, 3) == Ok(0.333333333333333333)
Checked.divide_dec(1.0, 0) == Err(Checked.DivisionByZero)
```

## `divide_int`

```midnite
fun divide_int(left : Int, right : Int) : Result<Int, Error>
```

Like `div`, round down. A zero divisor and the smallest `Int` divided
by `-1` are errors.

```
Checked.divide_int(-7, 2) == Ok(-4)
Checked.divide_int(1, 0) == Err(Checked.DivisionByZero)
```

## `gcd_int`

```midnite
fun gcd_int(left : Int, right : Int) : Result<Int, Error>
```

The nonnegative greatest common divisor, if it fits. Two zeros give zero.

```
Checked.gcd_int(-9223372036854775808, 0) == Err(Checked.Overflow)
Checked.gcd_int(-9223372036854775808, -1) == Ok(1)
```

## `lcm_int`

```midnite
fun lcm_int(left : Int, right : Int) : Result<Int, Error>
```

The nonnegative least common multiple, if it fits. A zero on either
side gives zero.

```
Checked.lcm_int(9223372036854775807, 2) == Err(Checked.Overflow)
Checked.lcm_int(-6, 8) == Ok(24)
```

## `multiply_dec`

```midnite
fun multiply_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

Multiply, rounding once to 18 decimal places, nearest with ties to even.
Only the rounded product needs to fit.

```
Checked.multiply_dec(100.0, 2) == Ok(200.0)
Checked.multiply_dec(4_000_000_000, 4_000_000_000) == Ok(16000000000000000000.0)
Checked.multiply_int(4_000_000_000, 4_000_000_000) == Err(Checked.Overflow)
```

## `multiply_int`

```midnite
fun multiply_int(left : Int, right : Int) : Result<Int, Error>
```

The integer product, if it fits.

```
Checked.multiply_int(-9223372036854775808, -1) == Err(Checked.Overflow)
```

## `negate_dec`

```midnite
fun negate_dec(n : Dec) : Result<Dec, Error>
```

Reverse the sign. Only the smallest `Dec` overflows.

```
Checked.negate_dec(-7.0) == Ok(7.0)
```

## `negate_int`

```midnite
fun negate_int(n : Int) : Result<Int, Error>
```

Reverse the sign. Only the smallest `Int` overflows.

```
Checked.negate_int(-9223372036854775808) == Err(Checked.Overflow)
```

## `power_dec`

```midnite
fun power_dec(base : Dec, ~exponent : Int) : Result<Dec, Error>
```

Raise `base` to an integer power. For a negative exponent, first divide
one by the base. Square from the low bit of the exponent's magnitude,
multiplying the answer by each power selected. Round and check every
multiplication. An exponent of zero always gives one.

```
Checked.power_dec(2.0, ~exponent = -3) == Ok(0.125)
Checked.power_dec(10.0, ~exponent = 21) == Err(Checked.Overflow)
```

## `power_int`

```midnite
fun power_int(base : Int, ~exponent : Int) : Result<Int, Error>
```

Raise an `Int` to a non-negative power. An exponent of zero gives one.

```
Checked.power_int(-2, ~exponent = 63) == Ok(-9223372036854775808)
Checked.power_int(2, ~exponent = -1) == Err(Checked.NegativeExponent)
```

## `remainder_int`

```midnite
fun remainder_int(left : Int, right : Int) : Result<Int, Error>
```

Like `mod`, give a nonzero remainder the divisor's sign. The quotient
need not fit, but the divisor must not be zero.

```
Checked.remainder_int(-7, 2) == Ok(1)
Checked.remainder_int(-9223372036854775808, -1) == Ok(0)
```

## `round_dec`

```midnite
fun round_dec(n : Dec, ~places : Int, ~mode : Dec.Rounding) : Result<Dec, Error>
```

Like `Dec.round`, but return the error instead of stopping.

```
Checked.round_dec(1.0, ~places = 19, ~mode = Dec.TiesToEven) ==
  Err(Checked.InvalidPlaces)
```

## `subtract_dec`

```midnite
fun subtract_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

The exact difference, if it fits.

```
Checked.subtract_dec(2.0, 7.0) == Ok(-5.0)
```

## `subtract_int`

```midnite
fun subtract_int(left : Int, right : Int) : Result<Int, Error>
```

The integer difference. Only the difference must fit, not `-right`.

```
Checked.subtract_int(-1, -9223372036854775808) == Ok(9223372036854775807)
```

## `sum_dec`

```midnite
fun sum_dec(list : List<Dec>) : Result<Dec, Error>
```

Add from left to right, starting at `0.0`. Stop at the first running
total that overflows, even if a later amount would bring it back in range.

```
Checked.sum_dec([]) == Ok(0.0)
Checked.sum_dec([19.90, 2.50, -1]) == Ok(21.40)
Checked.sum_dec([1.0e20, 1.0e20, -1.0e20]) == Err(Checked.Overflow)
```

## `sum_int`

```midnite
fun sum_int(list : List<Int>) : Result<Int, Error>
```

Add from left to right, starting at `0`. Stop at the first running
total that overflows, even if the final sum would fit.

```
Checked.sum_int([]) == Ok(0)
Checked.sum_int([45, 30, 15]) == Ok(90)
Checked.sum_int([9223372036854775807, 1, -1]) == Err(Checked.Overflow)
```
