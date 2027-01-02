# Checked

Decimal and integer arithmetic with failures as values.

Write `import Checked`. Choose `_dec` for `Dec` arithmetic or `_int`
for `Int` arithmetic. Join steps with `<-` to stop at the first error.
A failure in an argument is not caught by the call.

**Example**

```midnite
(let
   Ok(items) <- Checked.multiply_dec(19.99, 3)
 in Checked.add_dec(items, 4.0)) == Ok(63.97)
```

**24 stable** · Since 0.1.0

- `Error`: Why a checked arithmetic operation failed.
- `abs_dec`: The magnitude of `n`, or `Err(Overflow)` for the smallest `Dec`.
- `abs_int`: The magnitude of `n`, or `Err(Overflow)` for the smallest `Int`.
- `add_dec`: The exact decimal sum, or `Err(Overflow)` if it doesn't fit.
- `add_int`: The integer sum, or `Err(Overflow)` if it doesn't fit.
- `divide_dec`: Divide, rounding once to 18 decimal places, nearest with ties to even.
- `divide_int`: Divide `left` by `right`, rounding down as with `div`.
- `format_dec`: Write `n` with a fixed number of decimal places, as in `Dec.format`.
- `gcd_int`: The nonnegative greatest common divisor, or `Err(Overflow)`.
- `lcm_int`: The nonnegative least common multiple, or `Err(Overflow)`.
- `mul_div_dec`: Round `n * times / over` once, as in `Dec.mul_div`.
- `mul_div_int`: Divide the exact product of `n` and `times` by `over`, as in `Int.mul_div`.
- `multiply_dec`: Multiply, rounding once to 18 decimal places, nearest with ties to even.
- `multiply_int`: The integer product, or `Err(Overflow)` if it doesn't fit.
- `negate_dec`: Reverse the sign of `n`, returning `Err(Overflow)` for the smallest `Dec`.
- `negate_int`: Reverse the sign of `n`, returning `Err(Overflow)` for the smallest `Int`.
- `power_dec`: Raise a decimal `base` to an integer power.
- `power_int`: Raise an `Int` to a nonnegative power.
- `remainder_int`: The remainder of `left mod right`, or `Err(DivisionByZero)`.
- `round_dec`: Round `n` to `places` decimal places using `mode`, as in `Dec.round`.
- `subtract_dec`: The exact decimal difference `left - right`, or `Err(Overflow)`.
- `subtract_int`: The integer difference `left - right`, or `Err(Overflow)`.
- `sum_dec`: Add decimals from left to right, starting at `0.0`.
- `sum_int`: Add integers from left to right, starting at `0`.

## `Error`

```midnite
type Error =
  | Overflow
  | DivisionByZero
  | NegativeExponent
  | InvalidPlaces
# derives Eq
```

Why a checked arithmetic operation failed.

`Overflow` means a result doesn't fit. `DivisionByZero` includes
raising decimal zero to a negative power. `NegativeExponent` applies
only to `Int` powers. `InvalidPlaces` means the requested number of
decimal places is outside `0` through `18`.

Rounding itself isn't a failure, even when the result rounds to zero.

**Example**

```midnite
Checked.power_dec(0.0, ~exponent = -1) == Err(Checked.DivisionByZero)
```

**Stable** · Since 0.1.0

## `abs_dec`

```midnite
fun abs_dec(n : Dec) : Result<Dec, Error>
```

The magnitude of `n`, or `Err(Overflow)` for the smallest `Dec`.

**Example**

```midnite
Checked.abs_dec(-170141183460469231731.687303715884105728) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `abs_int`

```midnite
fun abs_int(n : Int) : Result<Int, Error>
```

The magnitude of `n`, or `Err(Overflow)` for the smallest `Int`.

**Example**

```midnite
Checked.abs_int(-9223372036854775808) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `add_dec`

```midnite
fun add_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

The exact decimal sum, or `Err(Overflow)` if it doesn't fit.

**Example**

```midnite
Checked.add_dec(0.1, 0.2) == Ok(0.3)
```

**Stable** · Since 0.1.0

## `add_int`

```midnite
fun add_int(left : Int, right : Int) : Result<Int, Error>
```

The integer sum, or `Err(Overflow)` if it doesn't fit.

**Example**

```midnite
Checked.add_int(9223372036854775807, 1) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `divide_dec`

```midnite
fun divide_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

Divide, rounding once to 18 decimal places, nearest with ties to even.

Return `Err(DivisionByZero)` for a zero divisor, or `Err(Overflow)`
if the rounded quotient doesn't fit.

**Example**

```midnite
Checked.divide_dec(1.0, 3) == Ok(0.333333333333333333)
Checked.divide_dec(1.0, 0) == Err(Checked.DivisionByZero)
```

**Stable** · Since 0.1.0

## `divide_int`

```midnite
fun divide_int(left : Int, right : Int) : Result<Int, Error>
```

Divide `left` by `right`, rounding down as with `div`.

A zero divisor gives `Err(DivisionByZero)`. Dividing the smallest
`Int` by `-1` gives `Err(Overflow)`.

**Example**

```midnite
Checked.divide_int(-7, 2) == Ok(-4)
Checked.divide_int(1, 0) == Err(Checked.DivisionByZero)
```

**Stable** · Since 0.1.0

## `format_dec`

```midnite
fun format_dec(n : Dec, ~places : Int, ~mode : Dec.Rounding) : Result<String, Error>
```

Write `n` with a fixed number of decimal places, as in `Dec.format`.

As with `Checked.round_dec`, return `Err(InvalidPlaces)` for a count
outside `0` through `18`, or `Err(Overflow)` if the rounded value
doesn't fit in a `Dec`.

**Example**

```midnite
Checked.format_dec(7, ~places = 2, ~mode = Dec.TiesToEven) == Ok("7.00")
Checked.format_dec(170141183460469231731.5, ~places = 0, ~mode = Dec.Ceiling) ==
  Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `gcd_int`

```midnite
fun gcd_int(left : Int, right : Int) : Result<Int, Error>
```

The nonnegative greatest common divisor, or `Err(Overflow)`.

Two zeros give zero. Only a result of `2 ^ 63` overflows.

**Example**

```midnite
Checked.gcd_int(-9223372036854775808, 0) == Err(Checked.Overflow)
Checked.gcd_int(-9223372036854775808, -1) == Ok(1)
```

**Stable** · Since 0.1.0

## `lcm_int`

```midnite
fun lcm_int(left : Int, right : Int) : Result<Int, Error>
```

The nonnegative least common multiple, or `Err(Overflow)`.

A zero on either side gives zero.

**Example**

```midnite
Checked.lcm_int(9223372036854775807, 2) == Err(Checked.Overflow)
Checked.lcm_int(-6, 8) == Ok(24)
```

**Stable** · Since 0.1.0

## `mul_div_dec`

```midnite
fun mul_div_dec(n : Dec, ~times : Dec, ~over : Dec, ~places : Int, ~mode : Dec.Rounding) : Result<Dec, Error>
```

Round `n * times / over` once, as in `Dec.mul_div`.

If `places` is outside `0` through `18`, return `Err(InvalidPlaces)`.
Otherwise a zero divisor gives `Err(DivisionByZero)` and a rounded
result outside the `Dec` range gives `Err(Overflow)`. The product
itself need not fit.

**Example**

```midnite
Checked.mul_div_dec(1.0e20, ~times = 3, ~over = 4, ~places = 2, ~mode = Dec.TiesToEven)
  == Ok(7.5e19)
Checked.mul_div_dec(10, ~times = 3, ~over = 0, ~places = 2, ~mode = Dec.TiesToEven)
  == Err(Checked.DivisionByZero)
```

**Stable** · Since 0.1.0

## `mul_div_int`

```midnite
fun mul_div_int(n : Int, ~times : Int, ~over : Int, ~mode : Dec.Rounding) : Result<Int, Error>
```

Divide the exact product of `n` and `times` by `over`, as in `Int.mul_div`.

A zero divisor gives `Err(DivisionByZero)`. Only the quotient rounded
using `mode` needs to fit in an `Int`. Otherwise return `Err(Overflow)`.

**Example**

```midnite
Checked.mul_div_int(9223372036854775807, ~times = 2, ~over = 2, ~mode = Dec.Floor)
  == Ok(9223372036854775807)
Checked.mul_div_int(10, ~times = 3, ~over = 0, ~mode = Dec.Ceiling)
  == Err(Checked.DivisionByZero)
```

**Stable** · Since 0.1.0

## `multiply_dec`

```midnite
fun multiply_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

Multiply, rounding once to 18 decimal places, nearest with ties to even.

Only the rounded product needs to fit. Otherwise return `Err(Overflow)`.

**Example**

```midnite
Checked.multiply_dec(100.0, 2) == Ok(200.0)
Checked.multiply_dec(4_000_000_000, 4_000_000_000) == Ok(16000000000000000000.0)
Checked.multiply_int(4_000_000_000, 4_000_000_000) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `multiply_int`

```midnite
fun multiply_int(left : Int, right : Int) : Result<Int, Error>
```

The integer product, or `Err(Overflow)` if it doesn't fit.

**Example**

```midnite
Checked.multiply_int(-9223372036854775808, -1) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `negate_dec`

```midnite
fun negate_dec(n : Dec) : Result<Dec, Error>
```

Reverse the sign of `n`, returning `Err(Overflow)` for the smallest `Dec`.

**Example**

```midnite
Checked.negate_dec(-7.0) == Ok(7.0)
```

**Stable** · Since 0.1.0

## `negate_int`

```midnite
fun negate_int(n : Int) : Result<Int, Error>
```

Reverse the sign of `n`, returning `Err(Overflow)` for the smallest `Int`.

**Example**

```midnite
Checked.negate_int(-9223372036854775808) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `power_dec`

```midnite
fun power_dec(base : Dec, ~exponent : Int) : Result<Dec, Error>
```

Raise a decimal `base` to an integer power.

A zero exponent gives one. A negative exponent first takes the rounded
reciprocal, returning `Err(DivisionByZero)` if `base` is zero.
As with `^`, repeated squaring starts at the lowest bit of the exponent's
magnitude. Each multiplication rounds and can return `Err(Overflow)`.

**Example**

```midnite
Checked.power_dec(2.0, ~exponent = -3) == Ok(0.125)
Checked.power_dec(10.0, ~exponent = 21) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `power_int`

```midnite
fun power_int(base : Int, ~exponent : Int) : Result<Int, Error>
```

Raise an `Int` to a nonnegative power.

A zero exponent gives one. A negative exponent gives `Err(NegativeExponent)`.
If the power doesn't fit, the result is `Err(Overflow)`.

**Example**

```midnite
Checked.power_int(-2, ~exponent = 63) == Ok(-9223372036854775808)
Checked.power_int(2, ~exponent = -1) == Err(Checked.NegativeExponent)
```

**Stable** · Since 0.1.0

## `remainder_int`

```midnite
fun remainder_int(left : Int, right : Int) : Result<Int, Error>
```

The remainder of `left mod right`, or `Err(DivisionByZero)`.

A nonzero remainder has the divisor's sign. The quotient need not fit.

**Example**

```midnite
Checked.remainder_int(-7, 2) == Ok(1)
Checked.remainder_int(-9223372036854775808, -1) == Ok(0)
```

**Stable** · Since 0.1.0

## `round_dec`

```midnite
fun round_dec(n : Dec, ~places : Int, ~mode : Dec.Rounding) : Result<Dec, Error>
```

Round `n` to `places` decimal places using `mode`, as in `Dec.round`.

Return `Err(InvalidPlaces)` for a count outside `0` through `18`, or
`Err(Overflow)` if the rounded result doesn't fit.

**Example**

```midnite
Checked.round_dec(1.0, ~places = 19, ~mode = Dec.TiesToEven) ==
  Err(Checked.InvalidPlaces)
```

**Stable** · Since 0.1.0

## `subtract_dec`

```midnite
fun subtract_dec(left : Dec, right : Dec) : Result<Dec, Error>
```

The exact decimal difference `left - right`, or `Err(Overflow)`.

**Example**

```midnite
Checked.subtract_dec(2.0, 7.0) == Ok(-5.0)
```

**Stable** · Since 0.1.0

## `subtract_int`

```midnite
fun subtract_int(left : Int, right : Int) : Result<Int, Error>
```

The integer difference `left - right`, or `Err(Overflow)`.

Only the difference must fit, not `-right`.

**Example**

```midnite
Checked.subtract_int(-1, -9223372036854775808) == Ok(9223372036854775807)
```

**Stable** · Since 0.1.0

## `sum_dec`

```midnite
fun sum_dec(list : List<Dec>) : Result<Dec, Error>
```

Add decimals from left to right, starting at `0.0`.

Return `Err(Overflow)` at the first running total that doesn't fit,
even if a later amount would bring it back in range.

**Example**

```midnite
Checked.sum_dec([]) == Ok(0.0)
Checked.sum_dec([19.90, 2.50, -1]) == Ok(21.40)
Checked.sum_dec([1.0e20, 1.0e20, -1.0e20]) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0

## `sum_int`

```midnite
fun sum_int(list : List<Int>) : Result<Int, Error>
```

Add integers from left to right, starting at `0`.

Return `Err(Overflow)` at the first running total that doesn't fit,
even if the final sum would fit.

**Example**

```midnite
Checked.sum_int([]) == Ok(0)
Checked.sum_int([45, 30, 15]) == Ok(90)
Checked.sum_int([9223372036854775807, 1, -1]) == Err(Checked.Overflow)
```

**Stable** · Since 0.1.0
