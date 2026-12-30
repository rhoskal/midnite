# Int

Arithmetic and conversions for signed 64-bit integers.

The ordinary operators `+`, `-`, `*`, `div`, `mod` and `^` stop the
computation on failure. Write `Int.(…)` to check each step and get one
`Result`. Pass a `checked_` function as a callback to `List.try_fold`.

```
Int.(8 + 640 * 480 * 3) == Ok(921608)
Int.(Int.max_value + 1 - 1) == Err(Int.Overflow)
```

Calls don't extend the formula. Instead of `Int.(cap(w * h) + header)`,
bind `Ok(area) <- Int.(w * h)` first and use `Int.(cap(area) + header)`.
To choose ordinary arithmetic, calculate the argument outside the formula.

`checked_sum`, `mul_div` and `product_parts` let you ask for a result
that fits even when a step along the way would overflow.

To keep larger integers between operations, write `import Int.Wide`.
For operations on the bits of an `Int`, write `import Bitwise`.

- `Error`: Why an arithmetic operation couldn't give an `Int`. `Overflow` means the answer is outside `min_value` through `max_value`. `Inexact` means `Rounding.Exact` would have to discard a nonzero fraction.
- `Parts`: A quotient rounded towards zero, with the part left over kept as `remainder` divided by `divisor`. The divisor keeps its original sign.
- `checked_add`: The sum of two numbers.
- `checked_div`: The quotient rounded down, as with `div`.
- `checked_mod`: The remainder that goes with `div`. As with `mod`, a nonzero remainder has the divisor's sign. It fits even when the quotient doesn't.
- `checked_multiply`: The product of two numbers.
- `checked_negate`: The opposite of `n`. Only `min_value` has no opposite that fits.
- `checked_power`: Raise `base` to a nonnegative power. As with `^`, zero to the power zero is one.
- `checked_subtract`: The difference `left - right`, without needing `-right` to fit.
- `checked_sum`: Add all the numbers, checking only the final sum. Unlike a sequence of `checked_add` calls, the order of the numbers doesn't matter.
- `max_value`: The largest `Int`, 9223372036854775807.
- `min_value`: The smallest `Int`, -9223372036854775808.
- `mul_div`: Multiply `n` by `times` and divide by `over`, rounding once. Write `import Rounding` to choose the rule. All three numbers can be negative.
- `negate`: The opposite of `n`, just like ordinary `-n`. Negating `min_value` stops the computation, even when the call is inside a formula. Use `Int.(-n)` or `checked_negate` to handle that overflow instead.
- `product_parts`: Divide the exact product of `n` and `times` by `over`, keeping the remainder. Only a zero divisor or a quotient outside `Int` fails.
- `to_char`: The character with that number, or `None` when no character has it: a negative number, one from 55296 through 57343, which UTF-16 sets aside, and one beyond 1114111, the last.
- `to_string`: The decimal digits of the number, with a `-` in front of a negative one.

## `Error`

```midnite
type Error =
  | Overflow
  | DivisionByZero
  | NegativeExponent
  | Inexact
# derives Eq
```

Why an arithmetic operation couldn't give an `Int`. `Overflow` means
the answer is outside `min_value` through `max_value`. `Inexact` means
`Rounding.Exact` would have to discard a nonzero fraction.

```
Int.checked_subtract(0, Int.min_value) == Err(Int.Overflow)
```

## `Parts`

```midnite
type Parts = Parts(quotient : Int, remainder : Int, divisor : Int)
# derives Eq
```

A quotient rounded towards zero, with the part left over kept as
`remainder` divided by `divisor`. The divisor keeps its original sign.

```
Int.product_parts(-1, ~times = 1, ~over = 3)
  == Ok(Int.Parts(quotient = 0, remainder = -1, divisor = 3))
```

## `checked_add`

```midnite
fun checked_add(left : Int, right : Int) : Result<Int, Error>
```

The sum of two numbers.

```
Int.checked_add(40, 2) == Ok(42)
Int.checked_add(Int.max_value, 1) == Err(Int.Overflow)
```

## `checked_div`

```midnite
fun checked_div(left : Int, right : Int) : Result<Int, Error>
```

The quotient rounded down, as with `div`.

```
Int.checked_div(-7, 2) == Ok(-4)
Int.checked_div(1, 0) == Err(Int.DivisionByZero)
Int.checked_div(Int.min_value, -1) == Err(Int.Overflow)
```

## `checked_mod`

```midnite
fun checked_mod(left : Int, right : Int) : Result<Int, Error>
```

The remainder that goes with `div`. As with `mod`, a nonzero remainder
has the divisor's sign. It fits even when the quotient doesn't.

```
Int.checked_mod(-7, 2) == Ok(1)
Int.checked_mod(7, -2) == Ok(-1)
Int.checked_mod(Int.min_value, -1) == Ok(0)
Int.checked_mod(1, 0) == Err(Int.DivisionByZero)
```

## `checked_multiply`

```midnite
fun checked_multiply(left : Int, right : Int) : Result<Int, Error>
```

The product of two numbers.

```
Int.checked_multiply(7, -6) == Ok(-42)
Int.checked_multiply(Int.max_value, 2) == Err(Int.Overflow)
```

## `checked_negate`

```midnite
fun checked_negate(n : Int) : Result<Int, Error>
```

The opposite of `n`. Only `min_value` has no opposite that fits.

```
Int.checked_negate(-42) == Ok(42)
Int.checked_negate(Int.min_value) == Err(Int.Overflow)
Int.(-Int.min_value) == Err(Int.Overflow)
```

## `checked_power`

```midnite
fun checked_power(base : Int, ~exponent : Int) : Result<Int, Error>
```

Raise `base` to a nonnegative power. As with `^`, zero to the power
zero is one.

```
Int.checked_power(-2, ~exponent = 63) == Ok(Int.min_value)
Int.checked_power(2, ~exponent = 63) == Err(Int.Overflow)
Int.checked_power(2, ~exponent = -1) == Err(Int.NegativeExponent)
```

## `checked_subtract`

```midnite
fun checked_subtract(left : Int, right : Int) : Result<Int, Error>
```

The difference `left - right`, without needing `-right` to fit.

```
Int.checked_subtract(-1, Int.min_value) == Ok(Int.max_value)
Int.checked_subtract(Int.min_value, 1) == Err(Int.Overflow)
```

## `checked_sum`

```midnite
fun checked_sum(numbers : List<Int>) : Result<Int, Error>
```

Add all the numbers, checking only the final sum. Unlike a sequence
of `checked_add` calls, the order of the numbers doesn't matter.

```
Int.checked_sum([]) == Ok(0)
Int.checked_sum([Int.max_value, 1, -1]) == Ok(Int.max_value)
Int.checked_sum([Int.max_value, 1]) == Err(Int.Overflow)
```

## `max_value`

```midnite
max_value : Int
```

The largest `Int`, 9223372036854775807.

```
Int.max_value == 0x7FFF_FFFF_FFFF_FFFF
```

## `min_value`

```midnite
min_value : Int
```

The smallest `Int`, -9223372036854775808.

```
Int.min_value == -0x8000_0000_0000_0000
```

## `mul_div`

```midnite
fun mul_div(n : Int, ~times : Int, ~over : Int, ~rounding : Rounding.Mode) : Result<Int, Error>
```

Multiply `n` by `times` and divide by `over`, rounding once. Write
`import Rounding` to choose the rule. All three numbers can be negative.

A zero divisor gives `DivisionByZero`. With `Rounding.Exact`, any
nonzero remainder gives `Inexact` even if the quotient is too large.
Otherwise only the rounded answer needs to fit in an `Int`.

```
Int.mul_div(Int.max_value, ~times = 2, ~over = 2, ~rounding = Rounding.Exact)
  == Ok(Int.max_value)
Int.mul_div(125, ~times = 10, ~over = 100, ~rounding = Rounding.NearestEven) == Ok(12)
Int.mul_div(125, ~times = 10, ~over = 100, ~rounding = Rounding.Exact) == Err(Int.Inexact)
```

## `negate`

```midnite
fun negate(n : Int) : Int
```

The opposite of `n`, just like ordinary `-n`. Negating `min_value` stops
the computation, even when the call is inside a formula. Use `Int.(-n)`
or `checked_negate` to handle that overflow instead.

```
List.map([3, 0, -2], Int.negate) == [-3, 0, 2]
```

## `product_parts`

```midnite
fun product_parts(n : Int, ~times : Int, ~over : Int) : Result<Parts, Error>
```

Divide the exact product of `n` and `times` by `over`, keeping the
remainder. Only a zero divisor or a quotient outside `Int` fails.

Unlike `div` and `mod`, the quotient rounds towards zero and a nonzero
remainder has the sign of the product. Its magnitude is less than the
divisor's. This keeps the sign of a share smaller than one whole unit.

```
Int.product_parts(-7, ~times = 2, ~over = 3)
  == Ok(Int.Parts(quotient = -4, remainder = -2, divisor = 3))
```

## `to_char`

```midnite
fun to_char(n : Int) : Option<Char>
```

The character with that number, or `None` when no character has it: a
negative number, one from 55296 through 57343, which UTF-16 sets aside, and
one beyond 1114111, the last.

```
Int.to_char(97) == Some('a')
Int.to_char(-1) == None
Int.to_char(55296) == None
```

## `to_string`

```midnite
fun to_string(n : Int) : String
```

The decimal digits of the number, with a `-` in front of a negative one.

```
Int.to_string(42) == "42"
Int.to_string(-7) == "-7"
```
