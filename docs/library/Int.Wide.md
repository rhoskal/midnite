# Int.Wide

Exact integers for calculations that can outgrow `Int`.

Write `import Int.Wide as W exposing (Wide)`. A `Wide` grows as needed
up to `W.max_digits` decimal digits. Operations that can cross that
limit return a `Result`. They never drop digits to make an answer fit.

Use `Int.mul_div` instead if all you need is one wide product on the
way to an `Int`. Here the product itself is kept for another step.
Write `import Int.Wide` and `import Rounding` to try this example:

```
(let
   n = Int.Wide.from_int(Int.max_value)
   Ok(square) <- Int.Wide.multiply(n, n)
   Ok(total) <- Int.Wide.add(square, n)
 in Int.Wide.divide(total, n, ~rounding = Rounding.Exact))
  == Int.Wide.from_string("9223372036854775808")
```

- `Error`: `InvalidFormat` means the text isn't an integer. `TooManyDigits` means the input or the result is too long. `NegativeExponent` would require a fraction. Division by zero gives `DivisionByZero`; `Rounding.Exact` refuses a nonzero remainder with `Inexact`.
- `Wide`: A signed integer. Equality and order are numerical. There is one zero.
- `abs`: The magnitude of `n`.
- `add`: The exact sum, or `TooManyDigits` if the sum doesn't fit.
- `digit_count`: How many decimal digits are in the magnitude of `n`. Zero has one.
- `divide`: Divide by a signed, nonzero integer and round once to a whole number. Write `import Rounding` to choose the rule. A zero divisor always gives `DivisionByZero`. Use `Rounding.Exact` to require divisibility.
- `from_int`: Widen an `Int` without losing any digits.
- `from_string`: Read one or more digits `0` to `9` with an optional leading `-`. No space, `+`, underscores, point or exponent. More than `max_digits` characters after the optional sign gives `TooManyDigits` before any syntax check. Leading zeros count too.
- `gcd`: The nonnegative greatest common divisor. Two zeros give zero.
- `max_digits`: The maximum number of decimal digits in a value, excluding the sign. The limit applies to every result, even if the next operation would make it smaller.
- `multiply`: The exact product, or `TooManyDigits` if it doesn't fit.
- `negate`: The opposite of `n`. The limit is the same for either sign.
- `power_of_ten`: Ten raised to a nonnegative integer power. The result has `exponent + 1` digits. An exponent of `max_digits` or more gives `TooManyDigits` without constructing the power.
- `subtract`: The exact difference `left - right`, or `TooManyDigits` if it doesn't fit.
- `to_int`: Narrow the number, or give `None` if it doesn't fit in an `Int`.
- `to_string`: Write the decimal digits without leading zeros, with `-` only for a negative number. The result has at most `max_digits + 1` characters.

## `Error`

```midnite
type Error =
  | InvalidFormat
  | TooManyDigits
  | NegativeExponent
  | DivisionByZero
  | Inexact
# derives Eq
```

`InvalidFormat` means the text isn't an integer. `TooManyDigits` means
the input or the result is too long. `NegativeExponent` would require a
fraction. Division by zero gives `DivisionByZero`; `Rounding.Exact`
refuses a nonzero remainder with `Inexact`.

```
Int.Wide.from_string("1.2") == Err(Int.Wide.InvalidFormat)
Int.Wide.power_of_ten(Int.Wide.max_digits) == Err(Int.Wide.TooManyDigits)
```

## `Wide`

```midnite
type Wide
implement Eq for Wide
implement Comparable for Wide
```

A signed integer. Equality and order are numerical. There is one zero.

```
Int.Wide.from_string("-00") == Ok(Int.Wide.from_int(0))
Int.Wide.from_int(-10) < Int.Wide.from_int(-2)
```

## `abs`

```midnite
fun abs(n : Wide) : Wide
```

The magnitude of `n`.

```
Int.Wide.from_int(Int.min_value) |> Int.Wide.abs() |> Int.Wide.to_string()
  == "9223372036854775808"
```

## `add`

```midnite
fun add(left : Wide, right : Wide) : Result<Wide, Error>
```

The exact sum, or `TooManyDigits` if the sum doesn't fit.

```
Int.Wide.add(Int.Wide.from_int(Int.max_value), Int.Wide.from_int(1))
  == Int.Wide.from_string("9223372036854775808")
```

## `digit_count`

```midnite
fun digit_count(n : Wide) : Int
```

How many decimal digits are in the magnitude of `n`. Zero has one.

```
Int.Wide.from_int(-100) |> Int.Wide.digit_count() == 3
Int.Wide.from_int(0) |> Int.Wide.digit_count() == 1
```

## `divide`

```midnite
fun divide(left : Wide, right : Wide, ~rounding : Rounding.Mode) : Result<Wide, Error>
```

Divide by a signed, nonzero integer and round once to a whole number.
Write `import Rounding` to choose the rule. A zero divisor always gives
`DivisionByZero`. Use `Rounding.Exact` to require divisibility.

```
Int.Wide.divide(Int.Wide.from_int(5), Int.Wide.from_int(-2), ~rounding = Rounding.Floor)
  == Ok(Int.Wide.from_int(-3))
Int.Wide.divide(Int.Wide.from_int(1), Int.Wide.from_int(3), ~rounding = Rounding.Exact)
  == Err(Int.Wide.Inexact)
```

## `from_int`

```midnite
fun from_int(n : Int) : Wide
```

Widen an `Int` without losing any digits.

```
Int.Wide.from_int(Int.min_value) |> Int.Wide.to_string() == "-9223372036854775808"
```

## `from_string`

```midnite
fun from_string(text : String) : Result<Wide, Error>
```

Read one or more digits `0` to `9` with an optional leading `-`.
No space, `+`, underscores, point or exponent. More than `max_digits`
characters after the optional sign gives `TooManyDigits` before any
syntax check. Leading zeros count too.

```
Int.Wide.from_string("-00042") == Ok(Int.Wide.from_int(-42))
Int.Wide.from_string("9007199254740993") |> Result.map(Int.Wide.to_string)
  == Ok("9007199254740993")
Int.Wide.from_string("1e9") == Err(Int.Wide.InvalidFormat)
```

## `gcd`

```midnite
fun gcd(left : Wide, right : Wide) : Wide
```

The nonnegative greatest common divisor. Two zeros give zero.

```
Int.Wide.gcd(Int.Wide.from_int(-24), Int.Wide.from_int(18)) == Int.Wide.from_int(6)
```

## `max_digits`

```midnite
max_digits : Int
```

The maximum number of decimal digits in a value, excluding the sign.
The limit applies to every result, even if the next operation would
make it smaller.

Leave room for intermediate results when building a type of your own.
To order fractions with positive denominators, for example, compare
the two cross-products. Both fit if each numerator and denominator has
at most 2,048 digits. Never treat a failed comparison as a tie: a set
or map would count two different keys as one.

To add the fractions, 2,047 digits per part leaves room for the sum
of the cross-products too. Reduce the result before checking it against
your own limit.

```
Int.Wide.max_digits == 4096
```

## `multiply`

```midnite
fun multiply(left : Wide, right : Wide) : Result<Wide, Error>
```

The exact product, or `TooManyDigits` if it doesn't fit.

```
Int.Wide.multiply(Int.Wide.from_int(Int.min_value), Int.Wide.from_int(-1))
  == Int.Wide.from_string("9223372036854775808")
```

## `negate`

```midnite
fun negate(n : Wide) : Wide
```

The opposite of `n`. The limit is the same for either sign.

```
Int.Wide.from_int(-7) |> Int.Wide.negate() == Int.Wide.from_int(7)
```

## `power_of_ten`

```midnite
fun power_of_ten(exponent : Int) : Result<Wide, Error>
```

Ten raised to a nonnegative integer power. The result has `exponent + 1`
digits. An exponent of `max_digits` or more gives `TooManyDigits`
without constructing the power.

```
Int.Wide.power_of_ten(3) == Ok(Int.Wide.from_int(1000))
Int.Wide.power_of_ten(-1) == Err(Int.Wide.NegativeExponent)
Int.Wide.power_of_ten(Int.max_value) == Err(Int.Wide.TooManyDigits)
```

## `subtract`

```midnite
fun subtract(left : Wide, right : Wide) : Result<Wide, Error>
```

The exact difference `left - right`, or `TooManyDigits` if it doesn't fit.

```
Int.Wide.subtract(Int.Wide.from_int(3), Int.Wide.from_int(5))
  == Ok(Int.Wide.from_int(-2))
```

## `to_int`

```midnite
fun to_int(n : Wide) : Option<Int>
```

Narrow the number, or give `None` if it doesn't fit in an `Int`.

```
Int.Wide.from_int(42) |> Int.Wide.to_int() == Some(42)
Int.Wide.from_int(Int.min_value) |> Int.Wide.negate() |> Int.Wide.to_int() == None
```

## `to_string`

```midnite
fun to_string(n : Wide) : String
```

Write the decimal digits without leading zeros, with `-` only for a
negative number. The result has at most `max_digits + 1` characters.

```
Int.Wide.from_string("-00123") |> Result.map(Int.Wide.to_string) == Ok("-123")
```
