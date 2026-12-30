# Float64

Approximate binary arithmetic for measurements and numerical work.

A formula like `a +. t *. (b -. a)` and a literal like `0.5f64` need
no import. Write `import Float64 as F exposing (Float64)` to name the
type in a signature or pass a function like `F.add` to `List.fold`.

Each operation rounds separately. Overflow can give an infinity and
an undefined result such as zero divided by zero gives NaN (not a
number). Neither stops the program. The last bits of `ln`, `log10`,
`sin`, `cos` and `hypot` can vary between platforms.

Use `equal?`, `less?` and `at_most?` for numerical comparisons. For
data such as the keys of a map, use `key` instead.

Use `Float64.Convert` to convert to and from `Decimal`, `Rational`
and `Int.Wide`.

- `Float64`: An IEEE 754 binary64 number. The nearest representable number to the digits before `f64` needn't be exactly the number you wrote.
- `Key`: A key with `Eq` and `Comparable`. Negative zero comes immediately before positive zero. All NaNs share one key after positive infinity.
- `abs`: The absolute value. Either zero gives positive zero.
- `add`: Add two numbers, as in `left +. right`. Like subtraction, multiplication, division, powers and square root, this rounds to the nearest representable result, breaking ties towards the one with an even last bit.
- `at_most?`: Whether `left` is less than or equal to `right`. False if either is NaN.
- `compare`: Compare two numbers. The two zeros tie. NaN is unordered.
- `cos`: The cosine of an angle in radians. An infinite angle gives NaN.
- `divide`: Divide `left` by `right`, as in `left /. right`. A nonzero finite number divided by zero gives an infinity whose sign depends on both operands, including the zero.
- `equal?`: Numerical equality, not a tolerance test. The two zeros compare equal. NaN compares equal to nothing, not even itself.
- `finite?`: Whether `x` is neither an infinity nor NaN.
- `from_int`: The nearest representable number, breaking ties towards an even last bit. A large integer can lose digits.
- `from_string`: Read a finite number from the whole string. Write decimal digits, optionally preceded by `-`, optionally followed by a point and more digits. An exponent is `e` or `E`, an optional `+` or `-` and digits. Don't include whitespace, underscores or the source suffix `f64`.
- `hypot`: The length of a vector with components `x` and `y`. Unlike squaring each component first, this avoids overflow and underflow in the squares. An infinite component gives positive infinity, even if the other is NaN.
- `key`: Use a number as data, for example as a map key or a sort key. Keep the sign of zero when caching a result like `1.0f64 /. x`.
- `less?`: Whether `left` is less than `right`. False if either is NaN.
- `ln`: The natural logarithm (base e). Either zero gives negative infinity. Negative numbers give NaN.
- `log10`: The base-ten logarithm. Either zero gives negative infinity. Negative numbers give NaN.
- `multiply`: Multiply two numbers, as in `left *. right`.
- `nan?`: Whether `x` is NaN.
- `negate`: Change the sign, even of zero, as in `-.x`.
- `power`: Raise `base` to `exponent`, as in `base ^. exponent`. Round the power of the stored numbers once, to nearest with ties to even. For an `Int` exponent, use `power_int` instead.
- `power_int`: Raise `base` to an `Int` power. The same rules as `power` apply, but the exponent stays exact even when `from_int` would round it. For a negative exponent, round only after taking the reciprocal.
- `sin`: The sine of an angle in radians. Preserves the sign of zero. An infinite angle gives NaN.
- `sqrt`: The square root. Negative zero stays negative zero, unlike raising it to the power `0.5f64`. Numbers below zero give NaN.
- `subtract`: Subtract `right` from `left`, as in `left -. right`.
- `to_int`: Round to an `Int` using the given rule. Like `truncate`, this gives `None` for a non-finite or out-of-range result. `Rounding.Exact` also gives `None` if the number has a fraction. It checks the number you have, not the digits it was read from.
- `to_string`: Write the fewest significant digits that read back as the same finite number. If several decimals are that short, choose the one nearest the stored value. On a tie, choose an even last significant digit.
- `truncate`: Drop the fraction. NaN, infinities and results outside `Int` give `None`.
- `value`: The number the key represents, including the sign of zero.

## `Float64`

```midnite
type Float64
```

An IEEE 754 binary64 number. The nearest representable number to the
digits before `f64` needn't be exactly the number you wrote.

```
Float64.to_string(0.1f64 +. 0.2f64) == "0.30000000000000004"
```

## `Key`

```midnite
type Key
implement Eq for Key
implement Comparable for Key
```

A key with `Eq` and `Comparable`. Negative zero comes immediately
before positive zero. All NaNs share one key after positive infinity.

```
Float64.key(-0.0f64) < Float64.key(0.0f64)
```

## `abs`

```midnite
fun abs(x : Float64) : Float64
```

The absolute value. Either zero gives positive zero.

```
Float64.to_string(Float64.abs(-0.0f64)) == "0.0"
```

## `add`

```midnite
fun add(left : Float64, right : Float64) : Float64
```

Add two numbers, as in `left +. right`. Like subtraction, multiplication,
division, powers and square root, this rounds to the nearest representable
result, breaking ties towards the one with an even last bit.

```
Float64.equal?(Float64.add(1.25f64, 0.5f64), 1.75f64)
List.fold([1.0f64, 2.0f64], Float64.add, ~initial = 0.0f64)
  |> Float64.equal?(3.0f64)
```

## `at_most?`

```midnite
fun at_most?(left : Float64, right : Float64) : Bool
```

Whether `left` is less than or equal to `right`. False if either is NaN.

```
Float64.at_most?(0.0f64, -0.0f64)
```

## `compare`

```midnite
fun compare(left : Float64, right : Float64) : Option<Order.Order>
```

Compare two numbers. The two zeros tie. NaN is unordered.

```
Float64.compare(-0.0f64, 0.0f64) == Some(Order.Equal)
Float64.compare(Float64.sqrt(-1.0f64), 1.0f64) == None
```

## `cos`

```midnite
fun cos(radians : Float64) : Float64
```

The cosine of an angle in radians. An infinite angle gives NaN.

```
Float64.equal?(Float64.cos(0.0f64), 1.0f64)
```

## `divide`

```midnite
fun divide(left : Float64, right : Float64) : Float64
```

Divide `left` by `right`, as in `left /. right`. A nonzero finite number
divided by zero gives an infinity whose sign depends on both operands,
including the zero.

```
Float64.to_string(Float64.divide(1.0f64, -0.0f64)) == "-Infinity"
Float64.nan?(Float64.divide(0.0f64, 0.0f64))
```

## `equal?`

```midnite
fun equal?(left : Float64, right : Float64) : Bool
```

Numerical equality, not a tolerance test. The two zeros compare equal.
NaN compares equal to nothing, not even itself.

```
Float64.equal?(-0.0f64, 0.0f64)
let x = Float64.sqrt(-1.0f64) in not Float64.equal?(x, x)
```

## `finite?`

```midnite
fun finite?(x : Float64) : Bool
```

Whether `x` is neither an infinity nor NaN.

```
Float64.finite?(5.0e-324f64)
not Float64.finite?(Float64.divide(1.0f64, 0.0f64))
```

## `from_int`

```midnite
fun from_int(n : Int) : Float64
```

The nearest representable number, breaking ties towards an even last
bit. A large integer can lose digits.

```
Float64.truncate(Float64.from_int(9007199254740993)) == Some(9007199254740992)
Float64.truncate(Float64.from_int(Int.max_value)) == None
```

## `from_string`

```midnite
fun from_string(text : String) : Option<Float64>
```

Read a finite number from the whole string. Write decimal digits,
optionally preceded by `-`, optionally followed by a point and more
digits. An exponent is `e` or `E`, an optional `+` or `-` and digits.
Don't include whitespace, underscores or the source suffix `f64`.

Round to the nearest representable number, breaking ties towards an
even last bit. A tiny number can round to signed zero. Overflow and
invalid text give `None`.

```
Float64.from_string("1E+3") |> Option.map(Float64.to_string) == Some("1000.0")
Float64.from_string("-1e-400") |> Option.map(Float64.to_string) == Some("-0.0")
Float64.from_string("1e400") |> Option.map(Float64.to_string) == None
```

## `hypot`

```midnite
fun hypot(x : Float64, y : Float64) : Float64
```

The length of a vector with components `x` and `y`. Unlike squaring
each component first, this avoids overflow and underflow in the squares.
An infinite component gives positive infinity, even if the other is NaN.

```
Float64.equal?(Float64.hypot(3.0f64, -4.0f64), 5.0f64)
Float64.finite?(Float64.hypot(1.0e300f64, 1.0e300f64))
```

## `key`

```midnite
fun key(x : Float64) : Key
```

Use a number as data, for example as a map key or a sort key.
Keep the sign of zero when caching a result like `1.0f64 /. x`.

```
Float64.key(Float64.sqrt(-1.0f64)) == Float64.key(Float64.divide(0.0f64, 0.0f64))
```

If both zeros mean the same measurement, give them the same key:

```
let
    fun reading_key(x) =
        Float64.key(if Float64.equal?(x, 0.0f64) then 0.0f64 else x)
  in
  List.map([-1.0f64, -0.0f64, 0.0f64, 1.0f64], reading_key)
    |> Set.from_list()
    |> Set.size() == 3
```

## `less?`

```midnite
fun less?(left : Float64, right : Float64) : Bool
```

Whether `left` is less than `right`. False if either is NaN.

```
Float64.less?(-1.0f64, 0.0f64)
not Float64.less?(-0.0f64, 0.0f64)
```

## `ln`

```midnite
fun ln(x : Float64) : Float64
```

The natural logarithm (base e). Either zero gives negative infinity.
Negative numbers give NaN.

```
Float64.equal?(Float64.ln(1.0f64), 0.0f64)
Float64.less?(Float64.ln(0.5f64), 0.0f64)
```

## `log10`

```midnite
fun log10(x : Float64) : Float64
```

The base-ten logarithm. Either zero gives negative infinity. Negative
numbers give NaN.

```
Float64.equal?(Float64.log10(1000.0f64), 3.0f64)
```

## `multiply`

```midnite
fun multiply(left : Float64, right : Float64) : Float64
```

Multiply two numbers, as in `left *. right`.

```
Float64.equal?(Float64.multiply(3.0f64, 0.5f64), 1.5f64)
```

## `nan?`

```midnite
fun nan?(x : Float64) : Bool
```

Whether `x` is NaN.

```
Float64.nan?(Float64.sqrt(-1.0f64))
```

## `negate`

```midnite
fun negate(x : Float64) : Float64
```

Change the sign, even of zero, as in `-.x`.

```
List.map([0.0f64, -0.0f64], Float64.negate) |> List.map(Float64.to_string)
  == ["-0.0", "0.0"]
```

## `power`

```midnite
fun power(base : Float64, ~exponent : Float64) : Float64
```

Raise `base` to `exponent`, as in `base ^. exponent`. Round the power
of the stored numbers once, to nearest with ties to even. For an `Int`
exponent, use `power_int` instead.

Apply these rules in order:

- A zero exponent (of either sign) or a base of positive one gives
  one. Otherwise a NaN input gives NaN.
- For an infinite exponent, a base of magnitude one gives one. Positive
  infinity as exponent gives positive infinity for magnitudes above one
  and positive zero below one. Negative infinity reverses those results.
- For a finite nonzero exponent, a zero base gives zero for a positive
  exponent and infinity for a negative one. An infinite base does the
  reverse. The result is negative only for a negative base (including
  negative zero) and an odd integer exponent.
- A finite base below zero needs an integer exponent or the result
  is NaN. An odd exponent keeps the minus sign even when the answer
  rounds to zero or infinity.

One third isn't a binary fraction. Raising a negative number to the
rounded value of a third doesn't take its cube root.

```
Float64.equal?(Float64.power(16.0f64, ~exponent = 0.25f64), 2.0f64)
Float64.nan?((-8.0f64) ^. (1.0f64 /. 3.0f64))
Float64.to_string((-0.0f64) ^. -3.0f64) == "-Infinity"
```

## `power_int`

```midnite
fun power_int(base : Float64, ~exponent : Int) : Float64
```

Raise `base` to an `Int` power. The same rules as `power` apply, but
the exponent stays exact even when `from_int` would round it. For a
negative exponent, round only after taking the reciprocal.

```
Float64.equal?(Float64.power_int(-1.0f64, ~exponent = 9_007_199_254_740_993), -1.0f64)
Float64.equal?(Float64.power_int(2.0f64, ~exponent = -1074), 5.0e-324f64)
```

## `sin`

```midnite
fun sin(radians : Float64) : Float64
```

The sine of an angle in radians. Preserves the sign of zero. An
infinite angle gives NaN.

```
Float64.to_string(Float64.sin(-0.0f64)) == "-0.0"
```

## `sqrt`

```midnite
fun sqrt(x : Float64) : Float64
```

The square root. Negative zero stays negative zero, unlike raising it
to the power `0.5f64`. Numbers below zero give NaN.

```
Float64.equal?(Float64.sqrt(2.25f64), 1.5f64)
Float64.nan?(Float64.sqrt(-1.0f64))
```

## `subtract`

```midnite
fun subtract(left : Float64, right : Float64) : Float64
```

Subtract `right` from `left`, as in `left -. right`.

```
Float64.equal?(Float64.subtract(1.25f64, 0.5f64), 0.75f64)
```

## `to_int`

```midnite
fun to_int(x : Float64, ~rounding : Rounding.Mode) : Option<Int>
```

Round to an `Int` using the given rule. Like `truncate`, this gives
`None` for a non-finite or out-of-range result. `Rounding.Exact` also
gives `None` if the number has a fraction. It checks the number you
have, not the digits it was read from.

```
Float64.to_int(-2.5f64, ~rounding = Rounding.NearestEven) == Some(-2)
Float64.to_int(-2.5f64, ~rounding = Rounding.NearestAway) == Some(-3)
Float64.to_int(-2.5f64, ~rounding = Rounding.Exact) == None
```

## `to_string`

```midnite
fun to_string(x : Float64) : String
```

Write the fewest significant digits that read back as the same finite
number. If several decimals are that short, choose the one nearest
the stored value. On a tie, choose an even last significant digit.

Keep the sign of zero. For decimal exponents below -6 or above 20,
write one digit before the point, omit the point if there's no
fraction and follow with `e` and a signed exponent without leading
zeros. Otherwise keep a point even on whole numbers.
The other results are `"Infinity"`, `"-Infinity"` and `"NaN"`, which
`from_string` doesn't accept.

```
Float64.to_string(2.0f64) == "2.0"
Float64.to_string(-0.0f64) == "-0.0"
Float64.to_string(1_000_000_000_000_000.25f64) == "1000000000000000.2"
Float64.to_string(1.0e21f64) == "1e+21"
Float64.to_string(Float64.sqrt(-1.0f64)) == "NaN"
```

## `truncate`

```midnite
fun truncate(x : Float64) : Option<Int>
```

Drop the fraction. NaN, infinities and results outside `Int` give `None`.

```
Float64.truncate(-2.75f64) == Some(-2)
Float64.truncate(1.0e30f64) == None
```

## `value`

```midnite
fun value(k : Key) : Float64
```

The number the key represents, including the sign of zero.

```
Float64.to_string(Float64.value(Float64.key(-0.0f64))) == "-0.0"
```
