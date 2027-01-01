# Float

Approximate binary64 numbers. Write `f64` on a literal, as in `1.34f64`.

Converting a `Float` to an `Int` stops the program
if it is infinite or not a number, or the answer does not fit an `Int`.

- `ceiling`: The nearest `Int` at or above the number.
- `floor`: The nearest `Int` at or below the number.
- `power`: A floating-point power, including fractional exponents. For an integer exponent use `^` instead.
- `round`: The nearest `Int`. Halves go away from zero.
- `to_string`: For a finite `Float`, the fewest digits that read back as the same number, with a decimal point or an exponent. Keep the sign of zero.
- `truncate`: The number without its fraction.

## `ceiling`

```midnite
fun ceiling(x : Float) : Int
```

The nearest `Int` at or above the number.

```
Float.ceiling(2.5f64) == 3
Float.ceiling(-2.5f64) == -2
```

## `floor`

```midnite
fun floor(x : Float) : Int
```

The nearest `Int` at or below the number.

```
Float.floor(2.5f64) == 2
Float.floor(-2.5f64) == -3
```

## `power`

```midnite
fun power(base : Float, ~exponent : Float) : Float
```

A floating-point power, including fractional exponents. For an integer
exponent use `^` instead.

```
Float.power(4.0f64, ~exponent = 0.5f64) == 2.0f64
```

## `round`

```midnite
fun round(x : Float) : Int
```

The nearest `Int`. Halves go away from zero.

```
Float.round(2.4f64) == 2
Float.round(2.5f64) == 3
Float.round(-2.5f64) == -3
```

## `to_string`

```midnite
fun to_string(x : Float) : String
```

For a finite `Float`, the fewest digits that read back as the same
number, with a decimal point or an exponent. Keep the sign of zero.

```
Float.to_string(2.0f64) == "2.0"
Float.to_string(-0f64) == "-0.0"
Float.to_string(-0.5f64) == "-0.5"
Float.to_string(0.1f64 + 0.2f64) == "0.30000000000000004"
```

## `truncate`

```midnite
fun truncate(x : Float) : Int
```

The number without its fraction.

```
Float.truncate(2.5f64) == 2
Float.truncate(-2.5f64) == -2
```
