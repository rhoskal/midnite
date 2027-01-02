# Dec

Fixed-point decimal numbers with 18 places after the point.

A `Dec` is a signed 128-bit count of steps of 0.000000000000000001.
A point gives an exact decimal literal. Use `Int.to_dec` for an `Int`
and `String.to_dec` to read digits without passing through a `Float`.
Multiplication and division round to the nearest step, ties to even.
Each result must fit. For errors as values, `import Checked`.

**Example**

```midnite
0.1 + 0.2 == 0.3
19.99 * 3 == 59.97
1.0 / 3 * 3 == 0.999999999999999999
```

**7 stable** · Since 0.1.0

- `Rounding`: How to choose between neighbouring values when rounding.
- `abs`: The magnitude of `n`.
- `format`: Write `n` with exactly `places` digits after the decimal point.
- `round`: Round `n` to `places` digits after the decimal point using `mode`.
- `to_float`: The nearest `Float`, rounding once, with ties to even.
- `to_int`: The same value as an `Int`, if it fits exactly.
- `to_string`: The exact decimal digits of `n`.

## `Rounding`

```midnite
type Rounding =
  | TiesToEven
  | TiesAwayFromZero
  | Floor
  | Ceiling
  | Truncate
# derives Eq
```

How to choose between neighbouring values when rounding.

`Dec.round`, `Dec.format`, `Int.mul_div` and `Float.round_to_int` use
the same rules.

`TiesToEven` and `TiesAwayFromZero` choose the nearest value. When
exactly halfway, choose the neighbour with an even last digit or the
one farther from zero, respectively.

`Floor` rounds towards negative infinity, `Ceiling` towards positive
infinity and `Truncate` towards zero. Exact values stay unchanged.

**Example**

```midnite
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesAwayFromZero) == -3.0
Dec.round(-1.21, ~places = 1, ~mode = Dec.Floor) == -1.3
Dec.round(1.21, ~places = 1, ~mode = Dec.Ceiling) == 1.3
Dec.round(-1.29, ~places = 1, ~mode = Dec.Truncate) == -1.2
```

**Stable** · Since 0.1.0

## `abs`

```midnite
fun abs(n : Dec) : Dec
```

The magnitude of `n`.

Only the smallest `Dec` overflows. Use `Checked.abs_dec` to handle
that case as a value.

**Example**

```midnite
Dec.abs(-1.25) == 1.25
Dec.abs(-1.0e-18) == 1.0e-18
```

**Stable** · Since 0.1.0

## `format`

```midnite
fun format(n : Dec, ~places : Int, ~mode : Rounding) : String
```

Write `n` with exactly `places` digits after the decimal point.

Round as in `Dec.round`, keeping trailing zeros. With zero places
there's no decimal point. A value rounded to zero has no minus sign.

A count outside `0` through `18` or a rounded value that doesn't fit
in a `Dec` is a runtime failure. Use `Checked.format_dec` to handle
either error.

**Example**

```midnite
Dec.format(19.9, ~places = 2, ~mode = Dec.TiesToEven) == "19.90"
Dec.format(19.995, ~places = 2, ~mode = Dec.TiesToEven) == "20.00"
Dec.format(-2.5, ~places = 0, ~mode = Dec.TiesAwayFromZero) == "-3"
```

**Stable** · Since 0.1.0

## `round`

```midnite
fun round(n : Dec, ~places : Int, ~mode : Rounding) : Dec
```

Round `n` to `places` digits after the decimal point using `mode`.

This rounds the value you pass in, not the calculation that produced it.
A count outside `0` through `18` or a result that overflows is a
runtime failure. Use `Checked.round_dec` to handle either error.

**Example**

```midnite
Dec.round(-2.5, ~places = 0, ~mode = Dec.TiesToEven) == -2.0
Dec.round(3.09 / 1.20, ~places = 2, ~mode = Dec.TiesToEven) == 2.58
```

**Stable** · Since 0.1.0

## `to_float`

```midnite
fun to_float(n : Dec) : Float
```

The nearest `Float`, rounding once, with ties to even.

This can lose precision even for small numbers such as `0.1`.

**Example**

```midnite
Dec.to_float(1.25) == 1.25f64
Dec.to_float(9007199254740993.0) == 9007199254740992f64
```

**Stable** · Since 0.1.0

## `to_int`

```midnite
fun to_int(n : Dec) : Option<Int>
```

The same value as an `Int`, if it fits exactly.

A fraction or a whole number outside the `Int` range gives `None`.
Use `Dec.round` first if you want to round.

**Example**

```midnite
Dec.to_int(19.90 * 100) == Some(1990)
Dec.to_int(1.5) == None
Dec.to_int(9223372036854775808.0) == None
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(n : Dec) : String
```

The exact decimal digits of `n`.

A whole number ends in `.0`. Other numbers have no trailing zeros
after the point. Use `Dec.format` for a fixed number of places.

**Example**

```midnite
Dec.to_string(42) == "42.0"
String.to_dec("19.90") |> Option.map(Dec.to_string) == Some("19.9")
```

**Stable** · Since 0.1.0
