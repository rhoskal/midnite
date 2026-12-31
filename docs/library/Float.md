# Float

Binary64 arithmetic and conversions to `Int` and `String`.

Use a `Float` annotation for floating-point arithmetic. A literal with a
decimal point then rounds to the nearest `Float`, with ties to even.
An integer literal must fit exactly. Use `/.` for a floating-point
quotient, even when both operands are `Float`s.

Converting a `Float` to an `Int` stops the program if it is infinite or
not a number. Every finite `Float` can be rounded.

- `ceiling`: The nearest `Int` at or above the number.
- `floor`: The nearest `Int` at or below the number.
- `pow`: An approximate power with a `Float` exponent. For an `Int` exponent use `^`, which preserves the exponent even when it is too large for a `Float`. For finite operands, a negative base and a non-integer exponent give `NaN`.
- `round`: The nearest `Int`. Halves go away from zero.
- `to_string`: The fewest digits that read back as the same `Float`, with a decimal point.
- `truncate`: The number without its fraction.

## `ceiling`

```midnite
fun ceiling(x : Float) : Int
```

The nearest `Int` at or above the number.

```
Float.ceiling(2.5) == 3
Float.ceiling(-2.5) == -2
```

## `floor`

```midnite
fun floor(x : Float) : Int
```

The nearest `Int` at or below the number.

```
Float.floor(2.5) == 2
Float.floor(-2.5) == -3
Float.floor(1.0e20) == 100000000000000000000
```

## `pow`

```midnite
fun pow(base : Float, ~exponent : Float) : Float
```

An approximate power with a `Float` exponent. For an `Int` exponent use
`^`, which preserves the exponent even when it is too large for a `Float`.
For finite operands, a negative base and a non-integer exponent give `NaN`.

```
Float.pow(4, ~exponent = 0.5) == 2
Float.pow(2, ~exponent = -3) == 0.125
```

## `round`

```midnite
fun round(x : Float) : Int
```

The nearest `Int`. Halves go away from zero.

```
Float.round(2.4) == 2
Float.round(2.5) == 3
Float.round(-2.5) == -3
```

## `to_string`

```midnite
fun to_string(x : Float) : String
```

The fewest digits that read back as the same `Float`, with a decimal
point.

```
Float.to_string(2.0) == "2.0"
Float.to_string(-0.5) == "-0.5"
Float.to_string(0.1 + 0.2) == "0.30000000000000004"
```

## `truncate`

```midnite
fun truncate(x : Float) : Int
```

The number without its fraction.

```
Float.truncate(2.5) == 2
Float.truncate(-2.5) == -2
```
