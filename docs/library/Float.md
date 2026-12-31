# Float

A `Float` as a value of another type: an `Int` or a `String`.

Use the dotted operators (`+.`, `-.`, `*.`, `/.`, `^.`) for binary64
arithmetic. When an annotation, operator or function asks for a `Float`,
a literal with a decimal point rounds to the nearest `Float`, with ties
to even. An integer literal must fit exactly.

Converting a `Float` to an `Int` stops the program if it is infinite or
not a number. Every finite `Float` can be rounded.

- `ceiling`: The nearest `Int` at or above the number.
- `floor`: The nearest `Int` at or below the number.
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
Float.to_string(0.1 +. 0.2) == "0.30000000000000004"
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
