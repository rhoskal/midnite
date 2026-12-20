# Float

A `Float` as a value of another type: an `Int` or a `String`.

The arithmetic of a `Float` is in the operators with a dot: `+.`, `-.`,
`*.`, `/.` and `^.`. Converting a `Float` to an `Int` stops the program
if it is infinite or not a number, or the answer does not fit an `Int`.

- `round`: The nearest `Int`. Halves go away from zero.
- `floor`: The nearest `Int` at or below the number.
- `ceiling`: The nearest `Int` at or above the number.
- `truncate`: The number without its fraction.
- `to_string`: The fewest digits that read back as the same `Float`, with a decimal point.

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

## `floor`

```midnite
fun floor(x : Float) : Int
```

The nearest `Int` at or below the number.

```
Float.floor(2.5) == 2
Float.floor(-2.5) == -3
```

## `ceiling`

```midnite
fun ceiling(x : Float) : Int
```

The nearest `Int` at or above the number.

```
Float.ceiling(2.5) == 3
Float.ceiling(-2.5) == -2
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
