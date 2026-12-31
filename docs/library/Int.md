# Int

An `Int` as a `Rational`, a `Float`, a `String` or a `Char`.

The arithmetic of an `Int` is in the operators: `+`, `-`, `*`, `div`,
`mod` and `^`. An `Int` is a signed integer of arbitrary precision.
Arithmetic doesn't wrap or round. Very large answers can exhaust
available memory. For operations on bits, write `import Bitwise`.

- `to_char`: The character with that number, or `None` when no character has it: a negative number, one from 55296 through 57343, which UTF-16 sets aside, and one beyond 1114111, the last.
- `to_float`: The nearest `Float`. A large `Int` can lose precision or round to infinity.
- `to_rational`: The same value as a `Rational`, with denominator one.
- `to_string`: The decimal digits of the number, with a `-` in front of a negative one.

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

## `to_float`

```midnite
fun to_float(n : Int) : Float
```

The nearest `Float`. A large `Int` can lose precision or round to infinity.

```
Int.to_float(3) == 3.0
Int.to_float(7) /. 2.0 == 3.5
Int.to_float(2 ^ 53 + 1) == Int.to_float(2 ^ 53)
```

## `to_rational`

```midnite
fun to_rational(n : Int) : Rational
```

The same value as a `Rational`, with denominator one.

```
Int.to_rational(2 ^ 100 + 1) |> Rational.to_int() == Some(2 ^ 100 + 1)
```

## `to_string`

```midnite
fun to_string(n : Int) : String
```

The decimal digits of the number, with a `-` in front of a negative one.

```
Int.to_string(42) == "42"
Int.to_string(-7) == "-7"
Int.to_string(2 ^ 100) == "1267650600228229401496703205376"
```
