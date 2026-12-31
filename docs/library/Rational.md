# Rational

Exact fractions, even when the decimal expansion goes on forever.

A `Rational` has a numerator and a positive denominator with no common
factor greater than one. Zero is always `0/1`. Use `Int.to_rational`
for a whole number, `Rational.from_ratio` for two integers and
`String.to_rational` for text.

- `add`: Add two fractions without rounding either one.
- `denominator`: The positive denominator in lowest terms.
- `divide`: Divide the left value by the right, or give `None` for division by zero.
- `from_ratio`: The exact ratio of two integers, or `None` for a zero denominator.
- `multiply`: Multiply two fractions.
- `negate`: The same magnitude with the opposite sign. Zero stays zero.
- `numerator`: The signed numerator in lowest terms.
- `power`: Raise a fraction to an integer power. An exponent of zero gives one. A negative exponent takes the reciprocal, giving `None` for a zero base.
- `subtract`: Subtract the right value from the left.
- `to_int`: The same number as an `Int`, or `None` if it isn't a whole number.
- `to_string`: An exact decimal if the expansion ends, otherwise a reduced fraction. Whole numbers keep `.0`. `String.to_rational` reads the result back.

## `add`

```midnite
fun add(left : Rational, right : Rational) : Rational
```

Add two fractions without rounding either one.

```
(let
   Some(a) <- String.to_rational("0.1")
   Some(b) <- String.to_rational("0.2")
 in Some(Rational.add(a, b))) == String.to_rational("0.3")
```

## `denominator`

```midnite
fun denominator(value : Rational) : Int
```

The positive denominator in lowest terms.

```
String.to_rational("-1.5") |> Option.map(Rational.denominator) == Some(2)
```

## `divide`

```midnite
fun divide(left : Rational, right : Rational) : Option<Rational>
```

Divide the left value by the right, or give `None` for division by zero.

```
Rational.divide(Int.to_rational(1), Int.to_rational(3)) == String.to_rational("1/3")
Rational.divide(Int.to_rational(1), Int.to_rational(0)) == None
```

## `from_ratio`

```midnite
fun from_ratio(n : Int, ~over : Int) : Option<Rational>
```

The exact ratio of two integers, or `None` for a zero denominator.

```
Rational.from_ratio(2, ~over = -4) == Rational.from_ratio(-1, ~over = 2)
Rational.from_ratio(0, ~over = -7) == Some(Int.to_rational(0))
Rational.from_ratio(1, ~over = 0) == None
```

## `multiply`

```midnite
fun multiply(left : Rational, right : Rational) : Rational
```

Multiply two fractions.

```
(let
   Some(third) <- String.to_rational("1/3")
 in Some(Rational.multiply(third, Int.to_rational(3)))) == Some(Int.to_rational(1))
```

## `negate`

```midnite
fun negate(value : Rational) : Rational
```

The same magnitude with the opposite sign. Zero stays zero.

```
Rational.negate(Int.to_rational(3)) == Int.to_rational(-3)
```

## `numerator`

```midnite
fun numerator(value : Rational) : Int
```

The signed numerator in lowest terms.

```
String.to_rational("-1.5") |> Option.map(Rational.numerator) == Some(-3)
```

## `power`

```midnite
fun power(base : Rational, ~exponent : Int) : Option<Rational>
```

Raise a fraction to an integer power. An exponent of zero gives one.
A negative exponent takes the reciprocal, giving `None` for a zero base.

```
Rational.power(Int.to_rational(-2), ~exponent = -3) == String.to_rational("-0.125")
Rational.power(Int.to_rational(0), ~exponent = -1) == None
```

## `subtract`

```midnite
fun subtract(left : Rational, right : Rational) : Rational
```

Subtract the right value from the left.

```
Rational.subtract(Int.to_rational(2), Int.to_rational(5)) == Int.to_rational(-3)
```

## `to_int`

```midnite
fun to_int(value : Rational) : Option<Int>
```

The same number as an `Int`, or `None` if it isn't a whole number.

```
String.to_rational("10/2") |> Option.and_then(Rational.to_int) == Some(5)
String.to_rational("1.5") |> Option.and_then(Rational.to_int) == None
```

## `to_string`

```midnite
fun to_string(value : Rational) : String
```

An exact decimal if the expansion ends, otherwise a reduced fraction.
Whole numbers keep `.0`. `String.to_rational` reads the result back.

```
String.to_rational("1/8") |> Option.map(Rational.to_string) == Some("0.125")
String.to_rational("10/2") |> Option.map(Rational.to_string) == Some("5.0")
String.to_rational("19.90") |> Option.map(Rational.to_string) == Some("19.9")
String.to_rational("2/6") |> Option.map(Rational.to_string) == Some("1/3")
```
