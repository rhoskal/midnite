# Int

Integer division, remainders, common factors and conversions.

An `Int` is a signed integer of arbitrary precision. For two integers
`div` gives the integer quotient rounded down and `mod` the matching
remainder. Use `/` for an exact `Rational` or `/.` for a `Float`.
Integer sums, differences, products and powers don't wrap or round.
Very large answers can exhaust available memory. For operations on bits,
write `import Bitwise`.

- `divide`: Like `div`, round down to an integer. A zero divisor gives `None`.
- `even?`: Whether the number is divisible by two.
- `gcd`: The greatest common divisor, always nonnegative. Two zeros give zero.
- `lcm`: The least common multiple, always nonnegative. A zero on either side gives zero. Divide out the common factor before multiplying.
- `modulo`: Like `mod`, give the remainder with the divisor's sign or zero. A zero divisor gives `None`.
- `odd?`: Whether the number is not divisible by two.
- `to_char`: The character with that number, or `None` when no character has it: a negative number, one from 55296 through 57343, which UTF-16 sets aside, and one beyond 1114111, the last.
- `to_float`: The same number as a `Float`, or `None` if it would round or overflow. To allow either, use `Float.approximate`.
- `to_rational`: The same value as a `Rational`, with denominator one.
- `to_string`: The decimal digits of the number, with a `-` in front of a negative one.

## `divide`

```midnite
fun divide(left : Int, right : Int) : Option<Int>
```

Like `div`, round down to an integer. A zero divisor gives `None`.

```
Int.divide(-7, 2) == Some(-4)
Int.divide(7, -2) == Some(-4)
Int.divide(1, 0) == None
```

## `even?`

```midnite
fun even?(n : Int) : Bool
```

Whether the number is divisible by two.

```
Int.even?(-4)
Int.even?(0)
```

## `gcd`

```midnite
fun gcd(left : Int, right : Int) : Int
```

The greatest common divisor, always nonnegative. Two zeros give zero.

```
Int.gcd(-18, 24) == 6
Int.gcd(0, -5) == 5
Int.gcd(0, 0) == 0
```

## `lcm`

```midnite
fun lcm(left : Int, right : Int) : Int
```

The least common multiple, always nonnegative. A zero on either side
gives zero. Divide out the common factor before multiplying.

```
Int.lcm(6, -8) == 24
Int.lcm(0, 0) == 0
```

## `modulo`

```midnite
fun modulo(left : Int, right : Int) : Option<Int>
```

Like `mod`, give the remainder with the divisor's sign or zero.
A zero divisor gives `None`.

```
Int.modulo(-7, 2) == Some(1)
Int.modulo(7, -2) == Some(-1)
Int.modulo(1, 0) == None
```

## `odd?`

```midnite
fun odd?(n : Int) : Bool
```

Whether the number is not divisible by two.

```
Int.odd?(-3)
not Int.odd?(2 ^ 80)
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

## `to_float`

```midnite
fun to_float(n : Int) : Option<Float>
```

The same number as a `Float`, or `None` if it would round or overflow.
To allow either, use `Float.approximate`.

```
Int.to_float(3) == Some(3.0)
Int.to_float(9007199254740993) == None
Int.to_float(9007199254740994) == Some(9007199254740994)
Int.to_float(2 ^ 1024) == None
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
