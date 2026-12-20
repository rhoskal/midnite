# Bitwise

Operations on the 64 bits of an `Int`.

Write `import Bitwise` to use these functions. The bits are those of a
signed integer in two's complement: the leftmost bit is the sign, and
`-1` has every bit set.

A shift discards the bits that pass either end. A rotation brings them
back at the other end. Both take a count `~by` from `0` through `63`.
Zero leaves the number unchanged. A count outside that range stops the
program.

- `band`: The bits set in both `n` and `mask` (bitwise AND).
- `bor`: The bits set in `n`, in `mask` or in both (bitwise OR).
- `bxor`: The bits set in exactly one of `n` and `mask` (bitwise exclusive OR).
- `bnot`: Every bit of `n` inverted, including the sign bit (bitwise NOT).
- `shift_left`: Shift the bits of `n` to the left, filling with zeros on the right.
- `shift_right`: Shift the bits of `n` to the right, filling with copies of the sign bit. A negative number stays negative.
- `shift_right_logical`: Shift the bits of `n` to the right, filling with zeros even for a negative number.
- `rotate_left`: Rotate the bits of `n` to the left, wrapping the leftmost bits around to the right.
- `rotate_right`: Rotate the bits of `n` to the right, wrapping the rightmost bits around to the left.
- `count_ones`: The number of bits set in `n` (its Hamming weight). The sign bit counts.
- `count_zeros`: The number of zeros among all 64 bits of `n`.
- `leading_zeros`: The number of consecutive zeros starting at the sign bit of `n`. A negative `Int` has no leading zeros.
- `trailing_zeros`: The number of consecutive zeros starting at the rightmost bit of `n`.
- `hamming_distance`: The number of bit positions where `n` and `other` differ.

## `band`

```midnite
fun band(n : Int, ~mask : Int) : Int
```

The bits set in both `n` and `mask` (bitwise AND).

```
Bitwise.band(0b1100, ~mask = 0b1010) == 0b1000
```

## `bor`

```midnite
fun bor(n : Int, ~mask : Int) : Int
```

The bits set in `n`, in `mask` or in both (bitwise OR).

```
Bitwise.bor(0b1100, ~mask = 0b1010) == 0b1110
```

## `bxor`

```midnite
fun bxor(n : Int, ~mask : Int) : Int
```

The bits set in exactly one of `n` and `mask` (bitwise exclusive OR).

```
Bitwise.bxor(0b1100, ~mask = 0b1010) == 0b0110
```

## `bnot`

```midnite
fun bnot(n : Int) : Int
```

Every bit of `n` inverted, including the sign bit (bitwise NOT).

```
Bitwise.bnot(0) == -1
Bitwise.bnot(-0x8000_0000_0000_0000) == 0x7FFF_FFFF_FFFF_FFFF
```

## `shift_left`

```midnite
fun shift_left(n : Int, ~by : Int) : Int
```

Shift the bits of `n` to the left, filling with zeros on the right.

```
Bitwise.shift_left(0b101, ~by = 2) == 0b10100
Bitwise.shift_left(1, ~by = 63) == -0x8000_0000_0000_0000
Bitwise.shift_left(-0x8000_0000_0000_0000, ~by = 1) == 0
```

## `shift_right`

```midnite
fun shift_right(n : Int, ~by : Int) : Int
```

Shift the bits of `n` to the right, filling with copies of the sign bit.
A negative number stays negative.

```
Bitwise.shift_right(-3, ~by = 1) == -2
Bitwise.shift_right(-1, ~by = 1) == -1
```

## `shift_right_logical`

```midnite
fun shift_right_logical(n : Int, ~by : Int) : Int
```

Shift the bits of `n` to the right, filling with zeros even for a negative
number.

```
Bitwise.shift_right_logical(-1, ~by = 1) == 0x7FFF_FFFF_FFFF_FFFF
Bitwise.shift_right_logical(-1, ~by = 0) == -1
```

## `rotate_left`

```midnite
fun rotate_left(n : Int, ~by : Int) : Int
```

Rotate the bits of `n` to the left, wrapping the leftmost bits around
to the right.

```
Bitwise.rotate_left(0x1200_0000_0000_0034, ~by = 8) == 0x3412
Bitwise.rotate_left(-0x8000_0000_0000_0000, ~by = 1) == 1
Bitwise.rotate_left(42, ~by = 0) == 42
```

## `rotate_right`

```midnite
fun rotate_right(n : Int, ~by : Int) : Int
```

Rotate the bits of `n` to the right, wrapping the rightmost bits around
to the left.

```
Bitwise.rotate_right(0x3412, ~by = 8) == 0x1200_0000_0000_0034
Bitwise.rotate_right(1, ~by = 1) == -0x8000_0000_0000_0000
11 |> Bitwise.rotate_left(~by = 63) |> Bitwise.rotate_right(~by = 63) == 11
```

## `count_ones`

```midnite
fun count_ones(n : Int) : Int
```

The number of bits set in `n` (its Hamming weight). The sign bit counts.

```
Bitwise.count_ones(0b1011) == 3
Bitwise.count_ones(0) == 0
Bitwise.count_ones(-1) == 64
```

## `count_zeros`

```midnite
fun count_zeros(n : Int) : Int
```

The number of zeros among all 64 bits of `n`.

```
Bitwise.count_zeros(0b101100) == 61
Bitwise.count_zeros(0) == 64
Bitwise.count_zeros(-1) == 0
```

## `leading_zeros`

```midnite
fun leading_zeros(n : Int) : Int
```

The number of consecutive zeros starting at the sign bit of `n`.
A negative `Int` has no leading zeros.

```
Bitwise.leading_zeros(0b101100) == 58
Bitwise.leading_zeros(0) == 64
Bitwise.leading_zeros(-1) == 0
```

## `trailing_zeros`

```midnite
fun trailing_zeros(n : Int) : Int
```

The number of consecutive zeros starting at the rightmost bit of `n`.

```
Bitwise.trailing_zeros(0b101100) == 2
Bitwise.trailing_zeros(0) == 64
Bitwise.trailing_zeros(-8) == 3
```

## `hamming_distance`

```midnite
fun hamming_distance(n : Int, ~other : Int) : Int
```

The number of bit positions where `n` and `other` differ.

```
Bitwise.hamming_distance(0b1100, ~other = 0b1010) == 2
Bitwise.hamming_distance(42, ~other = 42) == 0
Bitwise.hamming_distance(0, ~other = -1) == 64
```
