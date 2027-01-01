# Bitwise

Operations on integers and on words of an explicit width.

Write `import Bitwise` to use these functions. An `Int` has as many
bits as it needs. In two's complement the bits to the left are all
zeros for a nonnegative integer and all ones for a negative integer.

Functions with `~width` use only that many low bits and treat them
as an unsigned word. For example, the low eight bits of `-1` are
`255`. A width of zero or less selects no bits. A negative shift or
rotation count moves bits in the opposite direction. A large left
shift or wide word can exhaust available memory.

- `band`: The bits set in both `n` and `mask` (bitwise AND).
- `bnot`: Every bit of `n` inverted. This gives `-n - 1`.
- `bor`: The bits set in `n`, in `mask` or in both (bitwise OR).
- `bxor`: The bits set in exactly one of `n` and `mask` (bitwise exclusive OR).
- `count_ones`: The number of ones among the low `width` bits (the Hamming weight).
- `count_zeros`: The number of zeros among the low `width` bits.
- `hamming_distance`: How many of the low `width` bits differ between `left` and `right`.
- `leading_zeros`: Consecutive zeros from the left of the word. If all bits are zero, count the whole word.
- `rotate_left`: Rotate the low `width` bits left, wrapping outgoing bits around to the right. A negative count rotates right.
- `rotate_right`: Rotate the low `width` bits right, wrapping outgoing bits around to the left. A negative count rotates left.
- `shift_left`: Shift left, filling with zeros on the right. No high bits are lost. A negative count shifts right, copying the sign bit.
- `shift_right`: Shift right, filling with copies of the sign bit. A negative number stays negative. A negative count shifts left.
- `shift_right_logical`: Shift the low `width` bits right, filling with zeros. A negative count shifts left within the word. Moving the full width or more gives zero.
- `trailing_zeros`: Consecutive zeros from the right of the word. If all bits are zero, count the whole word.

## `band`

```midnite
fun band(n : Int, ~mask : Int) : Int
```

The bits set in both `n` and `mask` (bitwise AND).

```
Bitwise.band(0b1100, ~mask = 0b1010) == 0b1000
```

## `bnot`

```midnite
fun bnot(n : Int) : Int
```

Every bit of `n` inverted. This gives `-n - 1`.

```
Bitwise.bnot(0) == -1
Bitwise.bnot(-0x8000_0000_0000_0000) == 0x7FFF_FFFF_FFFF_FFFF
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

## `count_ones`

```midnite
fun count_ones(n : Int, ~width : Int) : Int
```

The number of ones among the low `width` bits (the Hamming weight).

```
Bitwise.count_ones(0b1011, ~width = 4) == 3
Bitwise.count_ones(-1, ~width = 128) == 128
```

## `count_zeros`

```midnite
fun count_zeros(n : Int, ~width : Int) : Int
```

The number of zeros among the low `width` bits.

```
Bitwise.count_zeros(0b101100, ~width = 8) == 5
Bitwise.count_zeros(-1, ~width = 8) == 0
```

## `hamming_distance`

```midnite
fun hamming_distance(left : Int, right : Int, ~width : Int) : Int
```

How many of the low `width` bits differ between `left` and `right`.

```
Bitwise.hamming_distance(0b1100, 0b1010, ~width = 4) == 2
Bitwise.hamming_distance(0, -1, ~width = 8) == 8
Bitwise.hamming_distance(0x100, 0, ~width = 8) == 0
```

## `leading_zeros`

```midnite
fun leading_zeros(n : Int, ~width : Int) : Int
```

Consecutive zeros from the left of the word. If all bits are zero,
count the whole word.

```
Bitwise.leading_zeros(0b101100, ~width = 8) == 2
Bitwise.leading_zeros(0, ~width = 8) == 8
Bitwise.leading_zeros(-255, ~width = 8) == 7
```

## `rotate_left`

```midnite
fun rotate_left(n : Int, ~width : Int, ~by : Int) : Int
```

Rotate the low `width` bits left, wrapping outgoing bits around to
the right. A negative count rotates right.

```
Bitwise.rotate_left(0x81, ~width = 8, ~by = 1) == 3
Bitwise.rotate_left(-1, ~width = 8, ~by = 8) == 255
Bitwise.rotate_left(1, ~width = 8, ~by = -1) == 0x80
```

## `rotate_right`

```midnite
fun rotate_right(n : Int, ~width : Int, ~by : Int) : Int
```

Rotate the low `width` bits right, wrapping outgoing bits around to
the left. A negative count rotates left.

```
Bitwise.rotate_right(3, ~width = 8, ~by = 1) == 0x81
Bitwise.rotate_right(1, ~width = 65, ~by = 1) == 2 ^ 64
Bitwise.rotate_right(1, ~width = 0, ~by = 1) == 0
```

## `shift_left`

```midnite
fun shift_left(n : Int, ~by : Int) : Int
```

Shift left, filling with zeros on the right. No high bits are lost.
A negative count shifts right, copying the sign bit.

```
Bitwise.shift_left(0b101, ~by = 2) == 0b10100
Bitwise.shift_left(1, ~by = 64) == 18446744073709551616
Bitwise.shift_left(-3, ~by = -1) == -2
```

## `shift_right`

```midnite
fun shift_right(n : Int, ~by : Int) : Int
```

Shift right, filling with copies of the sign bit. A negative number
stays negative. A negative count shifts left.

```
Bitwise.shift_right(-3, ~by = 1) == -2
Bitwise.shift_right(-1, ~by = 100) == -1
Bitwise.shift_right(3, ~by = -2) == 12
```

## `shift_right_logical`

```midnite
fun shift_right_logical(n : Int, ~width : Int, ~by : Int) : Int
```

Shift the low `width` bits right, filling with zeros. A negative count
shifts left within the word. Moving the full width or more gives zero.

```
Bitwise.shift_right_logical(-1, ~width = 8, ~by = 1) == 127
Bitwise.shift_right_logical(-1, ~width = 8, ~by = 0) == 255
Bitwise.shift_right_logical(0x1FF, ~width = 8, ~by = 8) == 0
Bitwise.shift_right_logical(0x81, ~width = 8, ~by = -1) == 2
```

## `trailing_zeros`

```midnite
fun trailing_zeros(n : Int, ~width : Int) : Int
```

Consecutive zeros from the right of the word. If all bits are zero,
count the whole word.

```
Bitwise.trailing_zeros(0b101100, ~width = 8) == 2
Bitwise.trailing_zeros(0x100, ~width = 8) == 8
Bitwise.trailing_zeros(-8, ~width = 8) == 3
```
