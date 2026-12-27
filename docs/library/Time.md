# Time

Time of day without a date or a time zone.

Write `import Time` or `import Time exposing (Time)`. Use a `Time` for
the hour a shop opens, not for how long it stays open. A `Timestamp`
identifies an instant instead.

- `Error`: Why a time couldn't be made.
- `Time`: A clock reading from `00:00` through `23:59:59.999999999`. Times are `Comparable`, from midnight onwards. Different spellings of the same time give equal values.
- `before?`: Whether `left` is earlier on the clock than `right`.
- `from_nanoseconds`: Make a time from its number of nanoseconds into the day, from 0 through `86_399_999_999_999`.
- `parse`: Read `hh:mm` or `hh:mm:ss` with optional fractional seconds.
- `to_nanoseconds`: The number of nanoseconds into a day of 86,400 seconds. This is an ordering key, not a measurement of time elapsed since local midnight.
- `to_string`: Write the time as `hh:mm:ss.fffffffff`, always with nine fractional digits.

## `Error`

```midnite
type Error =
  | InvalidFormat
  | InvalidTime
  | UnsupportedPrecision
# derives Eq
```

Why a time couldn't be made.

`InvalidFormat` means the text has the wrong form. `InvalidTime`
means a number is outside its range. `UnsupportedPrecision` means
there are more than nine digits after the decimal point.

```
Time.parse("24:00") == Err(Time.InvalidTime)
Time.parse("09:30:00.1234567890") == Err(Time.UnsupportedPrecision)
```

## `Time`

```midnite
type Time
implement Eq for Time
implement Comparable for Time
```

A clock reading from `00:00` through `23:59:59.999999999`.
Times are `Comparable`, from midnight onwards. Different spellings
of the same time give equal values.

```
Time.parse("09:30") == Time.parse("09:30:00.000")
```

## `before?`

```midnite
fun before?(left : Time, right : Time) : Bool
```

Whether `left` is earlier on the clock than `right`.

```
(let
   Ok(morning) <- Time.parse("09:30")
   Ok(noon) <- Time.parse("12:00")
 in Ok(Time.before?(morning, noon))) == Ok(True)
```

## `from_nanoseconds`

```midnite
fun from_nanoseconds(nanoseconds : Int) : Result<Time, Error>
```

Make a time from its number of nanoseconds into the day, from 0 through
`86_399_999_999_999`.

```
Time.from_nanoseconds(86_399_999_999_999) == Time.parse("23:59:59.999999999")
Time.from_nanoseconds(86_400_000_000_000) == Err(Time.InvalidTime)
```

## `parse`

```midnite
fun parse(text : String) : Result<Time, Error>
```

Read `hh:mm` or `hh:mm:ss` with optional fractional seconds.

Use ASCII digits. Seconds may be followed by a point and one to nine
digits. Hours run from 00 to 23, minutes and seconds from 00 to 59.
There is no separate leap second.

```
Time.parse("09:30:00.1") == Time.parse("09:30:00.100000000")
Time.parse("9:30") == Err(Time.InvalidFormat)
Time.parse("09:30.5") == Err(Time.InvalidFormat)
Time.parse("23:59:60") == Err(Time.InvalidTime)
```

## `to_nanoseconds`

```midnite
fun to_nanoseconds(time : Time) : Int
```

The number of nanoseconds into a day of 86,400 seconds. This is an
ordering key, not a measurement of time elapsed since local midnight.

```
Time.parse("00:01:00.5") |> Result.map(Time.to_nanoseconds) == Ok(60_500_000_000)
```

## `to_string`

```midnite
fun to_string(time : Time) : String
```

Write the time as `hh:mm:ss.fffffffff`, always with nine fractional digits.

```
Time.parse("09:30") |> Result.map(Time.to_string) == Ok("09:30:00.000000000")
Time.from_nanoseconds(1) |> Result.map(Time.to_string) == Ok("00:00:00.000000001")
```
