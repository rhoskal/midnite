# Date

Calendar dates without a time of day or a time zone.

Write `import Date` or `import Date exposing (Date)`. Dates are
`Comparable`: `a < b` means `a` is earlier than `b`, and
`List.sort(dates)` puts the days in chronological order.

**10 stable** · Since 0.1.0

- `Date`: A Gregorian calendar day from `0001-01-01` through `9999-12-31`.
- `Error`: Why parsing, constructing or shifting a date failed.
- `add_days`: Move forward by `count` calendar days, or back for a negative count.
- `before?`: Whether `left` is earlier than `right`. Equal dates give `False`.
- `days_since`: The number of days from `start` to `date`, negative if `date` is earlier.
- `from_epoch_day`: Make a date from a signed count of days since `1970-01-01`.
- `from_parts`: Make a date from a year, month and day.
- `parse`: Read exactly `YYYY-MM-DD` with ASCII digits and no surrounding space.
- `to_epoch_day`: The signed count of days since `1970-01-01`.
- `to_string`: Write the date as `YYYY-MM-DD`, including leading zeros.

## `Date`

```midnite
type Date
implement Eq for Date
implement Comparable for Date
```

A Gregorian calendar day from `0001-01-01` through `9999-12-31`.

Gregorian rules apply even before the calendar was adopted. There
is no year zero.

**Example**

```midnite
Date.parse("0001-01-01") == Date.from_epoch_day(-719_162)
(let
   Ok(a) <- Date.parse("2024-02-29")
   Ok(b) <- Date.parse("2024-03-01")
 in Ok(List.sort([b, a]) == [a, b])) == Ok(True)
```

**Stable** · Since 0.1.0

## `Error`

```midnite
type Error =
  | InvalidFormat
  | InvalidYear
  | InvalidMonth
  | InvalidDay
  | OutOfRange
# derives Eq
```

Why parsing, constructing or shifting a date failed.

`InvalidFormat` means the text doesn't have the form `YYYY-MM-DD`.
`InvalidYear`, `InvalidMonth` and `InvalidDay` name the first part
outside its range. `OutOfRange` means a day count would take the
date outside years 1 through 9999.

**Example**

```midnite
Date.from_parts(~year = 0, ~month = 0, ~day = 0) == Err(Date.InvalidYear)
```

**Stable** · Since 0.1.0

## `add_days`

```midnite
fun add_days(date : Date, ~count : Int) : Result<Date, Error>
```

Move forward by `count` calendar days, or back for a negative count.

Moving outside years 1 through 9999 gives `Err(Date.OutOfRange)`.

**Example**

```midnite
Date.parse("2024-03-01")
  |> Result.and_then(fn (date) -> Date.add_days(date, ~count = -1))
  == Date.parse("2024-02-29")
Date.parse("9999-12-31")
  |> Result.and_then(fn (date) -> Date.add_days(date, ~count = 1))
  == Err(Date.OutOfRange)
```

**Stable** · Since 0.1.0

## `before?`

```midnite
fun before?(left : Date, right : Date) : Bool
```

Whether `left` is earlier than `right`. Equal dates give `False`.

**Example**

```midnite
Date.from_epoch_day(0)
  |> Result.map(fn (d) -> Date.before?(d, d)) == Ok(False)
```

**Stable** · Since 0.1.0

## `days_since`

```midnite
fun days_since(date : Date, ~start : Date) : Int
```

The number of days from `start` to `date`, negative if `date` is earlier.

**Example**

```midnite
(let
   Ok(start) <- Date.parse("2024-02-28")
   Ok(finish) <- Date.parse("2024-03-01")
 in Ok(Date.days_since(finish, ~start))) == Ok(2)
```

**Stable** · Since 0.1.0

## `from_epoch_day`

```midnite
fun from_epoch_day(days : Int) : Result<Date, Error>
```

Make a date from a signed count of days since `1970-01-01`.

Counts outside `-719_162` through `2_932_896` give `Err(Date.OutOfRange)`.

**Example**

```midnite
Date.from_epoch_day(-1) == Date.parse("1969-12-31")
Date.from_epoch_day(2_932_897) == Err(Date.OutOfRange)
```

**Stable** · Since 0.1.0

## `from_parts`

```midnite
fun from_parts(~year : Int, ~month : Int, ~day : Int) : Result<Date, Error>
```

Make a date from a year, month and day.

Years run from 1 through 9999 and months from 1 through 12. Days
start at 1. A day past the end of the month gives `Err(Date.InvalidDay)`
rather than rolling over into the next month.

**Example**

```midnite
Date.from_parts(~year = 2000, ~month = 2, ~day = 29) == Date.parse("2000-02-29")
Date.from_parts(~year = 1900, ~month = 2, ~day = 29) == Err(Date.InvalidDay)
```

**Stable** · Since 0.1.0

## `parse`

```midnite
fun parse(text : String) : Result<Date, Error>
```

Read exactly `YYYY-MM-DD` with ASCII digits and no surrounding space.

**Example**

```midnite
Date.parse("0000-12-31") == Err(Date.InvalidYear)
Date.parse("2024-13-01") == Err(Date.InvalidMonth)
Date.parse("2024-04-31") == Err(Date.InvalidDay)
Date.parse("2024-4-01") == Err(Date.InvalidFormat)
```

**Stable** · Since 0.1.0

## `to_epoch_day`

```midnite
fun to_epoch_day(date : Date) : Int
```

The signed count of days since `1970-01-01`.

**Example**

```midnite
Date.parse("1970-01-01") |> Result.map(Date.to_epoch_day) == Ok(0)
```

**Stable** · Since 0.1.0

## `to_string`

```midnite
fun to_string(date : Date) : String
```

Write the date as `YYYY-MM-DD`, including leading zeros.

**Example**

```midnite
Date.parse("0099-03-07") |> Result.map(Date.to_string) == Ok("0099-03-07")
```

**Stable** · Since 0.1.0
