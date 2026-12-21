# Date

Calendar dates without a time of day or a time zone.

Write `import Date` or `import Date exposing (Date)`. Dates are
`Comparable`: `a < b` means `a` is earlier than `b`, and
`List.sort(dates)` puts the days in chronological order.

- `Date`: A day from `0001-01-01` through `9999-12-31`. Gregorian rules apply even before the calendar was adopted. There is no year zero.
- `Error`: Why a date couldn't be made.
- `from_parts`: Make a date from a year, a month (1 through 12) and a day (from 1). A day past the end of the month is an error, not a day in the next month.
- `parse`: Read exactly `YYYY-MM-DD` with ASCII digits and no surrounding space.
- `to_string`: Write the date as `YYYY-MM-DD`, including leading zeros.
- `add_days`: Move forward by `count` calendar days, or back for a negative count.
- `days_since`: The number of days from `other` to `date`, negative if `date` is earlier.
- `before?`: Whether `date` is earlier than `other`. Equal dates give `False`.
- `from_epoch_day`: Make a date from a count of days since `1970-01-01`. Counts run from `-719_162` through `2_932_896`.
- `to_epoch_day`: The signed count of days since `1970-01-01`.

## `Date`

```midnite
type Date
implement Comparable for Date
implement Debug.Inspectable for Date
```

A day from `0001-01-01` through `9999-12-31`. Gregorian rules apply
even before the calendar was adopted. There is no year zero.

```
Date.parse("0001-01-01") == Date.from_epoch_day(-719_162)
(let
   Ok(a) <- Date.parse("2024-02-29")
   Ok(b) <- Date.parse("2024-03-01")
 in Ok(List.sort([b, a]) == [a, b])) == Ok(True)
```

## `Error`

```midnite
type Error =
  | InvalidFormat
  | InvalidYear
  | InvalidMonth
  | InvalidDay
  | OutOfRange
```

Why a date couldn't be made.

`InvalidFormat` means the text doesn't have the form `YYYY-MM-DD`.
`InvalidYear`, `InvalidMonth` and `InvalidDay` name the first part
outside its range. `OutOfRange` means a day count would take the
date outside years 1 through 9999.

```
Date.from_parts(~year = 0, ~month = 0, ~day = 0) == Err(Date.InvalidYear)
```

## `from_parts`

```midnite
fun from_parts(~year : Int, ~month : Int, ~day : Int) : Result<Date, Error>
```

Make a date from a year, a month (1 through 12) and a day (from 1).
A day past the end of the month is an error, not a day in the next month.

```
Date.from_parts(~year = 2000, ~month = 2, ~day = 29) == Date.parse("2000-02-29")
Date.from_parts(~year = 1900, ~month = 2, ~day = 29) == Err(Date.InvalidDay)
```

## `parse`

```midnite
fun parse(text : String) : Result<Date, Error>
```

Read exactly `YYYY-MM-DD` with ASCII digits and no surrounding space.

```
Date.parse("0000-12-31") == Err(Date.InvalidYear)
Date.parse("2024-13-01") == Err(Date.InvalidMonth)
Date.parse("2024-04-31") == Err(Date.InvalidDay)
Date.parse("2024-4-01") == Err(Date.InvalidFormat)
```

## `to_string`

```midnite
fun to_string(date : Date) : String
```

Write the date as `YYYY-MM-DD`, including leading zeros.

```
Date.parse("0099-03-07") |> Result.map(Date.to_string) == Ok("0099-03-07")
```

## `add_days`

```midnite
fun add_days(date : Date, ~count : Int) : Result<Date, Error>
```

Move forward by `count` calendar days, or back for a negative count.

```
Date.parse("2024-03-01")
  |> Result.and_then(fn (date) -> Date.add_days(date, ~count = -1))
  == Date.parse("2024-02-29")
Date.parse("9999-12-31")
  |> Result.and_then(fn (date) -> Date.add_days(date, ~count = 1))
  == Err(Date.OutOfRange)
```

## `days_since`

```midnite
fun days_since(date : Date, ~other : Date) : Int
```

The number of days from `other` to `date`, negative if `date` is earlier.

```
(let
   Ok(start) <- Date.parse("2024-02-28")
   Ok(finish) <- Date.parse("2024-03-01")
 in Ok(Date.days_since(finish, ~other = start))) == Ok(2)
```

## `before?`

```midnite
fun before?(date : Date, ~other : Date) : Bool
```

Whether `date` is earlier than `other`. Equal dates give `False`.

```
Date.from_epoch_day(0)
  |> Result.map(fn (d) -> Date.before?(d, ~other = d)) == Ok(False)
```

## `from_epoch_day`

```midnite
fun from_epoch_day(days : Int) : Result<Date, Error>
```

Make a date from a count of days since `1970-01-01`. Counts run from
`-719_162` through `2_932_896`.

```
Date.from_epoch_day(-1) == Date.parse("1969-12-31")
Date.from_epoch_day(2_932_897) == Err(Date.OutOfRange)
```

## `to_epoch_day`

```midnite
fun to_epoch_day(date : Date) : Int
```

The signed count of days since `1970-01-01`.

```
Date.parse("1970-01-01") |> Result.map(Date.to_epoch_day) == Ok(0)
```
