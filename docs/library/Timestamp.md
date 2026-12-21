# Timestamp

Instants on the UTC timeline, to the nanosecond.

Write `import Timestamp` or `import Timestamp exposing (Timestamp)`.
An instant has a UTC date and time. No function here reads a clock or
uses a local time zone. To convert a wall clock reading, import `Clock`
too and write `Clock.now() |> Timestamp.from_unix_milliseconds()`.
To see an instant in a named zone, use `TimeZone.to_local`.

- `Timestamp`: An instant in years 1 through 9999 UTC. Every day has 86,400 seconds, with no separate leap second. Two timestamps are equal if they describe the same instant, even with different offsets or trailing zeros. Timestamps are `Comparable`: `List.sort` orders them by instant.
- `Error`: Why a timestamp couldn't be read or converted.
- `from_utc`: Interpret a date and time as UTC.
- `date_utc`: The UTC date. It can differ from the date in the input text.
- `time_utc`: The UTC time of day.
- `parse`: Read `YYYY-MM-DDThh:mm:ss` followed by `Z` or a signed offset `±hh:mm`.
- `to_string`: Write UTC with nine fractional digits and a final `Z`.
- `before?`: Whether `timestamp` is strictly earlier than `other`.
- `from_unix_milliseconds`: Convert milliseconds since `1970-01-01T00:00:00Z`, as returned by `Clock.now()`. The range is `-62_135_596_800_000` through `253_402_300_799_999`.
- `to_unix_milliseconds`: Milliseconds since `1970-01-01T00:00:00Z`, without rounding.

## `Timestamp`

```midnite
type Timestamp
implement Comparable for Timestamp
implement Debug.Inspectable for Timestamp
```

An instant in years 1 through 9999 UTC. Every day has 86,400 seconds,
with no separate leap second. Two timestamps are equal if they describe
the same instant, even with different offsets or trailing zeros.
Timestamps are `Comparable`: `List.sort` orders them by instant.

```
Timestamp.parse("2026-01-01T00:30:00+01:00")
  == Timestamp.parse("2025-12-31T23:30:00.000Z")
```

## `Error`

```midnite
type Error =
  | InvalidFormat
  | BadDate(Date.Error)
  | BadTime(Time.Error)
  | InvalidOffset
  | OutOfRange
  | InexactMilliseconds
```

Why a timestamp couldn't be read or converted.

`InvalidFormat` includes a missing `T` or missing seconds. `BadDate`
and `BadTime` carry the error from the part that failed. `InvalidOffset`
includes a missing offset. `OutOfRange` means the UTC date falls outside
years 1 through 9999. `InexactMilliseconds` means the conversion would
discard a fraction of a millisecond.

```
Timestamp.parse("2000-01-01T12:00:00") == Err(Timestamp.InvalidOffset)
Timestamp.parse("0001-01-01T00:00:00+00:01") == Err(Timestamp.OutOfRange)
```

## `from_utc`

```midnite
fun from_utc(date : Date, ~time : Time) : Timestamp
```

Interpret a date and time as UTC.

```
(let
   Ok(t) <- Timestamp.from_unix_milliseconds(-1)
   Ok(epoch) <- Timestamp.from_unix_milliseconds(0)
   date = Timestamp.date_utc(t)
   time = Timestamp.time_utc(epoch)
 in Ok(Timestamp.from_utc(date, ~time))) == Timestamp.parse("1969-12-31T00:00:00Z")
```

## `date_utc`

```midnite
fun date_utc(timestamp : Timestamp) : Date
```

The UTC date. It can differ from the date in the input text.

```
Timestamp.parse("1970-01-01T00:30:00+01:00") |> Result.map(Timestamp.date_utc)
  == Timestamp.from_unix_milliseconds(-1) |> Result.map(Timestamp.date_utc)
```

## `time_utc`

```midnite
fun time_utc(timestamp : Timestamp) : Time
```

The UTC time of day.

```
Timestamp.parse("2000-01-01T05:45:00+05:45") |> Result.map(Timestamp.time_utc)
  == Timestamp.from_unix_milliseconds(0) |> Result.map(Timestamp.time_utc)
```

## `parse`

```midnite
fun parse(text : String) : Result<Timestamp, Error>
```

Read `YYYY-MM-DDThh:mm:ss` followed by `Z` or a signed offset `±hh:mm`.

Seconds may have a point and one to nine fractional digits. Use ASCII
digits and uppercase `T` and `Z`. Offset hours run from 00 to 23 and
minutes from 00 to 59. `-00:00` identifies the same instant as `Z`.

Only the instant is kept. Save the input separately if the offset or
the number of fractional digits matters.

```
Timestamp.parse("1970-01-01T00:00:00Z") == Timestamp.from_unix_milliseconds(0)
Timestamp.parse("1970-01-01T00:00Z") == Err(Timestamp.InvalidFormat)
Timestamp.parse("1970-01-01T00:00:00+24:00") == Err(Timestamp.InvalidOffset)
```

## `to_string`

```midnite
fun to_string(timestamp : Timestamp) : String
```

Write UTC with nine fractional digits and a final `Z`.

```
Timestamp.parse("2026-01-01T00:30:00.1+01:00")
  |> Result.map(Timestamp.to_string) == Ok("2025-12-31T23:30:00.100000000Z")
```

## `before?`

```midnite
fun before?(timestamp : Timestamp, ~other : Timestamp) : Bool
```

Whether `timestamp` is strictly earlier than `other`.

```
(let
   Ok(a) <- Timestamp.parse("1970-01-01T00:00:00.000000001Z")
   Ok(b) <- Timestamp.parse("1970-01-01T00:00:00.000000002Z")
 in Ok(Timestamp.before?(a, ~other = b))) == Ok(True)
```

## `from_unix_milliseconds`

```midnite
fun from_unix_milliseconds(milliseconds : Int) : Result<Timestamp, Error>
```

Convert milliseconds since `1970-01-01T00:00:00Z`, as returned by
`Clock.now()`. The range is `-62_135_596_800_000` through `253_402_300_799_999`.

```
Timestamp.from_unix_milliseconds(-1)
  |> Result.map(Timestamp.to_string) == Ok("1969-12-31T23:59:59.999000000Z")
Timestamp.from_unix_milliseconds(253_402_300_800_000) == Err(Timestamp.OutOfRange)
```

## `to_unix_milliseconds`

```midnite
fun to_unix_milliseconds(timestamp : Timestamp) : Result<Int, Error>
```

Milliseconds since `1970-01-01T00:00:00Z`, without rounding.

```
Timestamp.parse("1970-01-01T00:00:00.001Z")
  |> Result.and_then(Timestamp.to_unix_milliseconds) == Ok(1)
Timestamp.parse("1970-01-01T00:00:00.000000001Z")
  |> Result.and_then(Timestamp.to_unix_milliseconds)
  == Err(Timestamp.InexactMilliseconds)
```
