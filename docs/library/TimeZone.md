# TimeZone

Convert between instants and local calendar readings in a named zone.

Write `import TimeZone` and `import Tzdb`. Choose the rules when you
look up a zone, then reuse the zone for both directions. No function
reads a clock or uses the system time zone. The examples also use
`Date`, `Time` and `Timestamp`.

- `Error`: Why a lookup or conversion failed.
- `Local`: The date and time shown at an instant, and the offset in seconds east of UTC.
- `Resolution`: The possible instants for a local date and time.
- `TimeZone`: An IANA name with its rules from one snapshot. Both the spelling of the name and the version matter for equality.
- `lookup`: Look up a case-sensitive IANA name or link in `rules`. A numeric offset such as `-04:00` is not a zone name.
- `name`: The name used for lookup, even when it was a link to another name.
- `resolve`: Find the instants at which the local clock shows `date` and `time`.
- `to_local`: Show an instant in `zone`, keeping all nine fractional digits.
- `version`: The IANA release used for this zone.

## `Error`

```midnite
type Error =
  | UnknownZone(String)
  | OutsideCoverage
  | InvalidRules
# derives Eq
```

Why a lookup or conversion failed.

`UnknownZone` carries the requested name. `OutsideCoverage` means
the snapshot doesn't cover the input. `InvalidRules` indicates a
problem with the tables, such as more than two instants for one
reading. A known gap is a successful result, `Ok(TimeZone.Gap)`.

```
TimeZone.lookup("Mars/Olympus", ~rules = Tzdb.v2026f)
  == Err(TimeZone.UnknownZone("Mars/Olympus"))
```

## `Local`

```midnite
type Local = Local(date : Date, time : Time, offset_seconds : Int)
# derives Eq
```

The date and time shown at an instant, and the offset in seconds
east of UTC.

The offset tells the two occurrences of a repeated time apart. It
need not be a whole number of hours or even minutes.

```
let kathmandu = TimeZone.lookup("Asia/Kathmandu", ~rules = Tzdb.v2026f) in
  match Pair(kathmandu, Timestamp.parse("2025-06-30T18:20:00Z")) with
  | Pair(Ok(zone), Ok(at)) ->
      TimeZone.to_local(at, ~zone) |> Result.map(fn (local) -> local.offset_seconds)
        == Ok(20_700)
  | _ -> False
  end
```

## `Resolution`

```midnite
type Resolution =
  | Gap
  | Unique(Timestamp)
  | Ambiguous(Timestamp, Timestamp)
# derives Eq
```

The possible instants for a local date and time.

`Gap` means the clocks skipped that reading. `Unique` holds its one
instant. When clocks repeat a reading, `Ambiguous` gives the earlier
instant first. No instant is chosen for you.

```
let ny = TimeZone.lookup("America/New_York", ~rules = Tzdb.v2026f) in
  match Pair(ny, Timestamp.parse("2025-11-02T06:30:00Z")) with
  | Pair(Ok(zone), Ok(at)) ->
      (let
         Ok(local) <- TimeZone.to_local(at, ~zone)
         Ok(answer) <- TimeZone.resolve(~date = local.date, ~time = local.time, ~zone)
       in
       match answer with
       | TimeZone.Ambiguous(a, b) -> Ok(a < b and b == at)
       | _ -> Ok(False)
       end) == Ok(True)
  | _ -> False
  end
```

## `TimeZone`

```midnite
type TimeZone
implement Eq for TimeZone
```

An IANA name with its rules from one snapshot. Both the spelling of
the name and the version matter for equality.

```
TimeZone.lookup("America/Havana", ~rules = Tzdb.v2026c)
  /= TimeZone.lookup("America/Havana", ~rules = Tzdb.v2026f)
```

## `lookup`

```midnite
fun lookup(id : String, ~rules : Tzdb.Snapshot) : Result<TimeZone, Error>
```

Look up a case-sensitive IANA name or link in `rules`. A numeric
offset such as `-04:00` is not a zone name.

```
TimeZone.lookup("Europe/Paris", ~rules = Tzdb.v2026f)
  |> Result.map(TimeZone.name) == Ok("Europe/Paris")
TimeZone.lookup("-04:00", ~rules = Tzdb.v2026f) == Err(TimeZone.UnknownZone("-04:00"))
```

## `name`

```midnite
fun name(zone : TimeZone) : String
```

The name used for lookup, even when it was a link to another name.

```
TimeZone.lookup("US/Eastern", ~rules = Tzdb.v2026f)
  |> Result.map(TimeZone.name) == Ok("US/Eastern")
```

## `resolve`

```midnite
fun resolve(~date : Date, ~time : Time, ~zone : TimeZone) : Result<Resolution, Error>
```

Find the instants at which the local clock shows `date` and `time`.

Local dates run from 1970-01-01 through 2099-12-31. A date outside
that range gives `Err(TimeZone.OutsideCoverage)`, not `Ok(TimeZone.Gap)`.

```
let
    ny = TimeZone.lookup("America/New_York", ~rules = Tzdb.v2026f)
    reading = Pair(Date.parse("2025-03-09"), Time.parse("02:30"))
  in
  match Pair(ny, reading) with
  | Pair(Ok(zone), Pair(Ok(date), Ok(time))) ->
      TimeZone.resolve(~date, ~time, ~zone) == Ok(TimeZone.Gap)
  | _ -> False
  end
```

## `to_local`

```midnite
fun to_local(instant : Timestamp, ~zone : TimeZone) : Result<Local, Error>
```

Show an instant in `zone`, keeping all nine fractional digits.

The snapshots cover UTC from the start of 1969-12-31 up to but not
including 2100-01-02. The extra day on each side covers instants
returned by `resolve` at the edges of the local calendar.

```
let ny = TimeZone.lookup("America/New_York", ~rules = Tzdb.v2026f) in
  match Pair(ny, Timestamp.parse("2025-03-09T07:00:00.000000001Z")) with
  | Pair(Ok(zone), Ok(at)) ->
      TimeZone.to_local(at, ~zone) |> Result.map(fn (local) -> Time.to_string(local.time))
        == Ok("03:00:00.000000001")
  | _ -> False
  end
```

## `version`

```midnite
fun version(zone : TimeZone) : String
```

The IANA release used for this zone.

```
TimeZone.lookup("America/Havana", ~rules = Tzdb.v2026f)
  |> Result.map(TimeZone.version) == Ok("2026f")
```
