# Tzdb

Versioned snapshots of the IANA time zone database.

Write `import Tzdb` and `import TimeZone`. Pass a snapshot to
`TimeZone.lookup`, as in `TimeZone.lookup("Asia/Tokyo", ~rules = Tzdb.v2026f)`.
Lookups don't read files or consult the host. Using `Date`, `Time` or
`Timestamp` alone doesn't add these tables to the program.

- `Period`: A stretch of UTC with one offset.
- `Snapshot`: One release of the rules for local years 1970 through 2099.
- `periods`: The periods for an exact IANA name or link, earliest first. `None` means the name is unknown. Only offset changes start a new period.
- `v2026c`: IANA release 2026c. Under these rules Havana repeats an hour on November 1, 2026.
- `v2026f`: IANA release 2026f. Under these rules Havana skips the clock change of November 1, 2026.
- `version`: The IANA release name.

## `Period`

```midnite
type Period = Period(start : Int, stop : Int, offset_seconds : Int)
# derives Eq
```

A stretch of UTC with one offset.

`start` and `stop` are Unix seconds. The offset applies at `start` but
not at `stop`. Add `offset_seconds` to UTC to get the local reading.
It is positive east of UTC.

```
Tzdb.periods("UTC", ~rules = Tzdb.v2026f)
  == Some([Tzdb.Period(start = -86_400, stop = 4_102_531_200, offset_seconds = 0)])
```

## `Snapshot`

```midnite
type Snapshot
implement Eq for Snapshot
```

One release of the rules for local years 1970 through 2099.

A later release can revise past offsets as well as predictions of future
ones. Keep the version with the zone name to reproduce a conversion.

```
Tzdb.v2026c /= Tzdb.v2026f
```

## `periods`

```midnite
fun periods(id : String, ~rules : Snapshot) : Option<List<Period>>
```

The periods for an exact IANA name or link, earliest first. `None`
means the name is unknown. Only offset changes start a new period.

The periods cover UTC from the start of 1969-12-31 to the start of
2100-01-02, exclusive. The extra day at each end keeps all possible
instants for local years 1970 through 2099. For calendar conversions
use `TimeZone.to_local` and `TimeZone.resolve` instead.

```
Tzdb.periods("US/Eastern", ~rules = Tzdb.v2026f)
  == Tzdb.periods("America/New_York", ~rules = Tzdb.v2026f)
Tzdb.periods("+05:45", ~rules = Tzdb.v2026f) == None
```

## `v2026c`

```midnite
v2026c : Snapshot
```

IANA release 2026c. Under these rules Havana repeats an hour on
November 1, 2026.

```
Tzdb.version(Tzdb.v2026c) == "2026c"
```

## `v2026f`

```midnite
v2026f : Snapshot
```

IANA release 2026f. Under these rules Havana skips the clock change
of November 1, 2026.

```
Tzdb.periods("America/Havana", ~rules = Tzdb.v2026f)
  /= Tzdb.periods("America/Havana", ~rules = Tzdb.v2026c)
```

## `version`

```midnite
fun version(rules : Snapshot) : String
```

The IANA release name.

```
Tzdb.version(Tzdb.v2026f) == "2026f"
```
