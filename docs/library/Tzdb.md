# Tzdb

Versioned snapshots of the IANA time zone database.

Write `import Tzdb` and `import TimeZone`. Pass a snapshot to
`TimeZone.lookup`, as in `TimeZone.lookup("Asia/Tokyo", ~rules = Tzdb.v2026f)`.
Lookups don't read files or consult the host. Using `Date`, `Time` or
`Timestamp` alone doesn't add these tables to the program.

**6 stable** · Since 0.1.0

- `Period`: An interval during which a zone has a single UTC offset.
- `Snapshot`: One release of the rules for local years 1970 through 2099.
- `periods`: The offset periods for an exact IANA name or link, earliest first.
- `v2026c`: The rules from IANA release `2026c`.
- `v2026f`: The rules from IANA release `2026f`.
- `version`: The IANA release name.

## `Period`

```midnite
type Period = Period(start : Int, stop : Int, offset_seconds : Int)
# derives Eq
```

An interval during which a zone has a single UTC offset.

`start` and `stop` are Unix seconds. The offset applies at `start` but
not at `stop`. Add `offset_seconds` to UTC to get the local reading.
It is positive east of UTC.

**Example**

```midnite
Tzdb.periods("UTC", ~rules = Tzdb.v2026f)
  == Some([Tzdb.Period(start = -86_400, stop = 4_102_531_200, offset_seconds = 0)])
```

**Stable** · Since 0.1.0

## `Snapshot`

```midnite
type Snapshot
implement Eq for Snapshot
```

One release of the rules for local years 1970 through 2099.

A later release can revise past offsets as well as predictions of future
ones. Keep the version with the zone name to reproduce a conversion.

**Example**

```midnite
Tzdb.v2026c /= Tzdb.v2026f
```

**Stable** · Since 0.1.0

## `periods`

```midnite
fun periods(id : String, ~rules : Snapshot) : Option<List<Period>>
```

The offset periods for an exact IANA name or link, earliest first.

An unknown name gives `None`. Only offset changes start a new period.

The periods cover UTC from the start of `1969-12-31` to the start of
`2100-01-02`, exclusive. The extra day at each end keeps all possible
instants for local years 1970 through 2099. For calendar conversions
use `TimeZone.to_local` and `TimeZone.resolve` instead.

**Example**

```midnite
Tzdb.periods("US/Eastern", ~rules = Tzdb.v2026f)
  == Tzdb.periods("America/New_York", ~rules = Tzdb.v2026f)
Tzdb.periods("+05:45", ~rules = Tzdb.v2026f) == None
```

**Stable** · Since 0.1.0

## `v2026c`

```midnite
v2026c : Snapshot
```

The rules from IANA release `2026c`.

Under these rules Havana repeats an hour on November 1, 2026.

**Example**

```midnite
Tzdb.version(Tzdb.v2026c) == "2026c"
```

**Stable** · Since 0.1.0

## `v2026f`

```midnite
v2026f : Snapshot
```

The rules from IANA release `2026f`.

Unlike `Tzdb.v2026c`, these rules leave Havana's clocks unchanged
on November 1, 2026.

**Example**

```midnite
Tzdb.periods("America/Havana", ~rules = Tzdb.v2026f)
  /= Tzdb.periods("America/Havana", ~rules = Tzdb.v2026c)
```

**Stable** · Since 0.1.0

## `version`

```midnite
fun version(rules : Snapshot) : String
```

The IANA release name.

**Example**

```midnite
Tzdb.version(Tzdb.v2026f) == "2026f"
```

**Stable** · Since 0.1.0
