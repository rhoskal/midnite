# Dates and timestamps

**Design study.** For the APIs, see [`Date`](library/Date.md),
[`Time`](library/Time.md), [`Timestamp`](library/Timestamp.md),
[`TimeZone`](library/TimeZone.md) and [`Tzdb`](library/Tzdb.md). The
[language reference](language.md#dates-and-timestamps) also covers
[the wall clock](language.md#arguments-environment-and-time) and
[waiting](language.md#waiting-and-cancellation).

The trials used ordinary Midnite modules. None needs a primitive type, new
syntax, a new effect or a JavaScript calendar. Adding even one module
[reserves its name and path prefix](language.md#names-in-scope-without-an-import),
so there's a cost to naming types we don't yet need.

## Which question is the program answering?

- **When is the invoice due?** `2026-01-01` is a `Date`. Turning it into
  midnight UTC makes it December 31 for a reader in New York.
- **When does the shop open?** `09:30` is a `Time` of day, not nine and a
  half hours to wait. A form can collect a date and a time independently.
  `type Appointment = Appointment(date : Date, time : Time)` can hold
  these fields even before we know where the appointment is.
- **When did the payment arrive?** `2026-01-01T00:30:00+01:00` and
  `2025-12-31T23:30:00Z` are the **same** `Timestamp`. Group them by UTC
  date and both belong to December. Group by the dates on the receipts and
  one belongs to January. Keep those dates separately if they matter.

This is why there is no single `DateTime` with an optional zone. A local
appointment isn't a timestamp missing a default.
[Dhall](https://github.com/dhall-lang/dhall-lang/blob/v23.1.0/standard/dhall.abnf#L536-L582)
reads combined literals as records; its `TimeZone` is a numeric offset.
[Temporal](https://tc39.es/proposal-temporal/docs/timezone.html) distinguishes
local from exact time. Add a shared `LocalDateTime` if programs need common
operations on the pair, not just somewhere to put two fields.

## A first module

```midnite
import Date

fun next_day(text) =
  let
    Ok(date) <- Date.parse(text)
    Ok(next) <- Date.add_days(date, ~count = 1)
  in
  Ok(Date.to_string(next))

main = next_day("2000-02-28")
```

This printed `Ok("2000-02-29")`. The inferred result type was
`Result<String, Date.Error>`. Sharing the error type lets `<-` pass on
both invalid input and a step past the last day. In contrast, the appointment
form needed `Result.map_error` to tell `Date.Error` from `Time.Error` in
one `let`. Put parsing in `Date`, not `String.to_date`: `Date` already
imports `String`, so that would be a cycle.

- Use Gregorian rules throughout, including before their adoption. The day
  after `1582-10-04` is `1582-10-05`. Take years **1 through 9999**: a
  deliberately small common range for forms and interchange, not a limit of
  the arithmetic. Exclude year zero and expanded years.
- Read and write exactly `YYYY-MM-DD` with ASCII digits. Parsing and
  `Date.from_parts(~year = 2024, ~month = 2, ~day = 29)` share checks.
  Distinguish bad spelling, year, month and day. `next_day("1900-02-29")`
  gave `Err(Date.InvalidDay)`, not a date in March.
- Hide the constructor. A signed day number relative to `1970-01-01` ranges
  from `-719_162` to `2_932_896`. `Date.from_epoch_day` checks that range;
  `Date.to_epoch_day` is total. `Date.days_since(a, ~start = b)` gives
  `a`'s number minus `b`'s. Check a shift against `first - day` and
  `last - day` **before** adding it. Shifting by either `Int` extreme must
  give `Err(Date.OutOfRange)`, just like `next_day("9999-12-31")`.
- Leave month arithmetic out. Clamping to the last valid day takes January
  31, 2024 to February 29 and then March 29. Adding two months at once
  gives March 31. A billing schedule needs to specify which it means.

A literal would buy something real: a checked constant without a `Result`.
But `main = 2026-05-27` already prints `1994`. Don't reinterpret subtraction
or give `Date.parse` a different type for constants. Revisit an explicit
literal like Elixir's `~D[...]` if handling known dates repeatedly is painful.
It would need to agree with the library on invalid dates and with `match`
on patterns, including when the constructor is hidden.

## From local fields to a timestamp

`Time` numbers wall-clock readings in nanoseconds from `00:00` (0) to
`23:59:59.999999999` (86,399,999,999,999). It doesn't measure elapsed time
since local midnight. `Timestamp` holds a validated **UTC** `Date` and
`Time`, using the Unix convention of 86,400 seconds per day and no distinct
leap second. `Timestamp.from_utc(~date, ~time)` explicitly interprets the
fields as UTC; `Timestamp.date_utc` and `Timestamp.time_utc` undo it. None
reads a clock.

The trial used a subset of
[RFC 3339](https://www.rfc-editor.org/rfc/rfc3339#section-5.6) for timestamps
rather than promising to read ISO 8601 in general:

- `Time.parse` accepts `hh:mm` or `hh:mm:ss` with an optional fraction on
  the seconds. `Timestamp.parse` requires the date, uppercase `T`, time
  **with seconds**, then `Z` or `±hh:mm`. Hours are 00–23, minutes and
  seconds 00–59. Reject missing offsets, `24:00`, `:60` and trailing input.
- A fraction is a point and 1–9 digits. Right-pad with zeros, never round.
  Subtract the signed offset and carry across midnight. Check the UTC date
  too: `0001-01-01T00:00:00+00:01` gives `Err(Timestamp.OutOfRange)`.
  With `-00:00` the instant is known but the local offset is unknown
  ([RFC 9557 §2](https://www.rfc-editor.org/rfc/rfc9557#section-2)).
- Keep neither offset nor digit count in the value. Neither is part of
  the instant. `Timestamp.to_string` writes UTC with
  nine fractional digits and `Z`. Parsing that text gives the original
  value; formatting arbitrary input needn't give the original text.

**Why split the value?** One signed 64-bit count of Unix nanoseconds reaches
only from 1677 to 2262. Microseconds would fit the full calendar range,
but merge `.000000001` and `.000000002` or require rejecting them. Splitting
at midnight kept both distinct with ordinary checked `Int` arithmetic.
`Timestamp.to_unix_milliseconds` gave `Err(Timestamp.InexactMilliseconds)`
for either value. Storage precision says nothing about clock accuracy.

## Equality is easier than ordering

In the first trial hiding the constructors preserved structural `==` and
`List.contains?`. The only way to order dates was to call `Date.before?`
or compare a key, as in `List.sort_by(dates, Date.to_epoch_day)`.
`List.sort_by(events, Timestamp.to_string)` worked because the output has
one offset and one width. Even in UTC, sorting the input text put
`00:00:00.01Z` **before** `00:00:00Z`.

`Map.empty()` checked as `Map<Date, Int>`, but `Map.insert` rejected the
key. `Set.from_list`, `List.sort` and `<` also rejected dates. A `match`
can't help because the constructor is private. A report used
`Date.to_string` keys, at the cost of admitting any `String`.

Just relaxing the checker didn't work: calling the original generated
JavaScript `List.sort` directly on wrapped days `[-1, 0, 1]` produced
`[1, 0, -1]`. That call deliberately violated `Comparable`; the primitive
comparison knew no order for those objects.

The [constraint experiment](decisions.md#extending-constraints) keeps the
representation private. Each calendar module supplies a comparison, as in
`implement Comparable for Date = compare`. With [explicit opaque
equality](language.md#giving-an-opaque-type-equality), each also supplies
`Eq` for the same day, clock reading or instant. `List.sort` and `Map` use
the chronological order. `Timestamp` asks `Order.compare` about the dates,
then about the times if the dates tie. Each `before?` just uses `<`.
Ordering by **just** the date is still useful for a report:
`List.sort_by(events, Timestamp.date_utc)` puts days in order and preserves
input order within each day.

## Turning a clock reading into a timestamp

```midnite
import Clock
import Timestamp

fun expired?(deadline, ~at) = deadline <= at

fun due(deadlines) =
  let Ok(at) <- Timestamp.from_unix_milliseconds(Clock.now()) in
  Ok(List.filter(deadlines, fn (d) -> expired?(d, ~at)))

main =
  let Ok(epoch) <- Timestamp.from_unix_milliseconds(0) in
  handle due([epoch, epoch]) with | Clock.now() -> -1 end
```

`expired?` is pure. `due` needs `Clock.Read` and reads **once**. This gave
`Ok([])`. With a handler returning −1 then 0 the snapshot still gave `Ok([])`.
A separate read per deadline gave `False` then `True` for identical deadlines.

A handler of [`Clock.now`](../stdlib/Clock.nite) can return **any** `Int`.
Only `-62_135_596_800_000` through `253_402_300_799_999` milliseconds fit
this calendar. A second trial accepted every reading by storing milliseconds
and a sub-millisecond remainder. Then both formatting and getting the UTC
date could fail, so even a report of parsed payments had to handle errors.
Prefer `Err(Timestamp.OutOfRange)` at conversion and total projections
thereafter. Keep `Clock.now()` returning Unix milliseconds. In a copy of
`Clock.Read`, adding `timestamp` as a second operation broke a handler of
`now` alone. An ordinary function using `Clock.now` worked with the original
handler.

Split `ms` using `ms div 86_400_000` and `ms mod 86_400_000` **before**
scaling. At −1 these give day −1 and millisecond 86,399,999. Reconstructing
the remainder as `ms - day * 86_400_000` actually overflowed at the smallest
`Int` before a range error could be returned.

## Waiting and measuring elapsed time

This one runs **today**, without waiting:

```midnite
import Clock
import Task

fun wait() = Task.sleep(~milliseconds = Clock.now())

main =
  handle wait() with requested = 0
  | Clock.now() -> Pair(1_700_000_000_000, requested)
  | Task.sleep(ms) -> Pair(Unit, ms)
  end
```

It printed `Pair(Unit, 1700000000000)`. The label says which unit the wait
uses, but it can't distinguish a duration from an instant. A `Duration`
parameter rejected the mistake. An extra helper alone won't prevent it at
the existing operation. Keep the `Int` in [`Task`](../stdlib/Task.nite)
until designing that migration:

- An `Int` of milliseconds covers the
  [existing delays](../test/cli.t/tasks/limits.nite). Multiplying arbitrary
  seconds by 1000 can overflow. A finer unit loses range. Rounding a positive
  fraction down to zero can prevent a job from starting: `Task.simulate`
  gave `None` for a zero timeout on a job returning `123` and `Some(123)`
  at one millisecond.
- A wall clock can go backwards. The runner uses a monotonic timer for
  delays, and simulation advances its own timers. A fixed `Clock.now()`
  returned 42 both before and after a simulated 1000 ms wait. As in
  [Rust's `std::time`](https://doc.rust-lang.org/std/time/), keep wall
  readings separate from measurements of elapsed time. Elixir's
  [`:native`](https://hexdocs.pm/elixir/System.html#convert_time_unit/3) is
  a runtime-specific unit, not a unit for exchanging timestamps.

## Where a numeric offset stops working

An offset suffices to interpret one reading. It doesn't say which offset
applies tomorrow. For each local date below, project every UTC minute of
that date and its two neighbours into the named zone. Count matches rather
than asking a local constructor to choose one. Node 24.22.3 with tzdata
2026a gave these results via `Intl.DateTimeFormat`:

| Zone and local reading | Matching UTC instants | UTC minutes mapping to that date |
|---|---|---:|
| `Asia/Kathmandu` 2025-07-01 00:05 | June 30 at 18:20Z | 1440 |
| `America/New_York` 2025-03-09 02:30 | None | 1380 |
| `America/New_York` 2025-11-02 01:30 | 05:30Z and 06:30Z | 1500 |
| `Australia/Lord_Howe` 2025-04-06 01:45 | April 5 at 14:45Z and 15:15Z | 1470 |
| `Pacific/Apia` 2011-12-30 12:00 | None | 0 |

In New York, 24 hours after noon on March 8, 2025 was 13:00, not noon.
Keep the date, time and zone for a recurring appointment. Resolving the
next date is different from adding 24 hours to an instant. Like
[Elixir](https://hexdocs.pm/elixir/DateTime.html#from_naive/3),
[`TimeZone.resolve`](library/TimeZone.md#resolve) reports a gap or the
possible instants separately from an unknown zone. It never picks an
occurrence or moves the appointment out of a gap.

**Why make the caller choose a release?** A name alone doesn't freeze
[the rules](https://data.iana.org/time-zones/tzdb/theory.html#accuracy).
In `America/Havana`, the local reading `2026-11-01 00:30` has **two**
answers under `Tzdb.v2026c` (04:30Z and 05:30Z) but **one** under
`Tzdb.v2026f` (04:30Z). Even the number of choices a form should show
can change. Obtaining the system zone or host rules would be an effect.
Looking up a name in an [explicit snapshot](../stdlib/tzdb/README.md)
and converting with it are pure.

**Why seconds?** In 1970 `Africa/Monrovia` was 2,670 seconds behind UTC.
An offset in whole minutes can't represent that. Split the local fields
into whole seconds `s` from the epoch and a nanosecond fraction. For each
distinct offset `o` in the zone, try `s - o`. It's a match exactly when
that instant's offset is `o`. Trying larger offsets first gives chronological
order. Restore the fraction unchanged: every transition in these tables
falls on a whole second.

**Why pad the range?** Midnight on January 1, 1970 in Tokyo was still
December 31, 1969 in UTC. Truncating both calendars at the same boundary
would turn that reading into a gap. Store a day of extra UTC rules at each
end of the local years 1970–2099 and check that every offset is smaller
than a day in magnitude. An unsupported local year is a range error, not
evidence that a reading never occurred.

## Checking the arithmetic

The [date](../test/Library/DateTest.nite) and [time](../test/Library/TimeTest.nite)
suites check known answers, every whole second of a day and generated inputs.
Run `just run test --exact Library.TimeTest.fuzz_fraction_widths` to replay a
fixed mix of valid and invalid fractions. The [timestamp suite](../test/Library/TimestampTest.nite)
checks every minute offset at the epoch. The [named zone suite](../test/Library/TimeZoneTest.nite)
checks both projections and the full list of possible instants. `just test`
repeats these last two suites under different host time zones.

For a wider check, a Node driver called the built functions with these
independent expectations, not just round trips:

- For every `i` from 1 through 3,652,059, Python's
  `date.fromordinal(i).isoformat()` matched formatting epoch day `i - 719163`.
  Parsing recovered that day, and shifts by ±1 agreed wherever defined.
  The Midnite trial used
  [March-based Gregorian eras](https://howardhinnant.github.io/date_algorithms.html#days_from_civil).
- Test all 86,400 whole times of day. For timestamps, use midnight on
  `0001-01-01`, `1900-03-01`, `1970-01-01`; 23:59:59 on `0099-12-31`,
  `1969-12-31`, `9999-12-31`; `2000-02-29T12:34:56` and `2026-01-01T00:30:00`.
  Cross each with no fraction, `.1`, `.001`, `.123456`, `.000000001`,
  `.999999999` and all 2,881 suffixes (`Z`, both signs of every minute).
  Subtract the offset with Python `datetime`, carrying the fractional digits
  separately. All 138,288 cases matched, including 17,268 out-of-range
  results, with `TZ` set to each of `UTC`, `America/New_York`,
  `Asia/Kathmandu` and `Pacific/Apia`.
- For both snapshots, check all 598 names and links at the calendar limits
  and on either side of offset changes. For the inverse, test both local
  edges of each jump and a reading inside it. With Python `zoneinfo`, try
  both `fold` values, keeping only instants that project back to the given
  reading. The [757,074 projection and resolution cases](../stdlib/tzdb/README.md#check-the-compiled-library)
  agreed under the same four host zones, including the last nanosecond
  before a transition.
- Keep the host out of parsing. On the same Node version `new Date("2025-02-29")`
  rolled into March and `Date.UTC(99, 0, 1)` chose 1999. An offsetless
  `2026-05-27T00:00:00` meant 00:00Z in UTC and 04:00Z in New York.
