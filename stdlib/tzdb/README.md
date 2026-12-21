# Updating time zone rules

`Tzdb.nite.inc` is generated Midnite source, appended to `Tzdb.nite` when
Dune embeds the standard library. It contains the offset histories for the
IANA names and links, not abbreviations, leap seconds or a system default.
Only programs using the module get the tables. Histories are shared across
names and releases. A lookup constructs only the requested list.

## Reproduce the tables

Normal builds and tests need neither the archives nor the generator.
To regenerate, use Python 3.11 or newer, `zic` and `zdump` with `-i` support
(tested with tzcode 2022g). From the repository root:

```sh
work=$(mktemp -d)
for v in 2026c 2026f; do
  curl -fsSL "https://data.iana.org/time-zones/releases/tzdata$v.tar.gz" \
    -o "$work/tzdata$v.tar.gz"
done
python3 stdlib/tzdb/generate.py "$work" --cases "$work/cases.jsonl" > "$work/Tzdb.nite.inc"
cmp "$work/Tzdb.nite.inc" stdlib/Tzdb.nite.inc
```

The [IANA source data](https://www.iana.org/time-zones) are public domain.
The generator checks the archive digests, compiles the default data files
including `backward` in a temporary directory and asks `zdump` to expand
recurring rules through the end of the range. It checks both ends of every
period against Python's `zoneinfo` reading those same files. It also checks
that offsets fit the extra UTC day at either end and that at most two UTC
periods overlap after translation to local time.

## Check the compiled library

The optional `--cases` above also writes independent expectations from
Python `zoneinfo`. For each name, check both directions at the calendar
limits and around every transition, including the last nanosecond before
it. Try both possible folds of a local reading, discarding any that don't
project back. Run these checks against the built Midnite modules with:

```sh
just build
_build/install/default/bin/midnite build test/Library/TimeZoneTest.nite -o "$work/build/zones.mjs"
node stdlib/tzdb/verify.mjs "$work/build" < "$work/cases.jsonl"
```

## Add a release

Append its name and verified SHA-256 to `RELEASES` in `generate.py`. Add a
private `Release…` constructor, a documented `v…` value and a `version` case
in `stdlib/Tzdb.nite`. Keep existing names tied to their original archives.
Regenerate with all releases and copy the resulting file to
`stdlib/Tzdb.nite.inc`. Check a change from the release notes in
`test/Library/TimeZoneTest.nite`, update the public API tests and regenerate
the reference with `just test` and `dune promote` as usual.
