"""Regenerate Tzdb.nite.inc from the pinned IANA releases. See README.md."""

import argparse
from collections import Counter
from contextlib import nullcontext
from datetime import UTC, datetime
from hashlib import sha256
import io
import json
import os
from pathlib import Path
import subprocess
import tarfile
from tempfile import TemporaryDirectory
from zoneinfo import ZoneInfo


RELEASES = {
    "2026c": "e4a178a4477f3d0ea77cc31828ff72aa38feff8d61aa13e7e99e142e9d902be4",
    "2026f": "01b4a91cec5167ed48c11e8ab78f2048cead78ce94b0cafcad0ae8c5a3044d3d",
}
# IANA's default set, including links. Use Unix seconds, not leap seconds.
SOURCES = (
    "africa antarctica asia australasia europe northamerica southamerica "
    "etcetera factory backward"
).split()
DAY = 86_400
# Pad both ends of the local calendar by a day of UTC so that no possible
# match is lost at an edge. All offsets must be strictly smaller than a day.
START = -DAY
STOP = int(datetime(2100, 1, 1, tzinfo=UTC).timestamp()) + DAY


def compile_release(archive, version, dest):
    data = archive.read_bytes()
    if sha256(data).hexdigest() != RELEASES[version]:
        raise ValueError(f"unexpected checksum for {archive}")
    with tarfile.open(fileobj=io.BytesIO(data)) as tar:
        for source in SOURCES:
            (dest / source).write_bytes(tar.extractfile(source).read())
    subprocess.run(["zic", "-b", "fat", "-d", "zones", *SOURCES], cwd=dest, check=True)


def offset(text):
    digits = text[1:].ljust(6, "0")
    seconds = int(digits[:2]) * 3600 + int(digits[2:4]) * 60 + int(digits[4:])
    return -seconds if text[0] == "-" else seconds


def read_zones(root):
    # zdump expands recurring rules past the last explicit TZif transition.
    paths = sorted(p for p in root.rglob("*") if p.is_file())
    output = subprocess.check_output(
        ["zdump", "-i", "-c", "1969,2101", *paths],
        env={**os.environ, "LC_ALL": "C"}, text=True,
    )
    zones = {}
    for line in output.splitlines():
        if line.startswith("TZ="):
            path = Path(json.loads(line[3:]))
            changes = zones[path] = []
        elif line:
            date, time, delta, *_ = line.split("\t")
            seconds = offset(delta)
            # The printed local fields use the *new* offset.
            if date == "-":
                at = START
            else:
                local = datetime.fromisoformat(f"{date}T{time}").replace(tzinfo=UTC)
                at = int(local.timestamp()) - seconds
            if at <= START:
                changes[:] = [(START, seconds)]
            elif at < STOP and changes[-1][1] != seconds:
                changes.append((at, seconds))
    if not paths or sorted(zones) != paths:
        raise ValueError("zdump did not report every zone")
    return {str(p.relative_to(root)): changes for p, changes in zones.items()}


def spans(zone, changes):
    if not changes or changes[0][0] != START:
        raise ValueError(f"missing initial offset for {zone}")
    result = []
    edges = []
    for (start, seconds), (stop, _) in zip(changes, changes[1:] + [(STOP, 0)]):
        if start >= stop or abs(seconds) >= DAY:
            raise ValueError(f"unsupported interval in {zone}")
        for at in (start, stop - 1):
            expected = datetime.fromtimestamp(at, zone).utcoffset().total_seconds()
            if expected != seconds:
                raise ValueError(f"offset mismatch for {zone} at {at}")
        result.append((stop - start, seconds))
        edges.extend([(start + seconds, 1), (stop + seconds, -1)])
    # Verify TimeZone.Resolution can describe every local time. A period
    # ends *before* another starts at the same reading (half-open intervals).
    active = 0
    for _, change in sorted(edges):
        active += change
        if active > 2:
            raise ValueError(f"more than two instants for a local time in {zone}")
    return tuple(result)


def cases(zone, changes):
    # Check the last nanosecond before each boundary and the first one at it.
    last = 999_999_999
    utc = [(0, 0), (STOP - DAY - 1, last)]
    local = utc.copy()
    for (_, old), (at, new) in zip(changes, changes[1:]):
        utc.extend([(at - 1, last), (at, 0)])
        for edge in (at + old, at + new):
            local.extend([(edge - 1, last), (edge, 0)])
        local.append((at + (old + new) // 2, 123_456_789))

    def matches(second):
        # A naive time may map to two instants. A gap also gives answers
        # for both folds, but neither projects back to the requested time.
        reading = datetime.fromtimestamp(second, UTC).replace(tzinfo=None)
        hits = set()
        for fold in (0, 1):
            at = reading.replace(tzinfo=zone, fold=fold).astimezone(UTC)
            if at.astimezone(zone).replace(tzinfo=None) == reading:
                hits.add(int(at.timestamp()))
        return sorted(hits)

    return [
        [(s, ns, int(datetime.fromtimestamp(s, zone).utcoffset().total_seconds()))
         for s, ns in utc],
        [(s, ns, matches(s)) for s, ns in local if 0 <= s < STOP - DAY],
    ]


def history(name, values):
    # A small set of spans repeats each year. Bind each repeated pair once,
    # in a function so only a requested history allocates a list at runtime.
    print(f"\nfun {name}() : List<Span> =")
    counts = Counter(values)
    shared = {}
    for (length, seconds), count in counts.items():
        if count > 1:
            if not shared:
                print("  let")
            key = f"s{len(shared)}"
            shared[length, seconds] = key
            print(f"    {key} = Span({length}, {seconds})")
    if shared:
        print("  in")
    line = "  ["
    for length, seconds in values:
        item = shared.get((length, seconds), f"Span({length}, {seconds})")
        if len(line) + len(item) > 76:
            print(line)
            line = "  , "
        elif line != "  [":
            line += ", "
        line += item
    print(line + "]")


def generate(directory, vectors):
    histories = {}
    snapshots = {}
    for version in RELEASES:
        snapshots[version] = {}
        with TemporaryDirectory() as temp:
            root = Path(temp).resolve()
            compile_release(directory / f"tzdata{version}.tar.gz", version, root)
            zones = read_zones(root / "zones")
            for name, changes in sorted(zones.items()):
                with (root / "zones" / name).open("rb") as file:
                    zone = ZoneInfo.from_file(file, key=name)
                steps = spans(zone, changes)
                key = histories.setdefault(steps, f"history{len(histories)}")
                snapshots[version][name] = key
                if vectors:
                    row = [version, name, *cases(zone, changes)]
                    print(json.dumps(row, separators=(",", ":")), file=vectors)
    print("# Generated by stdlib/tzdb/generate.py from public-domain IANA data.")
    print("# Span(length in seconds, offset in seconds east of UTC).")
    for values, name in histories.items():
        history(name, values)
    print("\nfun spans(id : String, ~rules : Snapshot) : Option<List<Span>> =")
    print("  match id with")
    for name in sorted(set().union(*snapshots.values())):
        arms = {
            version: f"Some({rows[name]}())" if name in rows else "None"
            for version, rows in snapshots.items()
        }
        prefix = f"  | {json.dumps(name)} ->"
        if len(set(arms.values())) == 1:
            print(prefix, next(iter(arms.values())))
        else:
            print(prefix)
            print("      match rules with")
            for version, answer in arms.items():
                print(f"      | Release{version} -> {answer}")
            print("      end")
    print("  | _ -> None")
    print("  end")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archives", type=Path)
    parser.add_argument("--cases", type=Path, help="also write inputs for verify.mjs")
    args = parser.parse_args()
    with args.cases.open("w") if args.cases else nullcontext() as vectors:
        generate(args.archives, vectors)
