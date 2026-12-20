// Check the compiled library against generate.py --cases. No JS calendar.
import assert from 'node:assert/strict';
import { resolve } from 'node:path';
import { createInterface } from 'node:readline';
import { pathToFileURL } from 'node:url';

const load = name => import(pathToFileURL(resolve(process.argv[2], 'midnite', name + '.mjs')));
const [Date, Time, Timestamp, TimeZone, Tzdb] = await Promise.all(
  ['Date', 'Time', 'Timestamp', 'TimeZone', 'Tzdb'].map(load)
);
const billion = 1_000_000_000n;
const ticks = (seconds, fraction) => BigInt(seconds) * billion + BigInt(fraction);
const count = (date, time) => Date.to_epoch_day(date) * 86400n * billion + Time.to_nanoseconds(time);

function ok(result) {
  assert.equal(result.$, 'Ok', result.$0.$);
  return result.$0;
}

function fields(second, fraction) {
  const day = Math.floor(second / 86400);
  return [ok(Date.from_epoch_day(BigInt(day))), ok(Time.from_nanoseconds(ticks(second - day * 86400, fraction)))];
}

let total = 0;
for await (const line of createInterface({ input: process.stdin })) {
  const [version, name, utc, local] = JSON.parse(line);
  const zone = ok(TimeZone.lookup(name, Tzdb['v' + version]));
  assert.equal(TimeZone.name(zone), name);
  assert.equal(TimeZone.version(zone), version);
  for (const [second, fraction, offset] of utc) {
    const at = Timestamp.from_utc(...fields(second, fraction));
    const reading = ok(TimeZone.to_local(at, zone));
    const where = `${version} ${name} UTC ${second}`;
    assert.equal(reading.$2, BigInt(offset), where);
    assert.equal(count(reading.$0, reading.$1), ticks(second + offset, fraction), where);
    total++;
  }
  for (const [second, fraction, hits] of local) {
    const answer = ok(TimeZone.resolve(...fields(second, fraction), zone));
    const where = `${version} ${name} local ${second}`;
    assert.equal(answer.$, ['Gap', 'Unique', 'Ambiguous'][hits.length], where);
    for (const [index, expected] of hits.entries()) {
      const at = answer['$' + index];
      assert.equal(count(Timestamp.date_utc(at), Timestamp.time_utc(at)), ticks(expected, fraction), where);
    }
    total++;
  }
}
assert.ok(total > 0, 'no time zone cases');
console.log(`${total} time zone conversions matched zoneinfo`);
