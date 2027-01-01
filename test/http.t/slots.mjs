import assert from "node:assert/strict";
import { serving } from "../../lib/backend/javascript/serving.mjs";
import { http1 } from "../../lib/backend/javascript/http1.mjs";

// A controlled transport: stopping admission, releasing a write and
// acknowledging listener closure are deliberately three different events.
function driver() {
  const service = serving(10000);
  const events = [];
  let give, fail, joined;
  const cancel = service.start((offer, error) => {
    give = offer;
    fail = error;
    return {
      stop(force) { events.push(force ? "abort" : "drain"); },
      closed(done) { joined = done; },
    };
  }, reason => events.push(reason ?? "stopped"));
  return { service, give, fail, cancel, events, acknowledge: () => joined() };
}

function exchange() {
  let lost, released, alive = true;
  const sent = [];
  return {
    sent,
    active: () => alive,
    abandoned(wake) { lost = wake; return () => { lost = undefined; return true; }; },
    drop() { alive = false; lost?.(); },
    send(value) { sent.push(value); },
    release(done) { assert.equal(released, undefined); released = done; },
    acknowledge() { released(); },
  };
}

{
  const { service, give, events, acknowledge } = driver();
  const a = service.slot(), b = service.slot();
  const waiting = b.next(assert.fail);
  assert.equal(waiting(), true);
  const first = exchange(), second = exchange();
  const next = () => a.next(value => events.push(value));
  next();
  assert.ok(give("one", first));
  assert.ok(!give("no room", second));
  first.drop(); // assigned but not yet dispatched
  assert.ok(!a.active());
  a.send("late");
  assert.deepEqual(first.sent, []);
  a.release(next);
  assert.ok(!give("still no room", second));
  first.acknowledge();
  assert.ok(give("two", second));
  const withdraw = a.abandoned(assert.fail);
  first.drop(); // stale notification on a reused slot
  assert.ok(a.active());
  a.send("ok");
  withdraw();
  assert.deepEqual(second.sent, ["ok"]);
  a.release(() => events.push("released"));
  b.next(value => events.push(value ?? "idle"));
  service.drain();
  service.drain();
  assert.ok(!give("after stop", exchange()));
  assert.deepEqual(events, ["one", "two", "idle", "drain"]);
  second.acknowledge();
  service.close(() => events.push("joined"));
  assert.deepEqual(events.slice(-2), ["stopped", "released"]);
  acknowledge();
  assert.equal(events.at(-1), "joined");
}

{
  const { service, give, cancel, events } = driver();
  const slot = service.slot(), io = exchange();
  slot.next(() => {});
  give("pending", io);
  assert.equal(cancel(), true);
  // The gate is closed even before the transport reports the loss.
  assert.ok(!slot.active());
  slot.send("cancelled");
  assert.deepEqual(io.sent, []);
  assert.deepEqual(events, ["abort"]);
  slot.release(() => {});
  assert.ok(!give("still cleaning", exchange()));
  io.acknowledge();
  assert.deepEqual(events, ["abort"]); // not a normal stop result
  assert.ok(!give("after cleanup", exchange()));
}

{
  const { service, give, fail, events } = driver();
  const slot = service.slot();
  for (let i = 0; i < 10000; i++) {
    const io = exchange();
    slot.next(value => assert.equal(value, i));
    assert.ok(give(i, io));
    slot.release(() => {});
    io.acknowledge();
  }
  fail("listener failed");
  assert.deepEqual(events, ["abort", "listener failed"]);
  assert.ok(!give("late", exchange()));
}

// Revoke while the host still has a pending bind. Even a late listening
// callback must close it, without announcing readiness or orphaning it.
for (let i = 0; i < 20; i++) {
  const listener = http1("127.0.0.1:0", { connections: 1 }, assert.fail,
    assert.fail, assert.fail, assert.fail, assert.fail);
  listener.stop(true);
  await new Promise(resolve => listener.closed(resolve));
}
