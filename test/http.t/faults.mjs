// Inject a host exception with the *same message* as an operator failure.
// Use the generated worker and the deterministic scheduler, without a port.
import assert from "node:assert/strict";
import { main } from "./out/Live.mjs";
import { run } from "./out/midnite/Cli.mjs";
import { Get, request } from "./out/midnite/Http.mjs";
import { None, Some } from "./out/midnite/Option.mjs";
import { Ok } from "./out/midnite/Result.mjs";
import { simulate } from "./out/midnite/Task.mjs";
import { Unit } from "./out/midnite/Unit.mjs";

const empty = { $: "[]" };
const one = item => ({ $: "::", $0: item, $1: empty });
const io = start => ({ $wait: "io", start });

for (const [route, message] of [
  ["env", "integer overflow"],
  ["fail", "division by zero; during cleanup: integer overflow"],
  ["nested", "job 1: integer overflow; job 2: division by zero"],
]) {
  const events = [];
  let resume;
  function fault() { throw new Error("integer overflow"); }
  function unexpected() { assert.fail("a host failure isn't an HTTP response"); }
  function prepare(_, listener, slot) {
    const start = () => io(() => () => {
      events.push("abort");
      // In /nested the child is cleaning up after division by zero when
      // the sibling's cleanup hits the host fault. The latter must close
      // even groups outside the request *before* the first cleanup joins.
      resume?.(Ok(Some("go")));
      return true;
    });
    const offers = [Some(request(Get, one(route)))];
    const worker = slot(
      () => offers.pop() ?? None, () => true, () => io(() => () => true),
      unexpected, unexpected, () => { events.push("release"); return Unit; },
    );
    return listener(start, one(worker), () => { events.push("close"); return Unit; });
  }
  const groups = {
    "Http.Server.Listen": [prepare],
    "Cli.Arguments": [() => empty],
    "Env.Read": [fault],
    "Console.Write": [text => text === "cleaning child" ? Ok(Unit)
      : io(done => done(undefined, new Error("integer overflow")))],
    "Console.Read": [() => io(done => { resume = done; })],
  };
  assert.throws(() => simulate(parent => run(main, { groups, parent })), { message });
  assert.deepEqual(events, ["abort", "release", "close"]);
}
