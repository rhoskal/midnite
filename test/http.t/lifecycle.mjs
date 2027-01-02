import assert from "node:assert/strict";
import { existsSync, mkdtempSync, readFileSync, rmSync, unlinkSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { failedRequest, get, grant, head, peer, post, response, run, send, server, withPort } from "./client.mjs";

const live = "test/Live.nite";
const hold = (port, id) => peer(port, head("GET", `/hold/${id}`));

// The type requires Listen but no listener owns the shutdown yet. Cancel
// the action, including its sleep, without starting the server afterwards.
await run(live, [grant, "--", "startup"], async ({ expect, stop }) => {
  await expect("sleeping");
  stop();
  await expect("stopped");
});

// An active server returns normally on TERM. Its enclosing Task.race
// cancels and joins the other job before the command continues.
await server(live, ["background"], async (_, { expect, stop }) => {
  await expect("sleeping");
  stop();
  await expect("stopped");
  await expect("joined");
});

// Kill only the grant holder. The runner must notice EOF, cancel the
// root and release the port. SIGKILL prevents the command cleaning its files.
const scratch = mkdtempSync(join(tmpdir(), "midnite-parent-"));
try {
  await server(live, ["background"], async (port, { expect, stop }) => {
    await expect("sleeping");
    assert.equal((await get(port, "/env")).status, 200);
    stop("SIGKILL");
    await expect("stopped");
  }, { status: null, signal: "SIGKILL", env: { TMPDIR: scratch } });
} finally {
  rmSync(scratch, { recursive: true, force: true });
}

await server(live, [], async (port, { expect, resume, stop }) => {
  assert.equal((await get(port, "/env")).body, "denied");
  // Extra input after commit is not a disconnect. Witness the claim on a
  // second connection before letting the first request send its reply.
  const claim = JSON.stringify({ seat: "A3", name: "Ada" });
  const extra = await peer(port, post(claim, "/after/reservations"));
  await expect("after");
  extra.socket.write("\r\n");
  assert.equal((await get(port, "/reservations/A3")).body, claim);
  resume();
  await expect("released after");
  const created = response(await extra.read());
  assert.equal(created.status, 201);
  assert.equal(created.body, claim);
  // Gates are in a forwarding handler either side of the *real* claim.
  // A reset, unlike a read-side FIN, unambiguously loses the response.
  for (const [cut, seat, status] of [["before", "A1", 201], ["after", "A2", 409]]) {
    const body = name => JSON.stringify({ seat, name });
    const pending = await peer(port, post(body("Ada"), `/${cut}/reservations`));
    await expect(cut);
    const lookup = `/reservations/${seat}`;
    assert.equal((await get(port, lookup)).status, cut === "before" ? 404 : 200);
    pending.socket.resetAndDestroy();
    await expect("released " + cut);
    assert.equal(await pending.read(), "");
    assert.equal((await send(port, post(body("Bea")))).status, status);
    assert.equal((await get(port, lookup)).body, body(status === 201 ? "Bea" : "Ada"));
  }
  const first = await hold(port, "one");
  await expect("waiting one");
  // Same price, same overflow. Only the unchecked request gets a 500
  // and a diagnostic. Neither loses the peer or the slot.
  const price = "100000000000000000000";
  const overflow = await get(port, "/price/" + price);
  assert.equal(overflow.status, 422);
  assert.equal(overflow.body, "overflow");
  assert.equal((await get(port, "/price/1.0e-19")).status, 400);
  assert.equal((await get(port, "/price/19.99")).body, "59.97");
  failedRequest(await get(port, "/unchecked/" + price));
  assert.equal((await get(port, "/unchecked/19.99")).body, "59.97");
  const second = await hold(port, "two");
  await expect("waiting two");
  assert.equal((await get(port, "/env")).status, 503);
  resume();
  await expect("released one");
  assert.equal(response(await first.read()).body, "one");
  assert.equal((await get(port, "/env")).status, 200);
  resume();
  await expect("released two");
  assert.equal(response(await second.read()).body, "two");
  stop();
  await expect("joined");
}, { error: "HTTP request failed: decimal overflow at test/Live.nite:165:48" });

// Timeout sends a fixed answer but the *job* retains the only slot while
// its cleanup is suspended. An ungranted file write remains denied.
await server(live, ["timeout"], async (port, { expect, resume, stop }) => {
  const waiting = await peer(port, head("GET", "/blocked"));
  await expect("active");
  assert.equal(response(await waiting.read()).status, 503);
  await expect("cleaning");
  assert.equal((await get(port, "/env")).status, 503);
  resume();
  await expect("denied");
  assert.equal((await get(port, "/env")).body, "granted");
  stop();
  await expect("joined");
}, {}, ["--allow-env=MIDNITE_LISTEN_TEST"]);

// Whole-group TERM can also be forwarded by the command. Abandon the
// partial upload, finish the admitted request and don't reopen on return.
await server(live, ["restart"], async (port, { expect, resume, group }) => {
  const active = await hold(port, "drain");
  await expect("waiting drain");
  const idle = await peer(port, head("POST", "/", "Expect: 100-continue\r\nContent-Length: 10\r\n"));
  await idle.continued();
  group("SIGTERM");
  assert.equal(await idle.read(), "");
  await assert.rejects(get(port, "/"), { code: "ECONNREFUSED" });
  resume();
  await expect("released drain");
  assert.equal(response(await active.read()).body, "drain");
  await expect("joined");
});

await server(live, ["grace"], async (port, { expect, stop }) => {
  const client = await hold(port, "grace");
  await expect("waiting grace");
  stop();
  assert.equal(await client.read(), "");
  await expect("released grace");
}, { status: 1, error: "HTTP server ran out of time to finish active requests" });

// Losing an enclosing Task.race, a terminal interrupt and a forced stop.
// The admission gate must close *before* cleanup tries to read from stdin.
for (const mode of ["race", "interrupt", "draining", "force"]) {
  const race = mode === "race";
  assert.equal(existsSync("cleanup"), false);
  await server(live, [mode], async (port, { expect, resume, group, stop }) => {
    if (race) await expect("cancel gate");
    const client = await peer(port, head("GET", "/blocked"));
    await expect("active");
    if (mode === "draining") {
      const upload = await peer(port, head("POST", "/", "Content-Length: 2\r\nExpect: 100-continue\r\n"));
      await upload.continued();
      stop();
      assert.equal(await upload.read(), "");
    }
    if (race) resume();
    else if (mode === "force") group("SIGINT");
    else stop("SIGINT");
    await expect("cleaning");
    assert.equal(await client.read(), "");
    await assert.rejects(get(port, "/"), { code: "ECONNREFUSED" });
    if (mode === "force") return stop("SIGINT");
    resume();
    await expect("saved");
    if (race) await expect("joined");
  }, {status: race ? 0 : 130}, ["--allow-write=cleanup"]);
  if (mode === "force") {
    assert.equal(existsSync("cleanup"), false);
  } else {
    assert.equal(readFileSync("cleanup", "utf8"), "released");
    unlinkSync("cleanup");
  }
}

// Stop the failed request's jobs, not a peer. Both the shared reservation
// and its receipt on disk survive a later failure in the forwarding handler.
await server(live, [], async (port, { expect, resume, stop, err }) => {
  const slow = await hold(port, "peer");
  await expect("waiting peer");
  // Closing a full map stops admission and joins 31 failing cleanups.
  // Their diagnostics share a single bounded line.
  failedRequest(await get(port, "/many"));
  const line = await err();
  assert.match(line, /^HTTP request failed: job \d+: mod by zero at .*; .*\.\.\.$/);
  assert.ok(line.length <= "HTTP request failed: ".length + 512);
  failedRequest(await get(port, "/fail"));
  await expect("failed");
  const claim = JSON.stringify({ seat: "A1", name: "Ada" });
  failedRequest(await send(port, post(claim, "/fail/reservations")));
  await expect("released fail");
  assert.equal(readFileSync("receipt", "utf8"), "reserved");
  unlinkSync("receipt");
  assert.equal((await get(port, "/reservations/A1")).body, claim);
  resume();
  await expect("released peer");
  assert.equal(response(await slow.read()).body, "peer");

  // The inner panic cancels the outer sibling before the child's cleanup
  // finishes. The sibling also fails. Neither failure can reply early.
  const nested = await peer(port, head("GET", "/nested"));
  await expect("cleaning child");
  await expect("released sibling");
  assert.equal((await get(port, "/env")).status, 200);
  assert.equal(nested.socket.bytesRead, 0);
  resume();
  failedRequest(response(await nested.read()));

  // A failing cleanup replaces a normal answer or joins an earlier panic.
  // Even on a graceful drain the server must wait and report both failures.
  for (const path of ["/cleanup", "/both"]) {
    const client = await peer(port, head("GET", path));
    await expect("cleaning");
    if (path === "/both") {
      const idle = await peer(port, head("POST", "/", "Content-Length: 2\r\nExpect: 100-continue\r\n"));
      await idle.continued();
      stop();
      assert.equal(await idle.read(), "");
    }
    resume();
    failedRequest(response(await client.read()));
  }
  await expect("joined");
}, { error: [
  "HTTP request failed: division by zero at test/Live.nite:159:44",
  "HTTP request failed: mod by zero at test/Live.nite:49:62",
  "HTTP request failed: job 1: mod by zero at test/Live.nite:101:32; job 2: division by zero at test/Live.nite:107:34",
  "HTTP request failed: mod by zero at test/Live.nite:144:24",
  "HTTP request failed: division by zero at test/Live.nite:155:52; during cleanup: mod by zero at test/Live.nite:144:24",
].join("\n") }, ["--allow-write=receipt"]);

// Cancellation isn't a panic. A panic in protected cleanup is still
// reported, but can't replace a deadline response or revive a lost peer.
for (const timeout of [false, true]) {
  await server(live, timeout ? ["timeout"] : [], async (port, { expect, resume, stop }) => {
    const client = await peer(port, head("GET", "/lost"));
    await expect("waiting lost");
    if (timeout) assert.equal(response(await client.read()).status, 503);
    else client.socket.resetAndDestroy();
    await expect("released lost");
    await expect("cleaning");
    if (timeout) assert.equal((await get(port, "/env")).status, 503);
    else assert.equal(await client.read(), "");
    resume();
    stop();
    await expect("joined");
  }, { error: "HTTP request failed: mod by zero at test/Live.nite:144:24" });
}

// A panic in a job alongside serve still stops the whole command.
await server(live, ["outside"], async (port, { expect, resume }) => {
  await expect("cancel gate");
  const slow = await hold(port, "peer");
  await expect("waiting peer");
  resume();
  assert.equal(await slow.read(), "");
  await expect("released peer");
}, { status: 123, error: "runtime error: division by zero at test/Live.nite:208:44\nmidnite: the program exited with code 1" });

// Cancel with authorization in flight. No late bind or readiness message.
await run("test/Starts.nite", [grant, "--", "cancel"], () => {});

const ports = [];
await run("test/Starts.nite", [grant, "--", "many"], async ({ ready, expect, stop }) => {
  for (let i = 0; i < 4; i++) ports.push(await ready());
  await expect("limit");
  assert.equal(new Set(ports).size, 4);
  for (const port of ports) assert.equal((await get(port, "/")).body, "yes");
  stop();
});
for (const port of ports) await withPort(() => {}, port);
