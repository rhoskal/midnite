import assert from "node:assert/strict";
import {
  copyFileSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, renameSync, rmSync, writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

const root = mkdtempSync(join(tmpdir(), "midnite compiler "));
const directory = join(root, "stdlib");
const uri = file => pathToFileURL(join(directory, file)).href;
const read = file => readFileSync(join(directory, file), "utf8");
const capabilities = { textDocument: { publishDiagnostics: { versionSupport: true } } };
const rootUri = pathToFileURL(root).href;
const initializationOptions = { standardLibrarySources: "stdlib" };

try {
  mkdirSync(directory);
  for (const file of readdirSync("../../stdlib")) {
    if (/\.nite(\.inc)?$/.test(file)) copyFileSync(join("../../stdlib", file), join(directory, file));
  }
  const list = uri("List.nite"), decode = uri("Json.Decode.nite");
  const lists = read("List.nite"), decoders = read("Json.Decode.nite");
  const reserved = /`List` is the name of a standard module/;

  // An entire checkout and a workspace root still don't opt the client in.
  await session(async ({ request, notify, publication }) => {
    for (const [standardLibrarySources, rootUri, reason] of [
      [true, null, /directory path/],
      ["stdlib", null, /absolute path/],
      ["../stdlib", pathToFileURL(directory).href, /must not contain/],
      [root, null, /missing .*\.nite/],
    ]) {
      const reply = await request(-1, "initialize", {
        capabilities, rootUri, initializationOptions: { standardLibrarySources },
      });
      assert.equal(reply.error.code, -32602);
      assert.match(reply.error.message, reason);
    }
    await request(0, "initialize", { rootUri, capabilities });
    notify("initialized", {});
    notify("textDocument/didOpen", {
      textDocument: { uri: list, languageId: "midnite", version: 0, text: lists },
    });
    assert.match((await publication()).diagnostics[0].message, reserved);
    await request(1, "shutdown");
    notify("exit");
  });

  await session(async ({ request, notify, publication }) => {
    const reply = await request(0, "initialize", { rootUri, capabilities, initializationOptions });
    assert.ok(reply.result);
    notify("initialized", {});
    const open = (uri, text) => notify("textDocument/didOpen", {
      textDocument: { uri, languageId: "midnite", version: 0, text },
    });
    const change = (uri, version, text) => notify("textDocument/didChange", {
      textDocument: { uri, version }, contentChanges: [{ text }],
    });

    open(list, lists + '\nprobe = 1 + "bad"\n');
    const error = await publication();
    assert.equal(error.uri, list);
    assert.match(error.diagnostics[0].message, /needs an Int/);
    assert.deepEqual(error.diagnostics[0].range, range(lists.split("\n").length, 12, 17));
    change(list, 1, lists);
    assert.deepEqual(await publication(), { uri: list, version: 1, diagnostics: [] });

    // Dots in library names aren't directories. Check the example in its
    // original comment, and don't run it: the corrected assertion is false.
    const example = arg => [
      "## ```", `## Json.Decode.parse(${arg}, Json.Decode.int) == Ok(0)`, "## ```", "",
    ].join("\r\n");
    open(decode, example("42") + decoders);
    const wrong = await publication();
    assert.equal(wrong.uri, decode);
    assert.match(wrong.diagnostics[0].message, /must be a String/);
    assert.deepEqual(wrong.diagnostics[0].range, range(1, 21, 23));
    change(decode, 1, example('"42"') + decoders);
    assert.deepEqual(await publication(), { uri: decode, version: 1, diagnostics: [] });
    const line = (example('"42"') + decoders).split("\n").findIndex(s => s.startsWith("fun parse("));
    const { result: hover } = await request("parse", "textDocument/hover", {
      textDocument: { uri: decode }, position: { line, character: 6 },
    });
    assert.deepEqual(hover.range, range(line, 4, 9));
    assert.match(hover.contents.value, /^fun parse\(source : String,/);
    assert.match(hover.contents.value, /Json\.Decode\.parse\("42"/);

    // The import that requires this header exists only in the synthetic client.
    change(decode, 2, "");
    const empty = await publication();
    assert.equal(empty.uri, decode);
    assert.match(empty.diagnostics[0].message, /header/);
    assert.deepEqual(empty.diagnostics[0].range, range(0, 0, 0));
    change(decode, 3, decoders + "\nprobe = 1 + List.extra\n");
    const missing = await publication();
    assert.equal(missing.uri, decode);
    assert.match(missing.diagnostics[0].message, /`extra`/);
    const extra = lists.replace(/(module List exposing\s*\()/, "$1 extra,") + "\nextra = 41\n";
    change(list, 2, extra);
    assert.deepEqual(await publication(), { uri: decode, version: 3, diagnostics: [] });
    // The same name is not available to application code, even in this workspace.
    const app = uri("../src/Main.nite");
    open(app, "main = List.extra");
    const embedded = await publication();
    assert.equal(embedded.uri, app);
    assert.match(embedded.diagnostics[0].message, /`extra`/);
    notify("textDocument/didClose", { textDocument: { uri: list } });
    assert.deepEqual(await publication(), missing);
    notify("textDocument/didClose", { textDocument: { uri: decode } });
    assert.deepEqual(await publication(), { uri: decode, diagnostics: [] });

    open(uri("../other/stdlib/List.nite"), lists);
    assert.match((await publication()).diagnostics[0].message, reserved);
    open(uri("Unrelated.nite"), "module Unrelated exposing (id)\nforeign fun id(n : Int) : Int");
    assert.match((await publication()).diagnostics[0].message, /only the standard library/);
    await request(1, "shutdown");
    notify("exit");
  });

  await session(async ({ request, notify, serverRequest, publication }) => {
    const reply = await request(0, "initialize", {
      capabilities: {
        workspace: { didChangeWatchedFiles: { dynamicRegistration: true } },
        textDocument: { publishDiagnostics: { relatedInformation: true, versionSupport: true } },
      },
      initializationOptions: { standardLibrarySources: directory },
    });
    assert.ok(reply.result);
    notify("initialized", {});
    const { registrations } = await serverRequest("client/registerCapability", null);
    const patterns = registrations[0].registerOptions.watchers.map(w => w.globPattern);
    assert.deepEqual(patterns, ["**/*.nite", "**/*.nite.inc"]);
    const watched = (uri, type) => notify("workspace/didChangeWatchedFiles", {
      changes: [{ uri, type }],
    });
    const table = uri("List.nite.inc");
    const duplicate = '# π😀\r\nfun length(_) = 0\n';
    writeFileSync(new URL(table), duplicate);
    notify("textDocument/didOpen", {
      textDocument: { uri: list, languageId: "midnite", version: 7, text: lists },
    });
    const broken = await publication();
    assert.equal(broken.uri, table);
    assert.equal(broken.version, undefined);
    const [diagnostic] = broken.diagnostics;
    assert.deepEqual(diagnostic.range, range(1, 4, 10));
    const line = lists.split("\n").findIndex(line => line.startsWith("fun length("));
    assert.deepEqual(diagnostic.relatedInformation[0].location, { uri: list, range: range(line, 4, 10) });
    notify("textDocument/didOpen", {
      textDocument: { uri: table, languageId: "midnite", version: 8, text: "" },
    });
    assert.deepEqual(await publication(), { uri: table, version: 8, diagnostics: [] });
    notify("textDocument/didClose", { textDocument: { uri: table } });
    assert.deepEqual(await publication(), broken);
    rmSync(new URL(table));
    watched(table, 3);
    assert.deepEqual(await publication(), { uri: table, diagnostics: [] });

    // Losing a file while checking the library isn't a successful check.
    const name = uri("Bitwise.nite"), moved = uri("Bitwise.bak");
    renameSync(new URL(name), new URL(moved));
    watched(name, 3);
    const unavailable = await publication();
    assert.equal(unavailable.uri, name);
    assert.match(unavailable.diagnostics[0].message, /Bitwise\.nite/);
    renameSync(new URL(moved), new URL(name));
    watched(name, 1);
    assert.deepEqual(await publication(), { uri: name, diagnostics: [] });
    await request(1, "shutdown");
    notify("exit");
  });
} finally {
  rmSync(root, { recursive: true, force: true });
}
