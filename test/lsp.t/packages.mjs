import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

const files = "../packages/";
const suite = files + "arguments/test/ArgumentsTest.nite";
const manifest = files + "arguments/midnite.toml";
const helper = "../Support/Table.nite";
const uri = path => pathToFileURL(path).href;
const read = path => readFileSync(path, "utf8");

await session(async ({ request, notify, publication }) => {
  const project = files + "transfer/";
  await request(0, "initialize", { rootUri: uri(project), capabilities: {
    workspace: { workspaceEdit: { documentChanges: true } },
    textDocument: { rename: { prepareSupport: true } },
  } });
  notify("initialized", {});
  let id = 1;
  function open(path, text = read(path)) {
    const languageId = path.endsWith(".toml") ? "toml" : "midnite";
    notify("textDocument/didOpen", { textDocument: { uri: uri(path), languageId, version: 1, text } });
  }
  const close = path => notify("textDocument/didClose", { textDocument: { uri: uri(path) } });
  function at(path, use) {
    const lines = read(path).split("\n");
    const line = lines.findIndex(text => text.includes(use));
    assert.notEqual(line, -1, use);
    return { textDocument: { uri: uri(path) }, position: { line, character: lines[line].indexOf(use) } };
  }
  async function definition(path, use) {
    const reply = await request(id++, "textDocument/definition", at(path, use));
    assert.equal(reply.error, undefined);
    return reply.result;
  }

  open(suite);
  const target = line => ({ uri: uri(helper), range: range(line, 4, 12) });
  assert.deepEqual(await definition(suite, "Support.Table"), { uri: uri(helper), range: range(0, 7, 20) });
  assert.deepEqual(await definition(suite, "examples("), target(50));
  open(helper, "# unsaved\n" + read(helper));
  assert.deepEqual(await definition(suite, "examples("), target(51));
  close(helper);

  // The open manifest is an input, never a Midnite entry. Editing it alone
  // invalidates the old check, and closing it restores the disk selection.
  open(manifest, read(manifest).split("[test-dependencies]")[0]);
  const missing = await publication();
  assert.equal(missing.uri, uri(suite));
  assert.deepEqual(missing.diagnostics[0].range, range(5, 7, 20));
  assert.match(missing.diagnostics[0].message, /no module named `Support.Table`/);
  close(manifest);
  assert.deepEqual(await publication(), { uri: uri(suite), diagnostics: [] });
  assert.deepEqual(await definition(suite, "examples("), target(50));

  // Otoml can raise a conversion error after accepting the TOML syntax.
  // The same session must diagnose the bad value, recover and navigate.
  const overflow = "99999999999999999999999";
  open(manifest, `# typing a value\nz = ${overflow}\n` + read(manifest));
  const bad = await publication();
  assert.equal(bad.uri, uri(manifest));
  assert.match(bad.diagnostics[0].message, /invalid `midnite.toml`/);
  assert.deepEqual(bad.diagnostics[0].range, range(1, 4, 4 + overflow.length));
  const changeManifest = (version, text) => notify("textDocument/didChange", {
    textDocument: { uri: uri(manifest), version },
    contentChanges: [{ text }],
  });
  const prefix = 'exposes = ["Arguments", ';
  const invalid = '"🌒oops"';
  changeManifest(2, read(manifest).replace('exposes = ["Arguments"]', `${prefix}${invalid}]`));
  const selection = await publication();
  assert.equal(selection.uri, uri(manifest));
  assert.match(selection.diagnostics[0].message, /expected a non-standard module name/);
  assert.deepEqual(selection.diagnostics[0].range, range(3, prefix.length, prefix.length + invalid.length));
  // Deeply nested values have thousands of identical array positions.
  // The diagnostic should still point at the first non-string item.
  const nested = "[".repeat(2048) + '"Arguments"' + "]".repeat(2048);
  changeManifest(3, read(manifest).replace('["Arguments"]', nested));
  const deep = await publication();
  assert.equal(deep.uri, uri(manifest));
  assert.match(deep.diagnostics[0].message, /expected a string for `exposes`/);
  assert.deepEqual(deep.diagnostics[0].range, range(3, 11, 12));
  changeManifest(4, read(manifest));
  assert.deepEqual(await publication(), { uri: uri(manifest), diagnostics: [] });
  assert.deepEqual(await definition(suite, "examples("), target(50));
  close(manifest);

  // A private helper can return an internal type. Exposing the helper
  // changes that rule without changing a single source file.
  const token = files + "arguments/src/Token.nite";
  const preview = files + "arguments/src/Preview.nite";
  open(token, "module Token exposing (Token, one)\ntype Token = Token(Int)\none = Token(1)\n");
  open(preview, "module Preview exposing (get)\nimport Token\nfun get() = Token.one\n");
  open(manifest, read(manifest).replace('["Arguments"]', '["Arguments", "Preview"]'));
  const leak = await publication();
  assert.equal(leak.uri, uri(preview));
  assert.deepEqual(leak.diagnostics[0].range, range(2, 4, 7));
  assert.match(leak.diagnostics[0].message, /`Preview.get`.*`Token.Token`.*internal module/);
  close(manifest);
  assert.deepEqual(await publication(), { uri: uri(preview), diagnostics: [] });
  close(preview);
  close(token);

  const main = files + "example/src/Main.nite";
  open(main);
  assert.equal((await definition(main, "parse(")).uri, uri(files + "arguments/src/Arguments.nite"));
  assert.equal((await definition(main, "encode(")).uri, uri(files + "encoding/src/Hex.nite"));
  close(main);
  close(suite);

  // Two functions named enqueue come from different packages. Both paths
  // to Stack.push must reach one physical definition, without staging.
  const jobs = files + "jobs/src/Main.nite";
  const parser = files + "parser/src/Parser.nite";
  const queue = files + "queue/src/Queue.nite";
  const batch = files + "queue-batch/src/Queue/Batch.nite";
  const stack = files + "stack/src/Stack.nite";
  open(jobs);
  assert.equal((await definition(jobs, "batch(text")).uri, uri(parser));
  assert.equal((await definition(jobs, "enqueue(pending")).uri, uri(batch));
  assert.equal((await definition(jobs, "enqueue(1)")).uri, uri(queue));
  open(parser);
  open(queue);
  const push = await definition(parser, "push(values");
  assert.equal(push.uri, uri(stack));
  assert.deepEqual(await definition(queue, "push(queue.back"), push);

  // Preview the breaking change from versions.t in a single open buffer.
  // The client also reaches Parser, but shouldn't duplicate its diagnostic.
  open(stack, read(stack).replace("push(stack, value)", "push(stack, ~value)"));
  const failures = [await publication(), await publication()];
  assert.deepEqual(failures.map(p => p.uri).sort(), [uri(parser), uri(queue)].sort());
  for (const { diagnostics } of failures) {
    assert.equal(diagnostics.length, 1);
    assert.match(diagnostics[0].message, /`Stack.push` is passed by name.*\n\nhint: write `~value`/);
  }
  close(stack);
  const fixed = [await publication(), await publication()];
  assert.deepEqual(fixed.map(p => p.uri).sort(), [uri(parser), uri(queue)].sort());
  for (const { diagnostics } of fixed) assert.deepEqual(diagnostics, []);
  close(jobs);
  close(parser);
  close(queue);

  // Identical declaration tokens and paths relative to two package roots.
  // Follow the authority, not the import alias, file order or short name.
  const entry = project + "src/Main.nite";
  const legacy = project + "legacy/src/Stack.nite";
  const upstream = project + "upstream/src/Stack.nite";
  const catalog = project + "midnite.toml";
  open(entry);
  assert.equal((await definition(entry, "Legacy.Stack")).uri, uri(legacy));
  assert.equal((await definition(entry, "Stack.to_list")).uri, uri(upstream));
  const before = await definition(entry, "to_list(before");
  const after = await definition(entry, "to_list(after");
  assert.equal(before.uri, uri(legacy));
  assert.deepEqual(after, { ...before, uri: uri(upstream) });
  open(legacy, "# unsaved\n" + read(legacy));
  assert.equal((await definition(entry, "to_list(before")).range.start.line, before.range.start.line + 1);
  assert.deepEqual(await definition(entry, "to_list(after"), after);
  close(legacy);

  // Swapping only the manifest selections must invalidate both definition targets.
  open(catalog, read(catalog).replace(/(company|public):garden\/stack(?=" = \{)/g,
    (_, source) => (source === "public" ? "company" : "public") + ":garden/stack"));
  assert.deepEqual(await definition(entry, "to_list(before"), after);
  assert.deepEqual(await definition(entry, "to_list(after"), before);
  close(catalog);
  assert.deepEqual(await definition(entry, "to_list(before"), before);

  // The consumer owns the alias but neither supplier's declaration.
  const prepare = await request(id++, "textDocument/prepareRename", at(entry, "to_list(before"));
  assert.equal(prepare.result, null);
  const rename = await request(id++, "textDocument/rename", { ...at(entry, "Old.to_list"), newName: "Previous" });
  assert.equal(rename.error, undefined);
  const [edit] = rename.result.documentChanges;
  assert.equal(rename.result.documentChanges.length, 1);
  assert.equal(edit.textDocument.uri, uri(entry));
  assert.deepEqual(edit.edits.map(e => e.newText), Array(4).fill("Previous"));
  assert.equal((await request(id, "shutdown")).result, null);
  notify("exit");
});

// Opening the supplier and its tests still doesn't give a project search
// coverage of Queue and Parser. Never offer an edit that breaks those clients.
await session(async ({ request, notify }) => {
  const root = files + "stack/";
  await request(0, "initialize", { rootUri: uri(root), capabilities: {
    workspace: { workspaceEdit: { documentChanges: true } },
    textDocument: { rename: { prepareSupport: true } },
  } });
  notify("initialized", {});
  const source = root + "src/Stack.nite";
  for (const path of [source, root + "test/StackTest.nite"]) {
    notify("textDocument/didOpen", { textDocument: {
      uri: uri(path), languageId: "midnite", version: 1, text: read(path),
    } });
  }
  const line = read(source).split("\n").findIndex(s => s.startsWith("fun push("));
  const target = { textDocument: { uri: uri(source) }, position: { line, character: 4 } };
  assert.equal((await request(1, "textDocument/prepareRename", target)).result, null);
  const rename = await request(2, "textDocument/rename", { ...target, newName: "insert" });
  assert.equal(rename.result, undefined);
  assert.match(rename.error.message, /package API.*callers in other packages/);
  const parameter = await request(3, "textDocument/rename", {
    ...target, position: { line, character: 10 }, newName: "original",
  });
  assert.equal(parameter.error, undefined);
  assert.equal(parameter.result.documentChanges.length, 1);
  assert.equal(parameter.result.documentChanges[0].edits.length, 2);
  await request(4, "shutdown");
  notify("exit");
});
