import assert from "node:assert/strict";
import { mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

const capabilities = {
  workspace: { workspaceEdit: { documentChanges: true } },
  textDocument: {
    publishDiagnostics: { versionSupport: true },
    codeAction: { codeActionLiteralSupport: { codeActionKind: { valueSet: ["quickfix"] } } },
    rename: { prepareSupport: true },
  },
};

function queries(request, uri) {
  const params = (line, character) => ({ textDocument: { uri }, position: { line, character } });
  return {
    async references(line, character, includeDeclaration = true) {
      const response = await request("refs", "textDocument/references", {
        ...params(line, character), context: { includeDeclaration },
      });
      assert.equal(response.error, undefined);
      return response.result;
    },
    async prepare(line, character) {
      return request("can", "textDocument/prepareRename", params(line, character));
    },
    async rename(line, character, newName) {
      return request("rename", "textDocument/rename", { ...params(line, character), newName });
    },
  };
}

function changes(uri, version, newText, ...ranges) {
  return { textDocument: { uri, version }, edits: ranges.map(range => ({ range, newText })) };
}

function refused(response) {
  assert.equal(response.result, undefined);
  assert.equal(response.error.code, -32803);
  return response.error.message;
}

await session(async ({ request, notify, publication }) => {
  const { result } = await request(0, "initialize", { capabilities });
  notify("initialized", {});
  const uri = "file:///working%20copy/src/%4dain.nite";
  const textDocument = { uri };
  const text = "# 😀\r\nfun keep(first, extra : Int) = first\r\nmain = keep(42, 0)";
  notify("textDocument/didOpen", {
    textDocument: { uri, languageId: "midnite", version: 7, text },
  });
  const warning = await publication();
  const [unused] = warning.diagnostics;
  assert.equal(unused.code, "unused-parameter");
  assert.deepEqual(unused.range, range(1, 16, 21));
  async function actions(at, diagnostics = [], only) {
    const response = await request("fixes", "textDocument/codeAction", {
      textDocument, range: at, context: { diagnostics, only },
    });
    assert.equal(response.error, undefined);
    return response.result ?? [];
  }
  const fixes = await actions(range(1, 17, 17), [unused], ["quickfix"]);
  assert.equal(fixes.length, 1);
  assert.deepEqual(result.capabilities.codeActionProvider.codeActionKinds, ["quickfix"]);
  const [fix] = fixes;
  assert.equal(fix.kind, "quickfix");
  assert.match(fix.title, /_/);
  assert.deepEqual(fix.diagnostics, [unused]);
  assert.deepEqual(fix.edit, { documentChanges: [{
    textDocument: { uri, version: 7 }, edits: [{ range: unused.range, newText: "_" }],
  }] });
  // Neither the editor's copy of a diagnostic nor its prose proves a fix.
  assert.deepEqual(await actions(unused.range), fixes);
  assert.deepEqual(await actions(unused.range, [unused], ["refactor"]), []);
  const used = range(1, 9, 14);
  assert.deepEqual(await actions(used, [{ ...unused, range: used }]), []);
  notify("textDocument/didChange", {
    textDocument: { uri, version: 8 }, contentChanges: [{ text: text.replace("= first", "= first + extra") }],
  });
  assert.deepEqual(await publication(), { uri, version: 8, diagnostics: [] });
  assert.deepEqual(await actions(unused.range, [unused]), []);
  const { references, prepare, rename } = queries(request, uri);
  const use = range(1, 31, 36);
  assert.deepEqual(await references(1, 32), [used, use].map(range => ({ uri, range })));
  assert.deepEqual(await references(1, 12, false), [{ uri, range: use }]);
  assert.equal(result.capabilities.referencesProvider, true);
  assert.deepEqual(result.capabilities.renameProvider, { prepareProvider: true });
  assert.deepEqual((await prepare(1, 32)).result, use);
  assert.deepEqual((await rename(1, 32, "start")).result, {
    documentChanges: [changes(uri, 8, "start", used, use)],
  });
  assert.equal((await prepare(2, 2)).result, null); // main
  assert.equal((await prepare(0, 3)).result, null); // split surrogate
  assert.equal(await references(1, 14), null); // comma
  for (const name of ["extra", "keep", "if", "_", "", "Foo", "x = x", "x ", "x#", "x?", "\n"]) {
    refused(await rename(1, 10, name));
  }
  notify("textDocument/didChange", {
    textDocument: { uri, version: 9 }, contentChanges: [{ text: text + " + (" }],
  });
  assert.equal(await references(1, 10), null);
  assert.equal((await rename(1, 10, "start")).result, null);
  assert.deepEqual(await actions(unused.range, [unused]), []);
  assert.equal((await publication()).version, 9);
  notify("textDocument/didClose", { textDocument });
  assert.deepEqual((await publication()).diagnostics, []);
  assert.equal((await prepare(1, 10)).result, null);
  const other = uri + ".txt";
  notify("textDocument/didOpen", {
    textDocument: { uri: other, languageId: "midnite", version: 1, text },
  });
  assert.equal(await queries(request, other).references(1, 10), null);
  assert.equal((await queries(request, other).rename(1, 10, "start")).result, null);
  await request(1, "shutdown");
  notify("exit");
});

// Only the resolved parameter in this function changes, even at a shorthand
// call. The label stays bound to the other declaration.
await session(async ({ request, notify }) => {
  await request(0, "initialize", { capabilities });
  notify("initialized", {});
  const uri = "file:///work/src/Main.nite";
  const text = [
    "fun put(~value) = value",
    'fun keep(value) = Pair("😀", put(~value))',
    "fun other(value) = put(~value = value)",
    'main = keep("value") # value',
  ].join("\r\n");
  notify("textDocument/didOpen", { textDocument: { uri, languageId: "midnite", version: 3, text } });
  const { references, rename } = queries(request, uri);
  const param = range(1, 9, 14);
  const pun = range(1, 34, 39);
  assert.deepEqual(await references(1, 37), [param, pun].map(range => ({ uri, range })));
  assert.deepEqual((await rename(1, 37, "item")).result, {
    documentChanges: [{ textDocument: { uri, version: 3 }, edits: [
      { range: param, newText: "item" }, { range: pun, newText: "value = item" },
    ] }],
  });
  const labels = [range(0, 9, 14), range(0, 18, 23), pun, range(2, 24, 29)];
  assert.deepEqual(await references(2, 25), labels.map(range => ({ uri, range })));
  assert.deepEqual((await rename(0, 11, "input")).result, {
    documentChanges: [{ textDocument: { uri, version: 3 }, edits: labels.map(range => ({
      range, newText: range === pun ? "input = value" : "input",
    })) }],
  });
  await request(1, "shutdown");
  notify("exit");
});

await session(async ({ request, notify, publication }) => {
  const root = mkdtempSync(join(tmpdir(), "midnite rename "));
  try {
    const url = path => pathToFileURL(join(root, path)).href;
    mkdirSync(join(root, "src", "Geometry"), { recursive: true });
    mkdirSync(join(root, "test"));
    const api = url("src/Geometry/Shape.nite").replace("/Shape.", "/%53hape.");
    const main = url("src/Main.nite");
    const test = url("test/Client.nite");
    const shape = [
      "module Geometry.Shape exposing (valid)",
      "## Whether `valid` holds.",
      "## ```",
      "## Geometry.Shape.valid(1)",
      "## ```",
      "fun valid(n) = n > 0",
    ].join("\n");
    const program = [
      "import Geometry.Shape as S exposing (valid)",
      'main = Pair("😀", Pair(valid(1), S.valid(2)))',
    ].join("\r\n");
    const client = "import Geometry.Shape\nmain = Geometry.Shape.valid(3)";
    writeFileSync(join(root, "test/Client.nite"), client);
    writeFileSync(join(root, "src/Main.nite"), "main = 42");
    writeFileSync(join(root, "src/Other.nite"), "module Other exposing (valid)\nvalid = 0");
    await request(0, "initialize", { rootUri: url(""), capabilities });
    notify("initialized", {});
    const open = (uri, version, text) => notify("textDocument/didOpen", {
      textDocument: { uri, languageId: "midnite", version, text },
    });
    open(api, 11, shape);
    const [warning] = (await publication()).diagnostics;
    assert.equal(warning.code, "predicate-suffix");
    open(main, 4, program);
    const { references, rename, prepare } = queries(request, main);
    const inApi = [range(0, 32, 37), range(3, 18, 23), range(5, 4, 9)];
    const inMain = [range(0, 37, 42), range(1, 23, 28), range(1, 35, 40)];
    const inTest = [range(1, 22, 27)];
    const hits = (uri, ranges) => ranges.map(range => ({ uri, range }));
    const expected = [...hits(api, inApi), ...hits(main, inMain), ...hits(test, inTest)];
    assert.deepEqual(await references(1, 37), expected);
    assert.deepEqual(await queries(request, api).references(5, 6), expected);
    assert.match(refused(await rename(1, 37, "valid?")), /[Oo]pen.*Client\.nite/);
    const fix = async () => (await request("predicate", "textDocument/codeAction", {
      textDocument: { uri: api }, range: warning.range, context: { diagnostics: [warning] },
    })).result ?? [];
    assert.deepEqual(await fix(), []); // never offer only the declaration
    open(test, 9, client);
    assert.deepEqual((await prepare(1, 37)).result, inMain[2]);
    const edit = { documentChanges: [
      changes(api, 11, "valid?", ...inApi), changes(main, 4, "valid?", ...inMain),
      changes(test, 9, "valid?", ...inTest),
    ] };
    assert.deepEqual((await rename(1, 37, "valid?")).result, edit);
    const [action] = await fix();
    assert.deepEqual(action.edit, edit);
    assert.deepEqual(action.diagnostics, [warning]);
    assert.deepEqual((await rename(1, 33, "Figure")).result, {
      documentChanges: [changes(main, 4, "Figure", range(0, 25, 26), range(1, 33, 34))],
    });
    refused(await rename(1, 33, "List"));
    const replace = (uri, version, text) => notify("textDocument/didChange", {
      textDocument: { uri, version }, contentChanges: [{ text }],
    });
    replace(main, 5, program + "\nfun valid?(n) = n == 0");
    assert.match(refused(await rename(1, 37, "valid?")), /valid\?/);
    assert.deepEqual(await fix(), []);
    replace(main, 6, program);
    replace(test, 10, client + " + (");
    assert.match(refused(await rename(1, 37, "valid?")), /Client\.nite/);
    assert.equal((await publication()).version, 10);
    assert.deepEqual(await fix(), []);
    replace(test, 11, "main = 0");
    assert.equal((await publication()).version, 11);
    assert.deepEqual((await rename(1, 37, "valid?")).result, { documentChanges: [
      changes(api, 11, "valid?", ...inApi), changes(main, 6, "valid?", ...inMain),
    ] });
    // A linked or inaccessible part of the tree is not proof of no callers.
    symlinkSync(join(root, "test"), join(root, "src/Linked"));
    assert.match(refused(await rename(1, 37, "valid?")), /Linked/);
    assert.deepEqual(await fix(), []);
    rmSync(join(root, "src/Linked"));
    // Only the client applies the edits. Simulate that with sequential
    // incremental changes, rightmost first to preserve the original ranges.
    const [current] = await fix();
    for (const { textDocument: { uri, version }, edits } of current.edit.documentChanges) {
      notify("textDocument/didChange", {
        textDocument: { uri, version: version + 1 },
        contentChanges: [...edits].reverse().map(({ range, newText }) => ({ range, text: newText })),
      });
    }
    assert.deepEqual(await publication(), { uri: api, version: 12, diagnostics: [] });
    assert.deepEqual(await fix(), []);
    assert.deepEqual(await references(1, 40), [
      ...hits(api, [range(0, 32, 38), range(3, 18, 24), range(5, 4, 10)]),
      ...hits(main, [range(0, 37, 43), range(1, 23, 29), range(1, 36, 42)]),
    ]);
    assert.equal(readFileSync(join(root, "test/Client.nite"), "utf8"), client);
    assert.equal(readFileSync(join(root, "src/Main.nite"), "utf8"), "main = 42");
    await request(1, "shutdown");
    notify("exit");
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});
