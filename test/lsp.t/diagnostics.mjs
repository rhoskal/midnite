import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

const supported = { versionSupport: true, relatedInformation: true };

async function checking(exercise, publishDiagnostics = supported) {
  await session(async ({ request, notify, publication }) => {
    const capabilities = { textDocument: { publishDiagnostics } };
    const { result } = await request(0, "initialize", { capabilities });
    assert.ok(result);
    notify("initialized", {});
    await exercise({
      open: (uri, text, version = 1) => notify("textDocument/didOpen", {
        textDocument: { uri, languageId: "midnite", version, text },
      }),
      change: (uri, version, ...contentChanges) => notify("textDocument/didChange", {
        textDocument: { uri, version }, contentChanges,
      }),
      save: (uri, text) => notify("textDocument/didSave", { textDocument: { uri }, text }),
      close: uri => notify("textDocument/didClose", { textDocument: { uri } }),
      publication,
      // Wait for the next response without sleeps or a server-side test method.
      quiet: async () => assert.equal((await request(2, "test/barrier")).error.code, -32601),
    });
    assert.equal((await request(1, "shutdown")).result, null);
    notify("exit");
  });
}

// The buffer has never been written. Use the editor's URI spelling, not
// the canonical escaping a file path would produce.
const root = "file:///work%20tree/%c3%a9/src/";
const main = root + "Main.nite";
await checking(async ({ open, change, save, publication }) => {
  open("untitled:/Main.nite", "main = )");
  open(root + "README.md", "not a program");
  const argument = range(1, 14, 21);
  open(main, 'fun double(x) = x * 2\r\nmain = double("hello")\r\n');
  assert.deepEqual(await publication(), {
    uri: main, version: 1,
    diagnostics: [{
      range: argument, severity: 1, source: "midnite",
      message: "argument 1 of `double` must be a number, but this is a String",
    }],
  });
  change(main, 3, { range: argument, text: "21" });
  save(main);
  assert.deepEqual(await publication(), { uri: main, version: 3, diagnostics: [] });
});

// A known nonzero argument at the call site doesn't protect the body.
// Inserting a guard in the unsaved definition clears the divisor error.
await checking(async ({ open, change, publication }) => {
  const head = "fun share(total, count : Int) = ";
  const line = head + "Some(total / count)";
  open(main, line + "\nmain = share(19.99, 3)");
  const [error] = (await publication()).diagnostics;
  const divisor = line.lastIndexOf("count");
  assert.deepEqual(error.range, range(0, divisor, divisor + 5));
  assert.match(error.message, /the divisor of `\/` might be zero/);
  assert.match(error.message, /check `count \/= 0` or use `Rational\.divide/);
  change(main, 2, { range: range(0, head.length, head.length), text: "if count == 0 then None else " });
  assert.deepEqual(await publication(), { uri: main, version: 2, diagnostics: [] });
});

// A burst of incomplete expressions ends with a type error, then a fix.
// Neither the diagnostic nor its removal needs a save.
await checking(async ({ open, change, publication }) => {
  open(main, "main = 1");
  for (let version = 2; version < 50; version++) {
    change(main, version, { text: `main = ${version} +` });
  }
  change(main, 50, { text: 'main = 1 + "x"' });
  const error = await publication();
  assert.equal(error.version, 50);
  assert.deepEqual(error.diagnostics[0].range, range(0, 11, 14));
  change(main, 51, { range: error.diagnostics[0].range, text: "41" });
  assert.deepEqual(await publication(), { uri: main, version: 51, diagnostics: [] });
});

// No saves: editing only an unsaved import must update the unchanged caller.
await checking(async ({ open, change, publication }) => {
  const shape = root + "Geometry/Shape.nite";
  const area = value => `module Geometry.Shape exposing (area)\narea = ${value}\n`;
  open(shape, area("41"));
  open(main, "import Geometry.Shape as Shape\nmain = 1 + Shape.area\n");
  change(shape, 2, { range: range(1, 7, 9), text: '"x"' });
  assert.deepEqual(await publication(), {
    uri: main, version: 1,
    diagnostics: [{
      range: range(1, 11, 21), severity: 1, source: "midnite",
      message: "`+` needs a number, but this is a String\n\n" +
        "hint: `+` works on numbers; use `<>` to join Strings",
    }],
  });
  change(shape, 3, { text: area("(") });
  change(shape, 4, { text: area("41") });
  assert.deepEqual(await publication(), { uri: main, version: 1, diagnostics: [] });
});

// The lexer can continue past both bad operators, but checking stops at the
// first. Once the program checks, all lint findings replace that one error.
await checking(async ({ open, save, close, publication }) => {
  const declaration = "fun flag(extra) = True\n";
  open(main, declaration + "main = [1] @ [2] @ [3]");
  assert.deepEqual(await publication(), {
    uri: main, version: 1,
    diagnostics: [{
      range: range(1, 11, 12), severity: 1, source: "midnite",
      message: "`@` is not an operator in Midnite; write `++` to append two lists",
    }],
  });
  save(main, declaration + "main = flag(1)");
  assert.deepEqual(await publication(), {
    uri: main, version: 1,
    diagnostics: [
      {
        range: range(0, 4, 8), severity: 2, source: "midnite", code: "predicate-suffix",
        message: "`flag` returns a Bool, but its name doesn't end in `?`\n\n" +
          "hint: rename `flag` to `flag?` and update its uses",
      },
      {
        range: range(0, 9, 14), severity: 2, source: "midnite", code: "unused-parameter",
        message: "`flag` doesn't use its parameter `extra`\n\n" +
          "hint: use `extra` in the body, or write `_` if the argument is intentionally ignored",
      },
    ],
  });
  close(main);
  assert.deepEqual(await publication(), { uri: main, diagnostics: [] });
});

// Helper checks on its own, with one warning. Only Main brings the alias
// and the other Shape into the same program. Merge both contributions on
// Helper, using its version and the URI of the related unsaved declaration.
for (const capabilities of [supported, {}]) {
  await checking(async ({ open, close, publication }) => {
    const shape = root + "%53hape.nite";
    const helper = root + "Helper.nite";
    open(shape, "# π\r\nmodule Shape exposing (area)\r\narea = 1", 11);
    open(root + "Geometry/Shape.nite", "module Geometry.Shape exposing (area)\narea = 2");
    open(helper, "module Helper exposing (flag)\nimport Geometry.Shape as Shape\n" +
      "fun flag() = Shape.area > 0", 5);
    const warnings = await publication();
    assert.deepEqual(warnings.diagnostics.map(d => d.code), ["predicate-suffix"]);
    open(main, "import Helper\nimport Shape\nmain = Helper.flag()", 17);
    const error = {
      range: range(1, 25, 30), severity: 1, source: "midnite",
      message: "`Shape` is the name of a module of this program\n\n" +
        "hint: choose another name after `as`, even if this file does not import that module",
    };
    const expected = { uri: helper, diagnostics: [error, ...warnings.diagnostics] };
    if (capabilities.versionSupport) expected.version = 5;
    if (capabilities.relatedInformation) {
      error.relatedInformation = [{
        location: { uri: shape, range: range(1, 7, 12) }, message: "module declared here",
      }];
    }
    assert.deepEqual(await publication(), expected);
    close(main);
    assert.deepEqual(await publication(), warnings);
  }, capabilities);
}

// Two callers, one broken import on disk. Opening it shadows the disk
// version. Closing it restores the disk error until the last caller closes.
await checking(async ({ open, change, save, close, publication, quiet }) => {
  const directory = mkdtempSync(join(tmpdir(), "midnite lsp "));
  try {
    const file = name => pathToFileURL(join(directory, name + ".nite")).href;
    const a = file("A"), b = file("B"), shared = file("Shared");
    const header = "module Shared exposing (value)\r\n";
    const disk = header + 'value = Pair("😀e\u0301", 1 + "two")\r\n';
    writeFileSync(new URL(shared), disk);
    const plusError = range => ({
      range, severity: 1, source: "midnite",
      message: "`+` needs a number, but this is a String\n\n" +
        "hint: `+` works on numbers; use `<>` to join Strings",
    });
    const onDisk = { uri: shared, diagnostics: [plusError(range(1, 25, 30))] };
    const caller = "import Shared\nmain = 1 + Shared.value";
    open(a, caller);
    assert.deepEqual(await publication(), onDisk);
    open(b, caller, 8);
    close(a);
    await quiet();

    // A spelling change for the same URI must not clear the new publication.
    const buffer = shared.replace(/Shared\.nite$/, "%53hared.nite");
    open(buffer, disk, 9);
    assert.deepEqual(await publication(), { ...onDisk, uri: buffer, version: 9 });
    await quiet();
    change(buffer, 10, { text: header + "value = 41" });
    save(buffer);
    assert.deepEqual(await publication(), { uri: buffer, version: 10, diagnostics: [] });
    change(buffer, 11, { text: header + 'value = "x"' });
    save(b);
    assert.deepEqual(await publication(), {
      uri: b, version: 8, diagnostics: [plusError(range(1, 11, 23))],
    });
    save(buffer, header + "value = 41");
    assert.deepEqual(await publication(), { uri: b, version: 8, diagnostics: [] });
    close(buffer);
    assert.deepEqual(await publication(), onDisk);
    close(b);
    assert.deepEqual(await publication(), { uri: shared, diagnostics: [] });
    assert.equal(readFileSync(new URL(shared), "utf8"), disk);
  } finally {
    rmSync(directory, { recursive: true });
  }
});
