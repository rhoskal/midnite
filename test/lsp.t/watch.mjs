import assert from "node:assert/strict";
import { mkdirSync, mkdtempSync, realpathSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
import { range, session } from "./client.mjs";

await session(async ({ request, notify, serverRequest, publication }) => {
  const capabilities = {
    workspace: { didChangeWatchedFiles: { dynamicRegistration: true } },
    textDocument: { publishDiagnostics: { versionSupport: true } },
  };
  await request(0, "initialize", { capabilities });
  notify("initialized", {});
  const { registrations } = await serverRequest("client/registerCapability", null);
  assert.equal(registrations.length, 1);
  assert.equal(registrations[0].method, "workspace/didChangeWatchedFiles");
  assert.deepEqual(registrations[0].registerOptions.watchers.map(w => w.globPattern),
    ["**/*.nite", "**/midnite.toml"]);

  const directory = realpathSync(mkdtempSync(join(tmpdir(), "midnite watch ")));
  try {
    const main = pathToFileURL(join(directory, "Main.nite")).href;
    const nested = join(directory, "Geometry", "Solid");
    const file = join(nested, "Cube.nite");
    const cube = pathToFileURL(file).href;
    const side = value => `module Geometry.Solid.Cube exposing (side)\nside = ${value}\n`;
    const disk = type => notify("workspace/didChangeWatchedFiles", {
      changes: [{ uri: cube, type }],
    });
    const open = (uri, text) => notify("textDocument/didOpen", {
      textDocument: { uri, languageId: "midnite", version: 0, text },
    });
    const clean = { uri: main, version: 0, diagnostics: [] };
    open(main, "import Geometry.Solid.Cube as Cube\nmain = 1 + Cube.side");
    const missing = await publication();
    assert.equal(missing.uri, main);
    assert.deepEqual(missing.diagnostics[0].range, range(0, 7, 26));

    // Resolution stopped above both new directories. No read of Cube.nite
    // was attempted, but the file creation must still invalidate Main.
    mkdirSync(nested, { recursive: true });
    writeFileSync(file, side("1"));
    disk(1);
    assert.deepEqual(await publication(), clean);
    writeFileSync(file, side('"bad"'));
    disk(2);
    const error = await publication();
    assert.equal(error.uri, main);
    assert.deepEqual(error.diagnostics[0].range, range(1, 11, 20));

    open(cube, side("2"));
    assert.deepEqual(await publication(), clean);
    // Changing a shadowed file must not change the open text. Closing
    // restores the most recent disk bytes, not the ones before didOpen.
    writeFileSync(file, side("("));
    disk(2);
    notify("textDocument/didClose", { textDocument: { uri: cube } });
    const broken = await publication();
    assert.equal(broken.uri, cube);
    assert.equal(broken.version, undefined);
    assert.equal(broken.diagnostics.length, 1);
    rmSync(join(directory, "Geometry"), { recursive: true });
    disk(3);
    const messages = [await publication(), await publication()];
    assert.deepEqual(messages.find(p => p.uri === main), missing);
    assert.deepEqual(messages.find(p => p.uri === cube), { uri: cube, diagnostics: [] });

    // A saved manifest alone can make an existing import visible, or hide
    // it again. The client never opens either the manifest or the dependency.
    const shapes = join(directory, "shapes");
    mkdirSync(join(shapes, "src", "Geometry", "Solid"), { recursive: true });
    writeFileSync(join(shapes, "src", "Geometry", "Solid", "Cube.nite"), side("3"));
    writeFileSync(join(shapes, "midnite.toml"),
      '[package]\nname = "art/shapes"\nworkspace = ".."\nexposes = ["Geometry.Solid.Cube"]');
    const manifest = join(directory, "midnite.toml");
    const select = (modules, type) => {
      writeFileSync(manifest, '[package]\nname = "art/app"\nexposes = []\n' +
        '[workspace]\n"art/shapes" = "shapes"\n[dependencies]\n' +
        `"art/shapes" = { modules = ${modules} }`);
      notify("workspace/didChangeWatchedFiles", { changes: [{ uri: pathToFileURL(manifest).href, type }] });
    };
    select('["Geometry.Solid.Cube"]', 1);
    assert.deepEqual(await publication(), clean);
    select('[]', 2);
    const hidden = await publication();
    assert.equal(hidden.uri, main);
    assert.deepEqual(hidden.diagnostics[0].range, range(0, 7, 26));
  } finally {
    rmSync(directory, { recursive: true, force: true });
  }
  assert.equal((await request(1, "shutdown")).result, null);
  notify("exit");
});
