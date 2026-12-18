// The editor's plugins this client runs, read as source: what holds them
// to the plugin API as both clients answer it.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { existsSync, readFileSync, readdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";

const here = dirname(fileURLToPath(import.meta.url));
const plugins = join(here, "../../../plugins");

// The plugins this client runs (`RUNS` in editor_plugins.js).
function runs() {
  const src = readFileSync(join(here, "../js/editor_plugins.js"), "utf8");
  const m = src.match(/export const RUNS = new Set\(\[([^\]]*)\]\)/);
  assert.ok(m, "RUNS is in editor_plugins.js");
  return [...m[1].matchAll(/"([^"]+)"/g)].map((x) => x[1]);
}

// The calls the editor answers at once and this client with a promise of
// the same answer (its files are the server's): awaited wherever their
// answer is used, so a plugin reads them the same in both clients.
const FILE_CALLS = /editor\.(readFile|readFileBase64|fileExists|readDir|writeFile|createDir|replaceFile|replaceFileBase64)\(/g;

test("the plugins this client runs await the file calls whose answer they use", () => {
  const names = runs();
  const libs = readdirSync(join(plugins, "lib")).filter((f) => f.endsWith(".ts") && !f.endsWith(".d.ts")).map((f) => `lib/${f}`);
  // A plugin's own modules (`<plugin>/**/*.ts`) are bundled into it.
  const modules = names.filter((n) => existsSync(join(plugins, n))).flatMap((n) =>
    readdirSync(join(plugins, n), { recursive: true })
      .filter((f) => f.endsWith(".ts") && !f.endsWith(".d.ts"))
      .map((f) => `${n}/${f}`));
  // A built-in plugin is TypeScript, or annotated JavaScript (diff_nav.js).
  const source = (n) => (existsSync(join(plugins, `${n}.js`)) ? `${n}.js` : `${n}.ts`);
  const files = [...names.map(source), ...modules, ...libs];
  const unawaited = [];
  for (const f of files) {
    const lines = readFileSync(join(plugins, f), "utf8").split("\n");
    lines.forEach((line, i) => {
      if (/^\s*(\/\/|\*)/.test(line)) return;
      for (const m of line.matchAll(FILE_CALLS)) {
        const before = line.slice(0, m.index);
        // Awaited, or a statement of its own (its answer not used).
        if (/await\s*[(!]*\s*$/.test(before) || /^\s*(void\s+)?$/.test(before)) continue;
        unawaited.push(`${f}:${i + 1}: ${line.trim()}`);
      }
    });
  }
  assert.deepEqual(unawaited, []);
});
