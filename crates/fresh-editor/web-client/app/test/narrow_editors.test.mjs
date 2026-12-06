// The narrow editors main.js hands the editor's plugins (`PluginsEditor`,
// editor_plugins.js) and the unsaved marks (`UnsavedEditor`, unsaved.js):
// each part asks only for what its type declares, main.js gives exactly
// that, and every method a part calls on itself is one it has. (The type
// checker, ../../typecheck.sh, checks the same; this holds while a part
// still has type errors that stop it checking the rest of a class.)
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

const source = (name) => readFileSync(new URL(`../js/${name}`, import.meta.url), "utf8");

// The members of record type `name` declared in `text` (its top-level
// fields: those at depth one of its braces), each with its type's text.
function membersOf(text, name) {
  const start = text.indexOf(`/** type ${name} = {`);
  assert.ok(start >= 0, `${name} is declared`);
  const body = text.slice(text.indexOf("{", start) + 1, text.indexOf("*/", start)).replace(/^\s*\*/gm, "");
  const members = new Map();
  let depth = 0, field = "", key = "";
  const close = () => { if (key !== "") members.set(key, field.trim()); key = ""; field = ""; };
  let prev = "";
  for (const ch of body) {
    // (The `>` of a function's `=>` closes nothing.)
    if ("{([<".includes(ch)) depth++;
    else if ("})]".includes(ch) || (ch === ">" && prev !== "=")) depth--;
    prev = ch;
    if (depth < 0) break;
    if (depth === 0 && ch === ":" && key === "" && /^\s*[A-Za-z]\w*\s*$/.test(field)) { key = field.trim(); field = ""; }
    else if (depth === 0 && ch === "," && key !== "") close();
    else field += ch;
  }
  close();
  return members;
}
// The members `text` reads of the narrow editor (`ed.x`, `this.editor.x`).
function usedOf(text) {
  return new Set([...text.matchAll(/\b(?:ed|this\.editor)\.([A-Za-z]\w*)/g)].map((m) => m[1]));
}
// The keys of the object literal `const <name> ... = {` in main.js, at
// whatever depth it is built (a window's parts are built in `windowParts`).
function givenIn(text, name) {
  const found = new RegExp(`^( *)const ${name}\\b[^=]*= \\{`, "m").exec(text);
  assert.ok(found !== null, `main.js builds ${name}`);
  const indent = found[1];
  const start = found.index;
  const end = text.indexOf(`\n${indent}};`, start);
  const member = new RegExp(`^${indent} {2}([A-Za-z]\\w*)(?=[:,])`, "gm");
  return new Set([...text.slice(start, end).matchAll(member)].map((m) => m[1]));
}
// The methods and fields of class `name` in `text`, and what it calls on
// `this`.
function classOf(text, name) {
  const body = text.slice(text.indexOf(`export class ${name} {`));
  const end = body.search(/^}/m);
  const own = body.slice(0, end);
  const methods = new Set([...own.matchAll(/^ {2}(?:async |get )?([A-Za-z]\w*)\(/gm)].map((m) => m[1]));
  const fields = new Set([...own.matchAll(/this\.([A-Za-z]\w*) = /g)].map((m) => m[1]));
  const called = new Set([...own.matchAll(/this\.([A-Za-z]\w*)\(/g)].map((m) => m[1]));
  return { methods, fields, called };
}

for (const [file, type, cls, built] of [
  ["editor_plugins.js", "PluginsEditor", "EditorPlugins", "pluginsEditor"],
  ["unsaved.js", "UnsavedEditor", "UnsavedMarks", "unsavedEditor"],
  ["keyboard.js", "KeyboardEditor", "Keyboard", "keyboardEditor"],
  ["clipboard.js", "CopyPasteEditor", "CopyPaste", "clipboardEditor"],
  ["layout_memory.js", "LayoutMemoryEditor", "LayoutMemory", "memoryEditor"],
  ["terminal_tabs.js", "TerminalTabsEditor", "TerminalTabs", "terminalTabsEditor"],
  ["doc_format.js", "DocFormatEditor", "DocFormat", "docFormatEditor"],
  ["file_opening.js", "FileOpeningEditor", "FileOpening", "filesEditor"],
]) {
  const text = source(file);
  const members = membersOf(text, type);
  const declared = new Set(members.keys());

  test(`${cls} asks its editor only for what ${type} declares`, () => {
    const missing = [...usedOf(text)].filter((m) => !declared.has(m));
    assert.deepEqual(missing, []);
  });

  test(`${cls} calls the functions ${type} declares, not their members`, () => {
    const functions = [...members].filter(([, t]) => t.startsWith("(")).map(([m]) => m);
    const misused = functions.filter((m) => new RegExp(`\\b(?:ed|this\\.editor)\\.${m}\\.`).test(text));
    assert.deepEqual(misused, []);
  });

  test(`main.js gives ${cls} exactly the members of ${type}`, () => {
    const given = givenIn(source("main.js"), built);
    assert.deepEqual([...given].sort(), [...declared].sort());
  });

  test(`${cls} calls on itself only methods it has`, () => {
    const { methods, fields, called } = classOf(text, cls);
    const missing = [...called].filter((m) => !methods.has(m) && !fields.has(m));
    assert.deepEqual(missing, []);
  });
}
