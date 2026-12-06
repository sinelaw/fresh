// The page's file picker (js/file_browser.js): where a pick starts, a
// typed path joined to the folder shown, and the rows for the text typed.
import { test } from "node:test";
import assert from "node:assert/strict";
import { FilePicker, startFolder, joined } from "../js/file_browser.js";

const entry = (name, dir, hidden = false) => ({ name, path: `/w/${name}`, dir, size: 0, hidden, ignored: false, symlink: false });
const picker = (hidden, folders = false) => {
  const p = new FilePicker("ws-1", hidden, folders);
  p.at = "/w";
  p.entries = [entry("src", true), entry(".git", true, true), entry("README.md", false), entry("main.rs", false), entry(".env", false, true)];
  return p;
};
const labels = (rows) => rows.map((r) => r.label);

test("a pick starts in the folder asked for, else the active file's, else the workspace's", () => {
  assert.equal(startFolder("/etc", ["/w/src/a.rs"], "/w"), "/etc");
  assert.equal(startFolder("docs/", ["/w/src/a.rs"], "/w"), "/w/docs");
  assert.equal(startFolder(null, ["/w/src/a.rs"], "/w"), "/w/src");
  assert.equal(startFolder(null, [], "/w"), "/w");
});

test("a typed path is under the folder shown, or itself when absolute", () => {
  assert.equal(joined("/w", "src/"), "/w/src");
  assert.equal(joined("/w", "src/main.rs"), "/w/src/main.rs");
  assert.equal(joined("/", "etc/"), "/etc");
  assert.equal(joined("/w", "/etc/"), "/etc");
  assert.equal(joined("/w", "/"), "/");
});

test("with no text: the folder above, then the entries, folders marked; hidden ones only when shown", () => {
  assert.deepEqual(labels(picker(false).rows("")), ["../", "src/", "README.md", "main.rs"]);
  assert.deepEqual(labels(picker(true).rows("")), ["../", "src/", ".git/", "README.md", "main.rs", ".env"]);
  const up = picker(false).rows("")[0];
  assert.equal(up.path, "/");
  assert.equal(up.dir, true);
});

test("the text keeps the entries holding it, those starting with it first; at the top there is no folder above", () => {
  assert.deepEqual(labels(picker(false).rows("m")), ["main.rs", "README.md"]);
  assert.deepEqual(labels(picker(false).rows("RS")), ["main.rs"]);
  const top = picker(false);
  top.at = "/";
  assert.deepEqual(labels(top.rows("")), ["src/", "README.md", "main.rs"]);
});

test("picking a folder, the folder shown comes first, so Enter chooses it; not while typing", () => {
  const rows = picker(false, true).rows("");
  assert.deepEqual(labels(rows), ["./", "../", "src/", "README.md", "main.rs"]);
  assert.equal(rows[0].path, "/w");
  assert.equal(rows[0].up, false);
  assert.deepEqual(labels(picker(false, true).rows("s")), ["src/", "main.rs"]);
});
