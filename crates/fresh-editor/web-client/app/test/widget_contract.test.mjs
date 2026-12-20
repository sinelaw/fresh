// The widget contract: the editor's `WidgetSpec` (plugins/lib/fresh.d.js,
// generated from its Rust types) against this client's reader of it
// (js/widget_spec.js `specOf`). This client draws widgets its own way, but
// reads what plugins send as the editor does: so every kind in the
// contract is read or refused with why (`REFUSED_KINDS`), every field of a
// kind read is read, a layout hint (`WidgetLayoutHint`: the contract's
// `@layoutHint`), or left with why (`NOT_READ`), and nothing is read that
// the contract doesn't have (a typo, or a field the editor renamed).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";
import { REFUSED_KINDS, NOT_READ } from "../js/widget_spec.js";

const here = dirname(fileURLToPath(import.meta.url));

// `text` split at `sep` where it is outside any brackets.
function splitTop(text, sep) {
  const parts = [];
  let depth = 0, cur = "";
  for (const ch of text) {
    if ("{[(<".includes(ch)) depth++;
    else if ("}])>".includes(ch)) depth--;
    if (depth === 0 && ch === sep) { parts.push(cur); cur = ""; } else cur += ch;
  }
  parts.push(cur);
  return parts.map((p) => p.trim()).filter((p) => p !== "");
}

// The contract: each kind's fields, from the generated declaration.
function contract() {
  const src = readFileSync(join(here, "../../../plugins/lib/fresh.d.js"), "utf8");
  const at = src.indexOf("/** type WidgetSpec =");
  assert.ok(at >= 0, "plugins/lib/fresh.d.js declares WidgetSpec (scripts/gen_schema.sh)");
  const decl = src.slice(at, src.indexOf("\n */", at))
    .split("\n").map((l) => l.replace(/^\s*\*\s?/, "")).join(" ")
    .replace(/^\/\*\* type WidgetSpec =/, "");
  const kinds = new Map();
  for (const member of splitTop(decl, "|")) {
    const body = member.replace(/^\{/, "").replace(/\}$/, "");
    const fields = splitTop(body, ",").map((f) => /^([A-Za-z_]\w*)\??:/.exec(f)?.[1]).filter(Boolean);
    const kind = /kind: "(\w+)"/.exec(member)?.[1];
    assert.ok(kind, `a WidgetSpec member without a kind: ${member.slice(0, 60)}`);
    kinds.set(kind, new Set(fields.filter((f) => f !== "kind")));
  }
  return kinds;
}

// The fields the contract marks as layout hints (`WidgetLayoutHint`, from
// `@layoutHint` in the Rust types): `kind.field` names.
function layoutHints() {
  const src = readFileSync(join(here, "../../../plugins/lib/fresh.d.js"), "utf8");
  const at = src.indexOf("/** type WidgetLayoutHint =");
  assert.ok(at >= 0, "plugins/lib/fresh.d.js declares WidgetLayoutHint (scripts/gen_schema.sh)");
  const decl = src.slice(at, src.indexOf("*/", at));
  return new Set([...decl.matchAll(/"(\w+\.\w+)"/g)].map((m) => m[1]));
}

// The reader: each kind `specOf` reads, and the fields it reads of it.
function reader() {
  const src = readFileSync(join(here, "../js/widget_spec.js"), "utf8");
  const body = src.slice(src.indexOf("export function specOf"), src.indexOf("export function jsonOf"));
  // Read for every kind, before the kind is known.
  const common = ["key"];
  const kinds = new Map();
  for (const block of body.split(/\n  if \(kind === "/).slice(1)) {
    const kind = block.slice(0, block.indexOf('"'));
    const fields = new Set(common);
    for (const m of block.matchAll(/\b(?:text|num|flag|items|strings|styleIn|field)\(o, "(\w+)"/g)) fields.add(m[1]);
    for (const m of block.matchAll(/\bo\.(\w+)\b/g)) fields.add(m[1]);
    for (const m of block.matchAll(/\bchild\("(\w+)"\)/g)) fields.add(m[1]);
    if (block.includes("children()")) fields.add("children");
    kinds.set(kind, fields);
  }
  return { kinds, common };
}

test("the widget reader reads every kind and field of the editor's contract, or says why not", () => {
  const want = contract();
  const hints = layoutHints();
  const { kinds: got, common } = reader();
  for (const h of hints) {
    const [kind, field] = h.split(".");
    assert.ok(want.get(kind)?.has(field), `the layout hint ${h} is not a field of the contract`);
  }
  assert.ok(want.size >= 20, `only ${want.size} kinds found in WidgetSpec`);
  const problems = [];
  for (const [kind, fields] of want) {
    if (!got.has(kind)) {
      if (!(kind in REFUSED_KINDS)) problems.push(`kind ${kind}: neither read nor in REFUSED_KINDS`);
      continue;
    }
    const left = NOT_READ[kind] ?? {};
    for (const f of fields) {
      const hint = hints.has(`${kind}.${f}`);
      if (!got.get(kind).has(f) && !(f in left) && !hint) problems.push(`${kind}.${f}: neither read nor in NOT_READ (nor a layout hint)`);
    }
    for (const f of got.get(kind)) {
      if (!fields.has(f) && !common.includes(f)) problems.push(`${kind}.${f}: read, but not in the contract`);
    }
    for (const f of Object.keys(left)) {
      if (!fields.has(f)) problems.push(`${kind}.${f}: in NOT_READ, but not in the contract`);
      if (got.get(kind).has(f)) problems.push(`${kind}.${f}: in NOT_READ, but read`);
      // Not read as "layout" is for the contract to say, not this client.
      if (hints.has(`${kind}.${f}`)) problems.push(`${kind}.${f}: a layout hint, so it needs no NOT_READ entry`);
      if (/^layout\b/.test(left[f])) problems.push(`${kind}.${f}: left as layout, but the contract does not mark it @layoutHint`);
    }
  }
  for (const kind of got.keys()) if (!want.has(kind)) problems.push(`kind ${kind}: read, but not in the contract`);
  for (const kind of Object.keys(REFUSED_KINDS)) {
    if (!want.has(kind)) problems.push(`kind ${kind}: in REFUSED_KINDS, but not in the contract`);
    if (got.has(kind)) problems.push(`kind ${kind}: in REFUSED_KINDS, but read`);
  }
  assert.deepEqual(problems, []);
});
