// A theme as the editor's plugins read it (`getThemeData`), from the
// server's (`theme.get`, which writes each colour as "#rrggbb"): each such
// colour back as the editor's [r, g, b]; and a syntax key's colour and
// attributes in it, as the editor gives them with a buffer's highlights
// (`getHighlights`).

import { parsed, viewOf } from "#plugin-scope";
import { listOf } from "./maybe.js";

// Theme `text` (`theme.get`'s answer, as JSON) as the editor's plugins
// have it: every "#rrggbb" an [r, g, b].
/** function themeDataOf(text: String) => PluginValue */
export function themeDataOf(text) {
  // (`m` is the quoted colour: `"#rrggbb"`.)
  const rgb = (m) => [2, 4, 6].map((i) => parseInt(m.slice(i, i + 2), 16)).join(",");
  return parsed(text.replace(/"#[0-9a-fA-F]{6}"/g, (m) => `[${rgb(m)}]`));
}

// A syntax colour and its attributes.
/** type SyntaxStyle = {color: Number[], bold: Boolean, italic: Boolean} */

// Field `k` of plugin value `v`, when `v` is an object (none: missing).
/** function fieldOf(v: PluginValue, k: String) => PluginValue[] */
function fieldOf(v, k) {
  const w = viewOf(v);
  if (w.kind !== "object") return [];
  const x = w.fields[k];
  return x === undefined ? [] : [x];
}

// Theme key `key` ("syntax.keyword") in theme `data` (`themeDataOf`'s): its
// colour, bold and italic, as the editor resolves a highlight's; `fallback`
// for a key the theme (none: no theme) has no colour for.
/** function syntaxStyle(
 *   data: PluginValue | Null,
 *   key: String,
 *   fallback: Number[],
 * ) => SyntaxStyle */
export function syntaxStyle(data, key, fallback) {
  const dot = key.indexOf(".");
  const section = dot < 0 ? "syntax" : key.slice(0, dot), name = key.slice(dot + 1);
  /** let color: Number[] */
  let color = fallback;
  /** let modifiers: String[] */
  let modifiers = [];
  for (const s of listOf(data).flatMap((d) => fieldOf(d, section))) {
    for (const v of fieldOf(s, name)) {
      const w = viewOf(v);
      /** let rgb: PluginValue[] */
      let rgb = w.kind === "object" ? fieldOf(v, "color") : [v];
      for (const m of fieldOf(v, "modifier")) {
        const mw = viewOf(m);
        if (mw.kind === "list") modifiers = mw.items.flatMap((x) => { const xw = viewOf(x); return xw.kind === "string" ? [xw.value.toLowerCase()] : []; });
      }
      for (const c of rgb) {
        const cw = viewOf(c);
        if (cw.kind !== "list") continue;
        const n = cw.items.slice(0, 3).flatMap((x) => { const xw = viewOf(x); return xw.kind === "number" ? [xw.value] : []; });
        if (n.length === 3) color = n;
      }
    }
  }
  return { color, bold: modifiers.includes("bold"), italic: modifiers.includes("italic") };
}
