// Styles as HTML: what the source rows (view.js) and the compose document
// (doc.js) share: a syntax span's style at an index, a style's key and its
// inline CSS.

import { color } from "./highlight.js";

// A drawn style of colours `fg` and `bg` (CSS) and no attributes.
/** function coloured(fg: String | Null, bg: String | Null) => Drawn */
export function coloured(fg, bg) {
  return Object.freeze({ fg, bg, bold: false, italic: false, underline: false, strike: false, mono: false, reverse: false, url: null, markup: false, wavy: null });
}
/** const EMPTY: Drawn */
export const EMPTY = coloured(null, null);
// A decoration's Style of colours `fg` and `bg` (theme keys) and no
// attributes.
/** function plainStyle(fg: Color | Null, bg: Color | Null) => Style */
export function plainStyle(fg, bg) { return { fg, bg, bold: false, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false, reverse: false, url: null }; }
// The style of UTF-16 index `idx` among a line's syntax spans (in order,
// apart).
/** function synAt(spans: Span[], idx: Number) => Drawn */
export function synAt(spans, idx) {
  let lo = 0, hi = spans.length - 1;
  while (lo <= hi) {
    const mid = (lo + hi) >> 1;
    const x = spans[mid];
    if (idx < x.s) hi = mid - 1;
    else if (idx >= x.e) lo = mid + 1;
    else return x.style;
  }
  return EMPTY;
}


// A decoration's Style (types/fresh.d.js) over a drawn style: its colours
// where it has them, resolved, and the attributes it turns on.
/** function restyler(y: Style) => (Drawn) => Drawn */
export function restyler(y) {
  const fg = color(y.fg), bg = color(y.bg);
  return (st) => ({
    fg: fg ?? st.fg, bg: bg ?? st.bg,
    bold: y.bold || st.bold, italic: y.italic || st.italic, underline: y.underline || st.underline, strike: y.strike || st.strike, mono: y.mono || st.mono,
    reverse: y.reverse || st.reverse, url: y.url ?? st.url, markup: st.markup, wavy: st.wavy,
  });
}
// A decoration's Style over a drawn style whose foreground it gives only
// where the text's own is its background's colour (would vanish on it):
// the editor's `fgOnCollisionOnly`.
/** function collisionRestyler(y: Style) => (Drawn) => Drawn */
export function collisionRestyler(y) {
  const fg = color(y.fg), bg = color(y.bg);
  return (st) => {
    const ground = bg ?? st.bg;
    return {
      fg: st.fg !== null && st.fg === ground ? fg ?? st.fg : st.fg, bg: ground,
      bold: y.bold || st.bold, italic: y.italic || st.italic, underline: y.underline || st.underline, strike: y.strike || st.strike, mono: y.mono || st.mono,
      reverse: y.reverse || st.reverse, url: y.url ?? st.url, markup: st.markup, wavy: st.wavy,
    };
  };
}
// A decoration's Style drawn on its own (inline text, a virtual line, a
// conceal's text), its colours resolved.
/** function drawnOf(s: Style) => Drawn */
export function drawnOf(s) {
  return {
    fg: color(s.fg), bg: color(s.bg),
    bold: s.bold, italic: s.italic, underline: s.underline, strike: s.strike, mono: s.mono,
    reverse: s.reverse, url: s.url, markup: false, wavy: null,
  };
}
// A drawn style with a diagnostic's wavy underline; as revealed markup.
/** function withWavy(st: Drawn, wavy: String | Null) => Drawn */
export function withWavy(st, wavy) { return { ...st, wavy }; }
/** function asMarkup(st: Drawn) => Drawn */
export function asMarkup(st) { return { ...st, markup: true }; }
// A span's attributes beyond its style: a link's (an overlay's `url`, as
// the terminal editor's OSC 8 hyperlink), opened with Ctrl/Cmd+click
// (app.js).
/** function linkAttrs(st: Drawn) => String */
export function linkAttrs(st) {
  const url = st.url;
  if (url === null) return "";
  const u = escapeAttr(url);
  return ` data-url="${u}" title="${u}"`;
}
/** function escapeAttr(s: String) => String */
function escapeAttr(s) { return s.replace(/&/g, "&amp;").replace(/"/g, "&quot;").replace(/</g, "&lt;"); }

/** function styleKey(s: Drawn) => String */
export function styleKey(s) {
  return `${s.fg ?? ""}|${s.bg ?? ""}|${s.bold ? 1 : 0}${s.italic ? 1 : 0}${s.underline ? 1 : 0}${s.strike ? 1 : 0}${s.mono ? 1 : 0}${s.markup ? 1 : 0}${s.reverse ? 1 : 0}|${s.wavy ?? ""}|${s.url ?? ""}`;
}

// The inline CSS for a style, cached by its key. `mono` is inline code in a
// document; `markup` is revealed Markdown source, drawn dim; `reverse`
// swaps the colours (each, when not given, the page's own), as a terminal's
// reverse video does. How bold and inline code are drawn is the skin's
// (style.css): `--bold-weight` and `--bold-shadow`, `--code-size`.
/** const cssCache: Map<String, String> */
const cssCache = new Map();
// The inline CSS for a style.
/** function cssOf(st: Drawn) => String */
export function cssOf(st) { return cssFor(st, styleKey(st)); }
/** function cssFor(st: Drawn, key: String) => String */
export function cssFor(st, key) {
  const hit = cssCache.get(key);
  if (hit !== undefined) return hit;
  const lines = [st.underline ? "underline" : "", st.strike ? "line-through" : ""].filter((x) => x !== "");
  const decoration = st.wavy !== null ? `text-decoration:underline wavy ${st.wavy};` : lines.length ? `text-decoration:${lines.join(" ")};` : "";
  const fg = st.markup ? "var(--faint)" : st.fg;
  const c = [
    st.reverse ? `color:${st.bg ?? "var(--bg)"};` : fg !== null ? `color:${fg};` : "",
    st.mono ? "font-family:var(--mono);font-size:var(--code-size, .88em);background:var(--code-bg);border-radius:3px;" : "",
    st.reverse ? `background:${fg ?? "var(--fg)"};` : st.bg !== null ? `background:${st.bg};` : "",
    st.bold ? "font-weight:var(--bold-weight, bold);text-shadow:var(--bold-shadow);" : "",
    st.italic ? "font-style:italic;" : "",
    decoration,
  ].join("");
  cssCache.set(key, c);
  return c;
}
