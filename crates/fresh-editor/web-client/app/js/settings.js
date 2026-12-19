// The settings: the editor's (its configuration, read and written through
// the server — `settings.get`, written by `config.save` — so the terminal editor and
// every browser share one settings file), and the few this browser keeps
// for itself because the editor has no equivalent of them.

import { read, write } from "./store.js";

// What this browser keeps (local storage, under a key naming its shape),
// none of it an editor setting:
// - `show_whitespace`: the editor's whitespace markers are set per kind
//   and position and toggled per buffer; this client's are one switch;
// - `scroll_sync`: the editor's is a command on a pair of splits, not a
//   setting;
// - `zoom`: the browser's text size (the terminal's is the terminal's).
// The window layout is kept elsewhere, by this browser as well
// (session.js). The skin is the editor's configuration's (`web.skin`), and
// with it the theme the page is painted in (skins.js): the editor's own
// `theme` is the terminal's, which this client reads (the Classic skin
// paints in it) and never writes.
const LOCAL_KEY = "fresh-web:local-settings";
/** const DEFAULT_LOCAL: LocalSettings */
const DEFAULT_LOCAL = { show_whitespace: false, scroll_sync: false, zoom: 1 };

// The theme the editor ships as its default (`default_theme_name` in
// fresh-editor-core's config.rs): a configuration naming another chose it.
export const SHIPPED_THEME = "high-contrast";

// Skins that are another's now: Slate Light is Slate's light half.
/** const SKIN_ALIASES: Map<String, String> */
const SKIN_ALIASES = new Map([["slate-light", "slate"]]);
// The skin id `id` stands for.
/** function skinId(id: String) => String */
export function skinId(id) { return SKIN_ALIASES.get(id) ?? id; }

// The skin to keep in a configuration that names none yet (`web.skin`
// unset), from what an older client kept in this browser (`browser`, the
// skin chosen there) and the configuration's `theme`: none to keep while
// both are the defaults. Choosing a theme was choosing how the page looks,
// so a page that showed the plain look (Default, as it was) in a theme of
// the user's own goes on in it: Classic.
/** function firstSkin(browser: String | Null, theme: String) => String | Null */
export function firstSkin(browser, theme) {
  const chosen = browser === null ? null : skinId(browser);
  if ((chosen === null || chosen === "default") && theme !== SHIPPED_THEME) return "classic";
  return chosen;
}

// What this browser kept of the settings.
/** function loadLocal() => LocalSettings */
export function loadLocal() {
  /** const k: LocalSettings | Null */
  const k = read(LOCAL_KEY);
  return k === null ? DEFAULT_LOCAL : { ...DEFAULT_LOCAL, ...k };
}
/** function saveLocal(s: Settings) => Undefined */
export function saveLocal(s) { write(LOCAL_KEY, localOf(s)); }

// The settings as the client uses them: the editor's `e` with this
// browser's `local`.
/** function settingsOf(e: EditorSettings, local: LocalSettings) => Settings */
export function settingsOf(e, local) {
  return {
    flags: {
      auto_close: e.auto_close, auto_save: e.auto_save, highlight_current_line: e.highlight_current_line,
      highlight_occurrences: e.highlight_occurrences, highlight_brackets: e.highlight_brackets, rainbow_brackets: e.rainbow_brackets,
      inlay_hints: e.inlay_hints, preview_tabs: e.preview_tabs, explorer_hidden: e.explorer_hidden,
      explorer_ignored: e.explorer_ignored, show_indent_guides: e.indentation_guide !== "none",
      show_whitespace: local.show_whitespace, scroll_sync: local.scroll_sync,
    },
    auto_save_seconds: e.auto_save_seconds,
    rulers: e.rulers,
    // None or 0: the full width.
    page_width: e.page_width ?? 0,
    keymap: e.keymap,
    theme: e.theme,
    skin: e.skin,
    zoom: local.zoom,
  };
}

// What this browser keeps of settings `s`.
/** function localOf(s: Settings) => LocalSettings */
export function localOf(s) {
  return {
    show_whitespace: s.flags.show_whitespace === true, scroll_sync: s.flags.scroll_sync === true, zoom: s.zoom,
  };
}

// The editor's settings as `s` has them, `was` being the editor's before
// (what `s` cannot say: which kind of indentation guide is on). The theme
// is the editor's as it was: the page's is the skin's.
/** function editorOf(s: Settings, was: EditorSettings) => EditorSettings */
export function editorOf(s, was) {
  const f = s.flags;
  const guides = f.show_indent_guides === true;
  return {
    keymap: s.keymap,
    theme: was.theme,
    auto_close: f.auto_close === true, auto_save: f.auto_save === true, auto_save_seconds: s.auto_save_seconds,
    highlight_current_line: f.highlight_current_line === true, highlight_occurrences: f.highlight_occurrences === true,
    highlight_brackets: f.highlight_brackets === true, rainbow_brackets: f.rainbow_brackets === true,
    indentation_guide: (was.indentation_guide !== "none") === guides ? was.indentation_guide : guides ? "all" : "none",
    inlay_hints: f.inlay_hints === true,
    rulers: s.rulers,
    page_width: s.page_width === 0 && was.page_width === null ? null : s.page_width,
    preview_tabs: f.preview_tabs === true,
    explorer_hidden: f.explorer_hidden === true,
    explorer_ignored: f.explorer_ignored === true,
    skin: s.skin,
  };
}

// Each editor setting as JSON, by name (to compare and to send).
/** function texts(e: EditorSettings) => Dict<String> */
function texts(e) {
  return {
    keymap: JSON.stringify(e.keymap), theme: JSON.stringify(e.theme), auto_close: JSON.stringify(e.auto_close),
    auto_save: JSON.stringify(e.auto_save), auto_save_seconds: JSON.stringify(e.auto_save_seconds),
    highlight_current_line: JSON.stringify(e.highlight_current_line), highlight_occurrences: JSON.stringify(e.highlight_occurrences),
    highlight_brackets: JSON.stringify(e.highlight_brackets), rainbow_brackets: JSON.stringify(e.rainbow_brackets),
    indentation_guide: JSON.stringify(e.indentation_guide), inlay_hints: JSON.stringify(e.inlay_hints),
    rulers: JSON.stringify(e.rulers), page_width: JSON.stringify(e.page_width), preview_tabs: JSON.stringify(e.preview_tabs),
    explorer_hidden: JSON.stringify(e.explorer_hidden), explorer_ignored: JSON.stringify(e.explorer_ignored),
    skin: JSON.stringify(e.skin),
  };
}
// The settings `now` changes from `was`, in the editor's order.
/** function changes(was: EditorSettings, now: EditorSettings) => SettingChange[] */
export function changes(was, now) {
  const a = texts(was);
  return Object.entries(texts(now)).filter(([k, v]) => a[k] !== v).map(([name, json]) => ({ name, json }));
}
