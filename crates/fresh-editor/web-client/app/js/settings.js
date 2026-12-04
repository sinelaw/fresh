// The settings: the editor's (its configuration, read and written through
// the server — `settings.get`, `settings.set` — so the terminal editor and
// every browser share one settings file), and the few this browser keeps
// for itself because the editor has no equivalent of them.

import { read, write } from "./store.js";

// What this browser keeps (local storage, under a key naming its shape),
// none of it an editor setting:
// - `show_whitespace`: the editor's whitespace markers are set per kind
//   and position and toggled per buffer; this client's are one switch;
// - `scroll_sync`: the editor's is a command on a pair of splits, not a
//   setting;
// - `zoom`: the browser's text size (the terminal's is the terminal's);
// - `skin_theme`: a skin's theme (`skin/…`), the skins being this
//   browser's choice and unknown to the terminal editor; none when the
//   theme is the editor's.
// The window layout and the skin chosen are kept elsewhere, by this
// browser as well (session.js, skins.js).
const LOCAL_KEY = "fresh-web:local-settings";
/** const DEFAULT_LOCAL: LocalSettings */
const DEFAULT_LOCAL = { show_whitespace: false, scroll_sync: false, zoom: 1, skin_theme: null };

// The editor's settings as the client starts from before it hears them
// (and when they cannot be asked for): the editor's defaults.
/** const EDITOR_DEFAULTS: EditorSettings */
export const EDITOR_DEFAULTS = {
  keymap: "default", theme: "high-contrast", auto_close: true, auto_save: false, auto_save_seconds: 30,
  highlight_current_line: true, highlight_occurrences: true, highlight_brackets: true, rainbow_brackets: true,
  indentation_guide: "none", inlay_hints: true, rulers: [], page_width: 80, preview_tabs: true,
};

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
      inlay_hints: e.inlay_hints, preview_tabs: e.preview_tabs, show_indent_guides: e.indentation_guide !== "none",
      show_whitespace: local.show_whitespace, scroll_sync: local.scroll_sync,
    },
    auto_save_seconds: e.auto_save_seconds,
    rulers: e.rulers,
    // None or 0: the full width.
    page_width: e.page_width ?? 0,
    keymap: e.keymap,
    theme: local.skin_theme ?? e.theme,
    zoom: local.zoom,
  };
}

// What this browser keeps of settings `s`.
/** function localOf(s: Settings) => LocalSettings */
export function localOf(s) {
  return {
    show_whitespace: s.flags.show_whitespace === true, scroll_sync: s.flags.scroll_sync === true, zoom: s.zoom,
    skin_theme: s.theme.startsWith("skin/") ? s.theme : null,
  };
}

// The editor's settings as `s` has them, `was` being the editor's before
// (what `s` cannot say: its theme when `s` shows a skin's, which kind of
// indentation guide is on).
/** function editorOf(s: Settings, was: EditorSettings) => EditorSettings */
export function editorOf(s, was) {
  const f = s.flags;
  const guides = f.show_indent_guides === true;
  return {
    keymap: s.keymap,
    theme: s.theme.startsWith("skin/") ? was.theme : s.theme,
    auto_close: f.auto_close === true, auto_save: f.auto_save === true, auto_save_seconds: s.auto_save_seconds,
    highlight_current_line: f.highlight_current_line === true, highlight_occurrences: f.highlight_occurrences === true,
    highlight_brackets: f.highlight_brackets === true, rainbow_brackets: f.rainbow_brackets === true,
    indentation_guide: (was.indentation_guide !== "none") === guides ? was.indentation_guide : guides ? "all" : "none",
    inlay_hints: f.inlay_hints === true,
    rulers: s.rulers,
    page_width: s.page_width === 0 && was.page_width === null ? null : s.page_width,
    preview_tabs: f.preview_tabs === true,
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
  };
}
// The settings `now` changes from `was`, in the editor's order.
/** function changes(was: EditorSettings, now: EditorSettings) => SettingChange[] */
export function changes(was, now) {
  const a = texts(was);
  return Object.entries(texts(now)).filter(([k, v]) => a[k] !== v).map(([name, json]) => ({ name, json }));
}
