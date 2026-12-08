// Themes: the editor's own themes (served by the server, `theme.list` /
// `theme.get`, fully resolved) mapped onto the page's colour variables.
// Every theme sets every variable (`VARS`), so a theme styles the whole UI
// and switching back restores exactly what the previous one replaced. The
// picker previews live; the choice is the editor's `theme` setting (a
// skin's theme, which the editor does not know, is kept in the browser).

import { NAMED } from "../js/highlight.js";
import * as fresh from "../js/api.js";

// A theme colour as the server sends it (src/themes.rs): a colour's name,
// "#rrggbb" or "Default", or {color, modifier} holding one.
/** type ThemeColor = String | {color: String} */
// Colours as the page's variables are made from them.
/** type Rgb = Number[] */
// The page's own two colours; the others are mixed from them.
/** type Page = {bg: Rgb, fg: Rgb} */
// A theme key's colour, or the page's `fallback` one where it has none.
/** type KeyColor = (String, "fg" | "bg") => Rgb */

// A theme colour as [r, g, b], or null for "Default" (the terminal's own
// colour) or one that names none.
/** function rgb(def: ThemeColor | Null | Undefined) => Rgb | Null */
function rgb(def) {
  if (def == null) return null;
  return named(typeof def === "string" ? def : def.color);
}

// A colour name or "#rgb" / "#rrggbb" as [r, g, b].
/** function named(def: String) => Rgb | Null */
function named(def) {
  const hex = def.startsWith("#") ? def : NAMED[def.toLowerCase()];
  if (!hex) return null;
  const n = hex.length === 4 ? [...hex.slice(1)].map((c) => parseInt(c + c, 16)) : [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16));
  return n.some(Number.isNaN) ? null : n;
}
const mix = (a, b, t) => a.map((x, i) => Math.round(x * (1 - t) + b[i] * t));
const hex = (c) => "#" + c.map((x) => x.toString(16).padStart(2, "0")).join("");
const luminance = ([r, g, b]) => (0.2126 * r + 0.7152 * g + 0.0722 * b) / 255;

// Each variable from the theme's keys. A "Default" colour (the terminal's
// own) is the editor's background or foreground; the few the editor has no
// key for are mixed from the ones it has.
/** const VARS: Dict<(KeyColor, Page) => Rgb> */
const VARS = {
  // The page
  "--bg": (k) => k("editor.bg", "bg"),
  "--fg": (k) => k("editor.fg", "fg"),
  "--muted": (k, c) => mix(c.fg, c.bg, 0.4),
  "--faint": (k) => k("editor.line_number_fg", "fg"),
  "--border": (k, c) => mix(c.fg, c.bg, 0.82),
  "--panel": (k, c) => mix(k("ui.file_explorer_bg", "bg"), c.fg, 0.04),
  "--accent": (k) => k("ui.menu_highlight_bg", "fg"),
  "--on-accent": (k) => k("ui.menu_highlight_fg", "bg"),
  "--emphasis": (k) => k("ui.help_key_fg", "fg"),
  "--link": (k) => k("diagnostic.info_fg", "fg"),
  "--status-bg": (k) => k("ui.status_bar_bg", "bg"),
  "--status-fg": (k) => k("ui.status_bar_fg", "fg"),
  "--control-bg": (k) => k("ui.menu_bg", "bg"),
  "--control-fg": (k) => k("ui.menu_fg", "fg"),
  "--hover-bg": (k) => k("ui.menu_hover_bg", "bg"),
  "--sel-bg": (k) => k("ui.popup_selection_bg", "bg"),
  "--sel-fg": (k) => k("ui.popup_selection_fg", "fg"),
  "--sel-inactive-bg": (k, c) => mix(k("ui.popup_selection_bg", "bg"), c.bg, 0.5),
  "--popup-bg": (k) => k("ui.popup_bg", "bg"),
  "--popup-fg": (k) => k("ui.popup_text_fg", "fg"),
  "--popup-border": (k) => k("ui.popup_border_fg", "fg"),
  "--terminal-bg": (k) => k("ui.terminal_bg", "bg"),
  "--terminal-fg": (k) => k("ui.terminal_fg", "fg"),
  // The text
  "--caret": (k) => k("editor.cursor", "fg"),
  "--selection": (k) => k("editor.selection_bg", "bg"),
  "--current-line": (k) => k("editor.current_line_bg", "bg"),
  "--occurrence": (k) => k("ui.semantic_highlight_bg", "bg"),
  "--bracket-match": (k) => k("editor.bracket_match_fg", "fg"),
  "--bracket-rainbow-1": (k) => k("editor.bracket_rainbow_1", "fg"),
  "--bracket-rainbow-2": (k) => k("editor.bracket_rainbow_2", "fg"),
  "--bracket-rainbow-3": (k) => k("editor.bracket_rainbow_3", "fg"),
  "--bracket-rainbow-4": (k) => k("editor.bracket_rainbow_4", "fg"),
  "--bracket-rainbow-5": (k) => k("editor.bracket_rainbow_5", "fg"),
  "--bracket-rainbow-6": (k) => k("editor.bracket_rainbow_6", "fg"),
  "--whitespace": (k) => k("editor.whitespace_indicator_fg", "fg"),
  "--ruler": (k) => k("editor.ruler_bg", "bg"),
  "--match-bg": (k) => k("search.match_bg", "bg"),
  "--match-fg": (k) => k("search.match_fg", "fg"),
  "--match-current-bg": (k) => k("search.current_match_bg", "bg"),
  "--match-current-fg": (k) => k("search.current_match_fg", "fg"),
  "--search-scope-bg": (k, c) => mix(k("editor.selection_bg", "bg"), c.bg, 0.55),
  "--code-bg": (k) => k("ui.inline_code_bg", "bg"),
  "--tour-step-bg": (k) => k("ui.tour_step_bg", "bg"),
  "--diff-add-bg": (k) => k("editor.diff_add_bg", "bg"),
  "--diff-remove-bg": (k) => k("editor.diff_remove_bg", "bg"),
  "--diff-modify-bg": (k) => k("editor.diff_modify_bg", "bg"),
  "--diff-add-highlight-bg": (k) => k("editor.diff_add_highlight_bg", "bg"),
  "--diff-remove-highlight-bg": (k) => k("editor.diff_remove_highlight_bg", "bg"),
  "--tab-active-fg": (k) => k("ui.tab_active_fg", "fg"),
  "--tab-active-bg": (k) => k("ui.tab_active_bg", "bg"),
  "--tab-inactive-fg": (k) => k("ui.tab_inactive_fg", "fg"),
  "--tab-inactive-bg": (k) => k("ui.tab_inactive_bg", "bg"),
  "--conflict-ours-bg": (k) => k("editor.conflict_ours_bg", "bg"),
  "--conflict-base-bg": (k) => k("editor.conflict_base_bg", "bg"),
  "--conflict-theirs-bg": (k) => k("editor.conflict_theirs_bg", "bg"),
  "--git-added": (k) => k("ui.file_status_added_fg", "fg"),
  "--git-modified": (k) => k("ui.file_status_modified_fg", "fg"),
  "--git-deleted": (k) => k("ui.file_status_deleted_fg", "fg"),
  // Syntax
  "--syntax-keyword": (k) => k("syntax.keyword", "fg"),
  "--syntax-string": (k) => k("syntax.string", "fg"),
  "--syntax-comment": (k) => k("syntax.comment", "fg"),
  "--syntax-function": (k) => k("syntax.function", "fg"),
  "--syntax-type": (k) => k("syntax.type", "fg"),
  "--syntax-variable": (k) => k("syntax.variable", "fg"),
  "--syntax-constant": (k) => k("syntax.constant", "fg"),
  "--syntax-number": (k) => k("syntax.number", "fg"),
  "--syntax-operator": (k) => k("syntax.operator", "fg"),
  "--syntax-punctuation": (k) => k("syntax.punctuation_delimiter", "fg"),
  "--syntax-punctuation-bracket": (k) => k("syntax.punctuation_bracket", "fg"),
  "--syntax-punctuation-delimiter": (k) => k("syntax.punctuation_delimiter", "fg"),
  "--syntax-property": (k) => k("syntax.property", "fg"),
  "--syntax-attribute": (k) => k("syntax.attribute", "fg"),
  "--syntax-variable-builtin": (k) => k("syntax.variable_builtin", "fg"),
  // Diagnostics
  "--error": (k) => k("diagnostic.error_fg", "fg"),
  "--warning": (k) => k("diagnostic.warning_fg", "fg"),
  "--info": (k) => k("diagnostic.info_fg", "fg"),
  "--hint": (k) => k("diagnostic.hint_fg", "fg"),
};

// A theme file (as `theme.get` serves it) as {"--var": css} for every
// variable.
// A theme file as `theme.get` serves it: its sections ("editor", "ui",
// "syntax"…) of colours by name.
/** type ThemeFile = Dict<Dict<ThemeColor>> */

// The colour at "section.name" in `theme`.
/** function colorAt(theme: ThemeFile, key: String) => Rgb | Null */
function colorAt(theme, key) {
  const dot = key.indexOf(".");
  const section = theme[key.slice(0, dot)];
  return section ? rgb(section[key.slice(dot + 1)]) : null;
}

// A theme file as {"--var": css} for every variable.
/** function themeVars(theme: ThemeFile) => Dict<String> */
export function themeVars(theme) {
  // The page's own colours first: "Default" for those is the terminal's,
  // which xterm draws as white on black.
  /** const c: Page */
  const c = { bg: colorAt(theme, "editor.bg") ?? [0, 0, 0], fg: colorAt(theme, "editor.fg") ?? [255, 255, 255] };
  /** const k: KeyColor */
  const k = (key, fallback) => colorAt(theme, key) ?? (fallback === "fg" ? c.fg : c.bg);
  /** const out: Dict<String> */
  const out = {};
  for (const [name, f] of Object.entries(VARS)) out[name] = hex(f(k, c));
  // The active buffer's file in the explorer: the cursor's colour where
  // the theme names none, as the editor's loader has it.
  out["--explorer-current-fg"] = hex(colorAt(theme, "ui.file_explorer_current_fg") ?? k("editor.cursor", "fg"));
  out["--shadow"] = luminance(c.bg) > 0.5 ? "rgba(0,0,0,.18)" : "rgba(0,0,0,.5)";
  return out;
}

export function activate(app) {
  // Each theme as window `win`'s host has it (a user's theme is in its
  // configuration), asked once.
  /** const cache: Map<String, Promise<Dict<String>>> */
  const cache = new Map();
  /** const load: (WindowId, String) => Promise<Dict<String>> */
  const load = (win, key) => {
    const at = `${win}\0${key}`;
    const known = cache.get(at);
    if (known !== undefined) return known;
    const asked = fresh.theme(app, win, key).then(themeVars);
    cache.set(at, asked);
    return asked;
  };
  // The theme shown: the settings' (chosen last, kept with them).
  let current = fresh.settings(app).theme;
  // Applying in order: a slow fetch for an earlier preview never lands
  // after a later one.
  let shown = Promise.resolve(undefined);
  // (Of the window shown as it is asked.)
  const show = (key) => { const win = fresh.windowId(app); return (shown = shown.then(() => load(win, key)).then((vars) => fresh.setTheme(app, key, vars)).catch((e) => fresh.message(app, `Theme ${key}: ${fresh.errorText(e)}`))); };
  const choose = (key) => {
    current = key;
    fresh.settings(app).theme = key;
    fresh.saveSettings(app);
    return show(key);
  };
  fresh.on(app, "app.ready", () => { choose(fresh.settings(app).theme); });
  // A theme chosen by another part of the client: a skin's editor theme
  // comes with the skin when it is picked.
  fresh.registerWith(app, "theme.use", { title: "Use Theme", hidden: true, run: async (key) => { for (const k of fresh.found(key)) await choose(k); } });
  fresh.register(app, "theme.select", {
    title: "Select Theme…",
    hidden: false,
    run: async () => {
      const win = fresh.windowId(app);
      const themes = await fresh.themes(app, win);
      // (Listed once another window is shown: nothing is offered there.)
      if (fresh.windowId(app) !== win) return;
      const before = current;
      fresh.pick(app, {
        title: "Theme",
        value: "",
        items: themes.map((t) => ({ label: t.name, detail: t.key === current ? "current" : "", value: t.key })),
        start: Math.max(0, themes.findIndex((t) => t.key === current)),
        onChange: (it) => { show(it.value); },
        onAccept: (it) => { choose(it.value); },
        onCancel: () => { show(before); },
      });
    },
  });
}
