// The keymap: the editor's own, as the server resolves it (`keymap.get`:
// the active keymap — default, emacs, vscode, … — with the user's
// keybindings over it), its actions run as this client's commands. A key
// does here what it does in the terminal editor, or nothing (an action
// this client has no command for); the client's own commands, which the
// editor has no action for, keep their keys where the editor binds none;
// the user's own bindings (made in the keybinding editor, kept in this
// browser) come over everything.
//
// Keys are named as `keyName` (app.js) names a key press: "C-S-k", "M-Up",
// "F12", "Space"; a chord is its keys with spaces between ("C-x C-s").

import { found } from "./maybe.js";

// Each editor action this client has a command for (the action's name in
// src/input/keybindings.rs, then the command's id). `menu_open` and the
// bookmarks' actions carry what they act on: see `commandOf`.
/** const ACTIONS: Map<String, String> */
export const ACTIONS = new Map([
  // Editing.
  ["insert_newline", "edit.newline"], ["insert_tab", "edit.indent"], ["dedent_selection", "edit.dedent"],
  ["delete_backward", "edit.backspace"], ["delete_forward", "edit.delete"],
  ["delete_word_backward", "edit.deleteWordBack"], ["delete_word_forward", "edit.deleteWordForward"],
  ["delete_line", "edit.deleteLine"], ["delete_to_line_end", "edit.killLine"], ["duplicate_line", "edit.duplicateLine"],
  ["transpose_chars", "edit.transposeChars"], ["move_line_up", "edit.moveLineUp"], ["move_line_down", "edit.moveLineDown"],
  ["to_upper_case", "edit.upperCase"], ["to_lower_case", "edit.lowerCase"], ["sort_lines", "edit.sortLines"],
  ["trim_trailing_whitespace", "edit.trimTrailing"], ["toggle_comment", "edit.toggleComment"], ["set_mark", "edit.setMark"],
  ["undo", "edit.undo"], ["redo", "edit.redo"], ["copy", "edit.copy"], ["cut", "edit.cut"], ["paste", "edit.paste"],
  ["remove_secondary_cursors", "edit.escape"], ["insert_line_below", "edit.insertLineBelow"],
  // Moving.
  ["move_left", "cursor.left"], ["move_left_in_line", "cursor.leftInLine"], ["move_right", "cursor.right"], ["move_up", "cursor.up"], ["move_down", "cursor.down"],
  ["move_word_left", "cursor.wordLeft"], ["move_word_right", "cursor.wordRight"], ["move_word_end", "cursor.wordEnd"],
  ["move_line_start", "cursor.lineStart"], ["smart_home", "cursor.home"], ["move_line_end", "cursor.end"],
  ["move_page_up", "cursor.pageUp"], ["move_page_down", "cursor.pageDown"],
  ["move_document_start", "cursor.docStart"], ["move_document_end", "cursor.docEnd"],
  ["move_to_paragraph_up", "cursor.paragraphUp"], ["move_to_paragraph_down", "cursor.paragraphDown"],
  ["goto_matching_bracket", "cursor.matchingBracket"], ["add_cursor_above", "cursor.addAbove"], ["add_cursor_below", "cursor.addBelow"],
  // Selecting.
  ["select_left", "select.left"], ["select_right", "select.right"], ["select_up", "select.up"], ["select_down", "select.down"],
  ["select_word_left", "select.wordLeft"], ["select_word_right", "select.wordRight"], ["select_word_end", "select.wordEnd"],
  ["select_line_start", "select.lineStart"], ["select_smart_home", "select.home"], ["select_line_end", "select.end"],
  ["select_document_start", "select.docStart"], ["select_document_end", "select.docEnd"],
  ["select_page_up", "select.pageUp"], ["select_page_down", "select.pageDown"],
  ["select_to_paragraph_up", "select.paragraphUp"], ["select_to_paragraph_down", "select.paragraphDown"],
  ["select_all", "select.all"], ["select_line", "select.line"], ["expand_line_selection", "select.line"], ["expand_selection", "select.expand"],
  ["block_select_left", "select.blockLeft"], ["block_select_right", "select.blockRight"], ["block_select_up", "select.blockUp"], ["block_select_down", "select.blockDown"],
  ["add_cursor_next_match", "select.nextOccurrence"],
  // Files.
  ["save", "file.save"], ["save_as", "file.saveAs"], ["save_all", "file.saveAll"], ["new", "file.new"], ["open", "palette.files"],
  ["recent_files", "file.recent"], ["switch_project", "workspace.switchProject"], ["revert", "file.revert"], ["recover_unsaved_buffer", "file.recoverUnsaved"], ["toggle_read_only", "file.toggleReadOnly"],
  ["set_language", "file.language"], ["set_encoding", "file.encoding"], ["reload_with_encoding", "file.encoding"], ["set_line_ending", "file.lineEnding"],
  // Tabs, splits and the view.
  ["close", "view.closeTab"], ["close_tab", "view.closeTab"], ["next_buffer", "view.nextTab"], ["prev_buffer", "view.prevTab"],
  ["split_horizontal", "view.splitDown"], ["split_vertical", "view.splitRight"], ["close_split", "view.closeSplit"],
  ["next_split", "view.nextSplit"], ["prev_split", "view.prevSplit"], ["toggle_maximize_split", "view.maximizeSplit"],
  ["scroll_up", "view.scrollUp"], ["recenter", "view.recenter"], ["scroll_down", "view.scrollDown"], ["focus_editor", "view.focusEditor"],
  ["toggle_line_wrap", "view.toggleWrap"], ["toggle_line_wrap_current_buffer", "view.toggleWrap"],
  ["toggle_line_numbers", "view.toggleLineNumbers"], ["toggle_line_numbers_current_buffer", "view.toggleLineNumbers"],
  ["toggle_current_line_highlight", "view.toggleCurrentLine"], ["toggle_occurrence_highlight", "view.toggleOccurrences"],
  ["toggle_whitespace_indicators", "view.toggleWhitespace"], ["toggle_indentation_guide_current_buffer", "view.toggleIndentGuides"],
  ["toggle_scroll_sync", "view.toggleScrollSync"], ["add_ruler", "view.addRuler"], ["remove_ruler", "view.removeRulers"],
  ["toggle_fold", "fold.toggle"], ["navigate_back", "go.back"], ["navigate_forward", "go.forward"],
  // The palette and search.
  ["command_palette", "palette.commands"], ["quick_open", "palette.commands"], ["quick_open_files", "palette.files"],
  ["quick_open_buffers", "palette.buffers"], ["goto_line", "palette.line"],
  ["search", "search.find"], ["find_in_selection", "search.findInSelection"], ["find_next", "search.findNext"], ["find_previous", "search.findPrevious"],
  ["find_selection_next", "search.findSelectionNext"], ["find_selection_previous", "search.findSelectionPrevious"],
  ["clear_search", "search.clear"], ["replace", "search.replace"], ["query_replace", "search.queryReplace"],
  // Language servers.
  ["jump_to_next_error", "lsp.nextDiagnostic"], ["jump_to_previous_error", "lsp.prevDiagnostic"],
  ["lsp_completion", "lsp.completion"], ["lsp_goto_definition", "lsp.definition"], ["lsp_references", "lsp.references"],
  ["lsp_implementation", "lsp.implementation"], ["lsp_rename", "lsp.rename"], ["lsp_hover", "lsp.hover"],
  ["lsp_signature_help", "lsp.signatureHelp"], ["lsp_code_actions", "lsp.codeActions"], ["lsp_restart", "lsp.restart"],
  ["lsp_stop", "lsp.stop"], ["toggle_inlay_hints", "lsp.toggleInlayHints"], ["format_buffer", "lsp.format"], ["show_lsp_status", "lsp.status"],
  // Panels, terminals, macros and the rest.
  ["toggle_file_explorer", "explorer.toggle"], ["focus_file_explorer", "explorer.focus"], ["toggle_dock_focus", "orchestrator.focus"],
  ["open_terminal", "terminal.new"], ["open_terminal_in_dock", "terminal.toggle"], ["restart_terminal", "terminal.restart"],
  ["send_selection_to_terminal", "terminal.sendSelection"],
  ["play_last_macro", "macro.playLast"], ["stop_macro_recording", "macro.stop"], ["list_macros", "macro.list"],
  ["prompt_record_macro", "macro.record"], ["prompt_play_macro", "macro.play"],
  ["keyboard_shortcuts", "keys.editor"], ["open_keybinding_editor", "keys.editor"], ["show_status_log", "help.log"], ["show_help", "help.manual"],
  ["select_theme", "skin.select"], ["open_settings", "settings.open"], ["menu_activate", "menu.open"], ["workspace_trust_trust", "workspace.trust"], ["workspace_trust_prompt", "workspace.trustPrompt"],
]);
// The commands an action runs, for `isEditorCommand`.
const TARGETS = new Set(ACTIONS.values());

// The client's own commands' keys: commands the editor has no action for,
// each key used where the editor's keymap binds nothing.
/** const WEB_KEYS: Dict<String> */
export const WEB_KEYS = {
  "C-M-t": "skin.next", "C-S-l": "select.allOccurrences", "C-M-Left": "select.shrink",
  "M-q": "workspace.next", "M-S-q": "workspace.previous",
  "C-=": "view.zoomIn", "C-+": "view.zoomIn", "C--": "view.zoomOut", "C-0": "view.zoomReset",
};
// The clipboard's keys are the browser's own: bound to the clipboard's
// commands, they are left to its copy, cut and paste events (which do the
// work) and only shown as the commands' keys.
/** const CLIPBOARD_KEYS: Dict<String> */
export const CLIPBOARD_KEYS = { "C-x": "edit.cut", "C-c": "edit.copy", "C-v": "edit.paste" };

// The editor's named keys as `keyName` names them.
const NAMED = new Map([
  ["left", "Left"], ["right", "Right"], ["up", "Up"], ["down", "Down"], ["home", "Home"], ["end", "End"],
  ["pageup", "PageUp"], ["pagedown", "PageDown"], ["enter", "Enter"], ["tab", "Tab"], ["backspace", "Backspace"],
  ["delete", "Delete"], ["insert", "Insert"], ["escape", "Esc"], ["space", "Space"],
]);
// The editor's modifier prefixes, and the one each is here (none: a
// browser cannot tell it from another: Super is Ctrl's key here, so its
// bindings are left out).
const PREFIXES = [["Super-", ""], ["Meta-", ""], ["H-", ""], ["C-", "C"], ["M-", "M"], ["S-", "S"]];

// A key in the editor's compact syntax ("C-S-left", "M-S-<", "f12",
// "backtab") as `keyName` names its press ("C-S-Left", "M-<", "F12",
// "S-Tab"): a list of at most one (none for a key this client cannot read).
/** function webKey(key: String) => String[] */
export function webKey(key) {
  /** const mods: Set<String> */
  const mods = new Set();
  let rest = key;
  for (let peeled = true; peeled;) {
    peeled = false;
    for (const [p, m] of PREFIXES) {
      if (rest.startsWith(p) && rest.length > p.length) {
        if (m === "") return [];
        mods.add(m);
        rest = rest.slice(p.length);
        peeled = true;
      }
    }
  }
  let name = found(NAMED.get(rest)).at(0) ?? rest;
  if (rest === "backtab") { name = "Tab"; mods.add("S"); }
  const fkey = /^f(\d+)$/.exec(rest);
  if (fkey !== null) name = `F${fkey[1]}`;
  if (name.length > 1 && !NAMED.has(rest) && rest !== "backtab" && fkey === null) return [];
  if (name.length === 1) name = name.toLowerCase();
  // A shifted character is named by the character ("M-<", not "M-S-<"),
  // as a key press is.
  const shift = mods.has("S") && (name.length > 1 || /[a-z0-9]/.test(name));
  return [(mods.has("C") ? "C-" : "") + (mods.has("M") ? "M-" : "") + (shift ? "S-" : "") + name];
}
// A chord's keys as `webKey` names each, joined by spaces (none: one of
// them cannot be read).
/** function webKeys(keys: String) => String[] */
export function webKeys(keys) {
  const each = keys.split(" ").map(webKey);
  return each.every((k) => k.length === 1) ? [each.map((k) => k[0]).join(" ")] : [];
}

// The command a binding's action runs here (a list of at most one: none
// when this client has no command for it). An action that is not one of
// the editor's own is a plugin's, as the editor reads it
// (`Action::PluginAction`): the command of the plugin that registered a
// handler of that name (`pluginActions`, handler -> command: what
// `registerCommand` registered, as the editor's plugin runtime keeps its
// `registered_actions`).
/** function commandOf(b: EditorBinding, pluginActions: Map<String, String>) => String[] */
export function commandOf(b, pluginActions) {
  const arg = (k) => { const v = b.args[k]; return typeof v === "string" ? [v] : []; };
  if (b.action === "menu_open") return arg("name").map((n) => `menu.${n.toLowerCase()}`);
  if (b.action === "set_bookmark") return arg("char").filter((c) => /^\d$/.test(c)).map((c) => `bookmark.set${c}`);
  if (b.action === "jump_to_bookmark") return arg("char").filter((c) => /^\d$/.test(c)).map((c) => `bookmark.jump${c}`);
  const own = found(ACTIONS.get(b.action));
  return own.length > 0 ? own : found(pluginActions.get(b.action));
}
// The editor's action command `id` runs, as a binding in its keymap names
// it (`commandOf` the other way): one of its own, or a plugin's handler (a
// list of at most one: none for a command of this page's own, or a menu's
// or a bookmark's, whose action takes args).
/** function actionOf(id: String, pluginActions: Map<String, String>) => String[] */
export function actionOf(id, pluginActions) {
  const own = [...ACTIONS].filter(([, c]) => c === id).map(([a]) => a);
  const plugin = [...pluginActions].filter(([, c]) => c === id).map(([a]) => a);
  return [...own, ...plugin].slice(0, 1);
}
// Whether command `id` is an editor action's here (its keys are the
// editor's, then): one of its own, or a plugin's action.
/** function isEditorCommand(id: String, pluginActions: Map<String, String>) => Boolean */
export function isEditorCommand(id, pluginActions) {
  return TARGETS.has(id) || [...pluginActions.values()].includes(id) || /^menu\.[a-z]+$/.test(id) || /^bookmark\.(set|jump)\d$/.test(id);
}

// The effective keymap, both ways (Bindings): key -> command (what a key
// runs: the clipboard's keys left out), command -> its keys in the
// keymap's order (what menus, the palette and the keybinding editor show:
// the first is the one shown), and the keys that begin a chord (each waits
// for the next key). It is the editor's (`editor`, its plugins' actions
// run as `pluginActions` names their commands), the client's own
// commands' keys (`WEB_KEYS` and the plugins', `plugins`) where the editor
// binds nothing, then the user's own (`user`).
/** function bindingsOf(
 *   editor: EditorKeymap,
 *   pluginActions: Map<String, String>,
 *   plugins: Map<String, String>,
 * ) => Bindings */
export function bindingsOf(editor, pluginActions, plugins) {
  /** const all: Map<String, String> */
  const all = new Map();
  // The keys the editor binds, to something here or not, and the keys its
  // chords begin with: the client's own keys stay off them.
  /** const taken: Set<String> */
  const taken = new Set();
  /** const prefixes: Set<String> */
  const prefixes = new Set();
  for (const b of editor.bindings) {
    for (const k of webKeys(b.keys)) {
      if (taken.has(k)) continue;
      taken.add(k);
      const keys = k.split(" ");
      for (let i = 1; i < keys.length; i++) prefixes.add(keys.slice(0, i).join(" "));
      for (const c of commandOf(b, pluginActions)) all.set(k, c);
    }
  }
  for (const [k, c] of [...Object.entries(WEB_KEYS), ...plugins]) {
    if (!isEditorCommand(c, pluginActions) && !taken.has(k) && !prefixes.has(k) && !all.has(k)) all.set(k, c);
  }
  /** const byKey: Map<String, String> */
  const byKey = new Map();
  /** const byCommand: Map<String, String[]> */
  const byCommand = new Map();
  for (const [k, c] of all) {
    byCommand.set(c, [...(byCommand.get(c) ?? []), k]);
    if (CLIPBOARD_KEYS[k] !== c) byKey.set(k, c);
  }
  return { byKey, byCommand, prefixes };
}

// How a key's modifiers are written for people.
const MODIFIERS = new Map([["C", "Ctrl"], ["M", "Alt"], ["S", "Shift"]]);
// A key as menus show it ("C-S-p": Ctrl+Shift+P; a chord, "C-x C-s":
// Ctrl+X Ctrl+S): a list of at most one (none for what is not a key's
// name).
/** function keyText(k: String) => String[] */
export function keyText(k) {
  const each = k.split(" ").map(pressText);
  return each.every((t) => t.length === 1) ? [each.map((t) => t[0]).join(" ")] : [];
}
/** function pressText(k: String) => String[] */
function pressText(k) {
  const m = /^((?:[CMS]-)*)(.+)$/.exec(k);
  if (m === null) return [];
  const key = m[2].length === 1 ? m[2].toUpperCase() : m[2];
  return [[...m[1].split("-").filter(Boolean).map((x) => MODIFIERS.get(x) ?? x), key].join("+")];
}

