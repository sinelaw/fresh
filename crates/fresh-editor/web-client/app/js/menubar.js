// The menu bar: File, Edit, View, Selection, Go, LSP, Explorer, Help, as in
// the editor. Its rows are commands from the registry (a row whose command
// no plugin registered is left out), shown with their keys and, for
// toggles, a check read when the menu opens. Plugins add rows with
// `fresh.addMenuItem(app, menu, row)` (api.js).
//
// The mouse: a title opens its menu, moving onto another title switches to
// it. The keyboard: F10 opens the first menu, and each menu has a command
// that opens it (`menu.file`, …), which the keymap binds (app.js: Alt and
// the title's letter); Left and Right past a menu's edge move to the next
// title's.

/** import type { Chrome } from "./chrome.js" */
import { menuSpec, anchorUnder, boxOf, actionOf, submenu, SEPARATOR } from "./menu.js";

import { listOf, found } from "./maybe.js";

// A menu bar row: a command (its label, keys and, for a toggle, the check
// `checked(app)` reads when the menu opens; none given: the command's
// own; and the editor's menu context key that enables it, `when`: none,
// always), a submenu, or a separator.
// A toggle's check: a setting (on when true), a piece of the editor's
// state (MenuBar.state), a plugin's own reader (MenuBar.addToggle), or
// one of the editor's menu context keys (a plugin's `checkbox`), each by
// its name.
/** type Check = {kind: "setting" | "state" | "read" | "context", name: String} */
/** type MenuRow =
 *   | {kind: "command", command: String, label: String | Null, checked: Check | Null, when: String | Null}
 *   | {kind: "submenu", label: String, items: MenuRow[]}
 *   | {kind: "separator"} */
/** function rowOf(command: String, label: String | Null, checked: Check | Null) => MenuRow */
function rowOf(command, label, checked) { return { kind: "command", command, label, checked, when: null }; }
// A plugin's row (`addMenuItem`): checked while the editor's menu context
// key `checkbox` is on, enabled while `when` is (none: plain, always).
/** function pluginRow(
 *   command: String,
 *   label: String,
 *   checkbox: String | Null,
 *   when: String | Null,
 * ) => MenuRow */
export function pluginRow(command, label, checkbox, when) {
  return { kind: "command", command, label, checked: checkbox === null ? null : { kind: "context", name: checkbox }, when };
}
/** function cmd(command: String, label: String | Null) => MenuRow */
export function cmd(command, label) { return rowOf(command, label, null); }
/** function check(command: String, label: String, checked: Check) => MenuRow */
function check(command, label, checked) { return rowOf(command, label, checked); }
// A plugin's toggle row: checked by the reader its plugin registers for
// its command (MenuBar.setCheck).
/** function toggle(command: String, label: String) => MenuRow */
function toggle(command, label) { return check(command, label, { kind: "read", name: command }); }
/** function sub(label: String, items: MenuRow[]) => MenuRow */
function sub(label, items) { return { kind: "submenu", label, items }; }
/** const SEP: MenuRow */
export const SEP = { kind: "separator" };
// The editor's markdown_compose plugin's compose toggle (its handler, as
// the plugin's commands are named here).
/** const COMPOSE_TOGGLE: String */
export const COMPOSE_TOGGLE = "markdown_compose.markdownToggleCompose";
/** function setting(key: String) => Check */
function setting(key) { return { kind: "setting", name: key }; }
/** function state(name: String) => Check */
function state(name) { return { kind: "state", name }; }

// A menu bar menu: its title and its rows.
/** type MenuDef = {label: String, items: MenuRow[]} */
/** function menuOf(label: String, items: MenuRow[]) => MenuDef */
function menuOf(label, items) { return { label, items }; }
// The command that opens menu `m` ("menu.file").
/** function openerOf(m: MenuDef) => String */
function openerOf(m) { return `menu.${m.label.toLowerCase()}`; }
// The rows of menu `i`.
/** function rowsOf(menus: MenuDef[], i: Number) => MenuRow[] */
function rowsOf(menus, i) { return menus[i].items; }
// The menus with `row` at the end of menu `label` (a new menu when there
// is none by that name).
/** function withRow(menus: MenuDef[], label: String, row: MenuRow) => MenuDef[] */
function withRow(menus, label, row) {
  return menus.some((m) => m.label === label)
    ? menus.map((m) => (m.label === label ? menuOf(m.label, [...m.items, row]) : m))
    : [...menus, menuOf(label, [row])];
}
// A submenu row's rows (null for another row).
/** function subRows(r: MenuRow) => MenuRow[] | Null */
function subRows(r) { return r.kind === "submenu" ? r.items : null; }
// A command row's parts (null for another row).
/** function commandRow(r: MenuRow) => {
 *   command: String,
 *   label: String | Null,
 *   checked: Check | Null,
 *   when: String | Null,
 * } | Null */
function commandRow(r) { return r.kind === "command" ? { command: r.command, label: r.label, checked: r.checked, when: r.when } : null; }
/** function subLabel(r: MenuRow) => String */
function subLabel(r) { return r.kind === "submenu" ? r.label : ""; }
const MENUS = [
  menuOf("File", [
    cmd("file.new", "New File"),
    cmd("palette.files", "Open File…"),
    cmd("file.recent", "Open Recent…"),
    cmd("workspace.switchProject", "Switch Project…"),
    SEP,
    cmd("file.save", "Save"),
    cmd("file.saveAs", "Save As…"),
    cmd("file.saveAll", "Save All"),
    cmd("file.revert", "Revert File"),
    cmd("file.recoverUnsaved", "Recover Unsaved Buffer…"),
    SEP,
    cmd("file.language", "Set Language…"),
    cmd("file.encoding", "Set Encoding…"),
    cmd("file.lineEnding", "Set Line Ending…"),
    check("file.toggleReadOnly", "Read-Only", state("readOnly")),
    SEP,
    cmd("view.closeTab", "Close Tab"),
    cmd("view.closeAllTabs", "Close All Tabs"),
    SEP,
    cmd("workspace.trust", "Trust Workspace"),
  ]),
  menuOf("Edit", [
    cmd("edit.undo", "Undo"),
    cmd("edit.redo", "Redo"),
    SEP,
    cmd("edit.cut", "Cut"),
    cmd("edit.copy", "Copy"),
    cmd("edit.paste", "Paste"),
    SEP,
    cmd("search.find", "Find…"),
    cmd("search.replace", "Replace…"),
    cmd("search.findInSelection", "Find in Selection…"),
    cmd("search.queryReplace", "Query Replace…"),
    cmd("search.findNext", "Find Next"),
    cmd("search.findPrevious", "Find Previous"),
    SEP,
    cmd("edit.deleteLine", "Delete Line"),
    cmd("edit.duplicateLine", "Duplicate Line"),
    cmd("edit.moveLineUp", "Move Line Up"),
    cmd("edit.moveLineDown", "Move Line Down"),
    cmd("edit.toggleComment", "Toggle Comment"),
    cmd("lsp.format", "Format Document"),
    cmd("lsp.formatSelection", "Format Selection"),
    sub("Transform", [
      cmd("edit.upperCase", "Uppercase"), cmd("edit.lowerCase", "Lowercase"),
      cmd("edit.sortLines", "Sort Lines"), cmd("edit.trimTrailing", "Trim Trailing Whitespace"),
      cmd("edit.transposeChars", "Transpose Characters"), cmd("edit.transposeLines", "Transpose Lines"),
    ]),
    sub("Macros", [
      cmd("macro.record", "Record Macro…"), cmd("macro.stop", "Stop Recording"),
      cmd("macro.playLast", "Play Last Macro"), cmd("macro.play", "Play Macro…"),
      cmd("macro.list", "List Macros"),
    ]),
    SEP,
    sub("Settings", [
      cmd("settings.open", "All Settings…"),
      SEP,
      check("settings.autoSave", "Auto Save", setting("auto_save")),
      check("settings.autoClose", "Auto Close Brackets", setting("auto_close")),
      check("settings.previewTabs", "Preview Tabs", setting("preview_tabs")),
    ]),
    cmd("keys.editor", "Keyboard Shortcuts"),
  ]),
  menuOf("View", [
    cmd("palette.commands", "Command Palette…"),
    SEP,
    toggle("explorer.toggle", "File Explorer"),
    check("terminal.toggle", "Terminal", state("terminal")),
    cmd("diagnostics_panel.toggle_diagnostics_panel", "Diagnostics"),
    SEP,
    check("view.toggleLineNumbers", "Line Numbers", state("lineNumbers")),
    check("view.toggleWrap", "Line Wrap", state("wrap")),
    check("view.toggleWhitespace", "Whitespace", setting("show_whitespace")),
    check("view.toggleCurrentLine", "Current Line", setting("highlight_current_line")),
    check("view.toggleOccurrences", "Occurrences", setting("highlight_occurrences")),
    check("view.toggleIndentGuides", "Indentation Guides", setting("show_indent_guides")),
    check("view.toggleBrackets", "Matching Brackets", setting("highlight_brackets")),
    check("view.toggleRainbow", "Rainbow Brackets", setting("rainbow_brackets")),
    check("view.toggleScrollSync", "Scroll Sync", setting("scroll_sync")),
    check(COMPOSE_TOGGLE, "Markdown Compose", state("compose")),
    sub("Rulers", [cmd("view.addRuler", null), cmd("view.removeRulers", null)]),
    sub("Folding", [cmd("fold.toggle", "Toggle Fold"), cmd("fold.all", "Fold All"), cmd("fold.none", "Unfold All")]),
    SEP,
    cmd("view.zoomIn", "Zoom In"),
    cmd("view.zoomOut", "Zoom Out"),
    cmd("view.zoomReset", "Reset Zoom"),
    SEP,
    cmd("skin.select", "Select Skin…"),
    sub("Keymap", [
      check("settings.keymapDefault", "Default", state("keymapDefault")),
      check("settings.keymapEmacs", "Emacs", state("keymapEmacs")),
      cmd("settings.keymap", "Other…"),
    ]),
    SEP,
    cmd("view.splitRight", "Split Right"),
    cmd("view.splitDown", "Split Down"),
    cmd("view.closeSplit", "Close Split"),
    cmd("view.maximizeSplit", "Maximize Split"),
    cmd("view.nextSplit", "Next Split"),
    cmd("view.prevSplit", "Previous Split"),
    SEP,
    sub("Terminal", [
      cmd("terminal.toggle", "Toggle Terminal"), cmd("terminal.new", "New Terminal"),
      cmd("terminal.restart", "Restart Terminal"), cmd("terminal.sendSelection", "Send Selection to Terminal"),
    ]),
    sub("Git", [
      cmd("git_log.show_git_log", "Log"), cmd("git_log.show_git_log_current_file", "Log of Current File"),
      cmd("git_blame.show_git_blame", "Blame"),
      cmd("audit_mode.side_by_side_diff_current_file", "Compare with Last Commit"),
      SEP, cmd("git_gutter.git_gutter_refresh", "Refresh"),
    ]),
    sub("Compare", [
      cmd("compare_files.compare_files", "Compare Files…"), cmd("compare_files.compare_with_file", "Compare Active File With…"), SEP,
      cmd("compare_files.compare_next_difference", "Next Difference"), cmd("compare_files.compare_prev_difference", "Previous Difference"),
      cmd("compare_files.compare_switch_side", "Switch Side"), cmd("compare_files.compare_close", "Close Comparison"),
    ]),
  ]),
  menuOf("Selection", [
    cmd("select.all", "Select All"),
    cmd("select.line", "Select Line"),
    cmd("select.expand", "Expand Selection"),
    cmd("select.shrink", "Shrink Selection"),
    sub("Block Select", [
      cmd("select.blockUp", "Up"), cmd("select.blockDown", "Down"),
      cmd("select.blockLeft", "Left"), cmd("select.blockRight", "Right"),
    ]),
    SEP,
    cmd("cursor.addAbove", "Add Cursor Above"),
    cmd("cursor.addBelow", "Add Cursor Below"),
    cmd("select.nextOccurrence", "Add Next Occurrence"),
    cmd("select.allOccurrences", "Select All Occurrences"),
    cmd("search.findSelectionNext", "Find Selection Next"),
    cmd("search.findSelectionPrevious", "Find Selection Previous"),
    cmd("edit.escape", "Single Cursor"),
  ]),
  menuOf("Go", [
    cmd("go.back", "Back"),
    cmd("go.forward", "Forward"),
    SEP,
    cmd("palette.files", "Go to File…"),
    cmd("palette.buffers", "Switch Buffer…"),
    cmd("palette.line", "Go to Line…"),
    cmd("lsp.symbols", "Go to Symbol in File…"),
    cmd("lsp.workspaceSymbols", "Go to Symbol in Workspace…"),
    SEP,
    cmd("lsp.definition", "Go to Definition"),
    cmd("lsp.declaration", "Go to Declaration"),
    cmd("lsp.typeDefinition", "Go to Type Definition"),
    cmd("lsp.implementation", "Go to Implementation"),
    cmd("lsp.references", "Find References"),
    cmd("lsp.nextDiagnostic", "Next Problem"),
    cmd("lsp.prevDiagnostic", "Previous Problem"),
    cmd("diff_nav.diff_nav_next", "Next Change"),
    cmd("diff_nav.diff_nav_prev", "Previous Change"),
    SEP,
    cmd("cursor.matchingBracket", "Matching Bracket"),
    cmd("cursor.paragraphDown", "Next Paragraph"),
    cmd("cursor.paragraphUp", "Previous Paragraph"),
    SEP,
    cmd("view.nextTab", "Next Tab"),
    cmd("view.prevTab", "Previous Tab"),
  ]),
  menuOf("LSP", [
    cmd("lsp.hover", "Show Hover"),
    cmd("lsp.definition", "Go to Definition"),
    cmd("lsp.declaration", "Go to Declaration"),
    cmd("lsp.typeDefinition", "Go to Type Definition"),
    cmd("lsp.implementation", "Go to Implementation"),
    cmd("lsp.references", "Find References"),
    cmd("lsp.rename", "Rename Symbol…"),
    cmd("lsp.completion", "Completion"),
    cmd("lsp.signatureHelp", "Signature Help"),
    cmd("lsp.codeActions", "Code Actions…"),
    cmd("lsp.codeLens", "Run Code Lens…"),
    cmd("lsp.format", "Format Document"),
    cmd("lsp.formatSelection", "Format Selection"),
    cmd("lsp.symbols", "Go to Symbol in File…"),
    cmd("lsp.workspaceSymbols", "Go to Symbol in Workspace…"),
    cmd("diagnostics_panel.toggle_diagnostics_panel", "Diagnostics"),
    check("lsp.toggleInlayHints", "Inlay Hints", setting("inlay_hints")),
    SEP,
    cmd("lsp.status", "Show Status"),
    cmd("lsp.restart", "Restart Server"),
    cmd("lsp.stop", "Stop Server"),
  ]),
  menuOf("Explorer", [
    cmd("explorer.focus", "Focus Explorer"),
    toggle("explorer.toggle", "Show Explorer"),
    SEP,
    cmd("explorer.newFile", "New File…"),
    cmd("explorer.newFolder", "New Folder…"),
    cmd("explorer.rename", "Rename…"),
    cmd("explorer.delete", "Delete"),
    SEP,
    cmd("explorer.reveal", "Reveal Active File"),
    cmd("explorer.collapseAll", "Collapse All"),
    cmd("explorer.refresh", "Refresh"),
  ]),
  menuOf("Help", [
    cmd("welcome_screen.welcome_open", "Welcome"),
    cmd("help.manual", "Show Fresh Manual"),
    cmd("keys.editor", "Keyboard Shortcuts"),
    cmd("palette.commands", "All Commands…"),
    SEP,
    cmd("help.log", "Show Log"),
  ]),
];

// A plugin toggle's check (none registered: off).
/** function readOf(read: (() => Boolean) | Undefined) => Boolean */
function readOf(read) { return read !== undefined && read(); }

// No plugin toggles yet, typed.
/** function noReaders() => Map<String, () => Boolean> */
function noReaders() { return new Map(); }

export class MenuBar {
  // `editor`: what the menu bar asks of the editor (js/main.js); `layer`:
  // the menus open on the page; `chrome`: the page, which draws the bar.
  /** method constructor(editor: MenuEditor, layer: MenuLayer, chrome: Chrome) => Undefined */
  constructor(editor, layer, chrome) {
    this.editor = editor;
    this.layer = layer;
    this.chrome = chrome;
    this.menus = MENUS.map((m) => menuOf(m.label, [...m.items]));
    // The open menu's title, as its index: a list of at most one.
    /** this.opened: Number[] */
    this.opened = [];
    this.readers = noReaders(); // a plugin toggle's reader, by its command
    // Each title's box as last laid out or pointed at (a menu opens under
    // it), and when the last press on the bar was (its event's time: a
    // press on a title is the bar's, not one outside its menu).
    /** this.titles: Map<Number, DOMRect> */
    this.titles = new Map();
    this.pressedAt = -1;
  }

  // The bar: a title per menu. A press on one opens its menu (or closes
  // it); moving onto another while one is open switches to its menu.
  /** method view(b: Builder) => Undefined */
  view(b) {
    const ed /*: MenuEditor */ = this.editor;
    b.open("nav", "menubar", "");
    b.attr("id", "menubar");
    b.attr("role", "menubar");
    b.on("pointerdown", (e) => { this.pressedAt = e.timeStamp; });
    this.menus.forEach((m, i) => {
      const open = this.isOpen(i);
      b.leaf("button", String(i), "mtop" + (open ? " open" : ""), m.label);
      b.attr("tabindex", "-1");
      b.attr("title", ed.keyLabel(openerOf(m)).map((k) => `${m.label} (${k})`).at(0) ?? m.label);
      b.attr("aria-haspopup", "true");
      b.attr("aria-expanded", String(open));
      b.on("resize", (e) => { this.titles.set(i, boxOf(e)); });
      b.on("mousedown", (e) => {
        this.titles.set(i, boxOf(e));
        e.preventDefault();
        if (this.isOpen(i)) this.close(); else this.show(i, false);
      });
      b.on("mousemove", (e) => {
        this.titles.set(i, boxOf(e));
        if (this.opened.length > 0 && !this.isOpen(i)) this.show(i, false);
      });
    });
    b.close();
  }

  // The commands that open the menus (the keymap binds them), for the
  // editor to register.
  commands() {
    return [
      { id: "menu.open", title: "Open the Menu Bar", run: () => { this.show(0, true); } },
      ...this.menus.map((m, i) => ({ id: openerOf(m), title: `Open the ${m.label} Menu`, run: () => { this.show(i, true); } })),
    ];
  }

  // The bar says something new (a key, a menu added): drawn again.
  render() { this.chrome.mark(); }

  // A plugin's toggle row at the end of menu `label`, checked while
  // `read()` is true.
  addToggle(label, command, title, read) {
    this.setCheck(command, read);
    this.add(label, toggle(command, title));
  }
  // The rows of command `command` are checked while `read()` is true (a
  // plugin's toggle rows).
  setCheck(command, read) { this.readers.set(command, read); }
  // Whether the rows of command `command` are checked now, as its
  // reader says (none registered: off).
  /** method reads(command: String) => Boolean */
  reads(command) { return readOf(this.readers.get(command)); }
  // A plugin's row at the end of menu `label` (a new menu when there is
  // none by that name).
  add(label, row) {
    this.menus = withRow(this.menus, label, row);
    this.render();
  }
  // A plugin's row in menu `label` (which the bar has), placed as the
  // editor places one (`handle_add_menu_item`): next to the first of the
  // menu's rows `next` names (after it or before it), else to the submenu
  // holding the row it names, else at the end. A row is named by its command (`commands`: those of the editor's action
  // the name is) or its label, a submenu by its label. With a `submenu`
  // (its label, at most one), the row goes in that submenu of the menu,
  // among whose rows `next` is then looked for; a menu without it gets one
  // holding the row, placed as a row is.
  /** method insert(
   *   label: String,
   *   submenu: String[],
   *   row: MenuRow,
   *   next: MenuPlace[],
   * ) => Undefined */
  insert(label, submenu, row, next) {
    const ed /*: MenuEditor */ = this.editor;
    /** const named: (MenuRow, MenuPlace) => Boolean */
    const named = (r, a) => {
      for (const c of listOf(commandRow(r))) return a.commands.includes(c.command) || (c.label ?? ed.title(c.command)) === a.name;
      return subRows(r) !== null && subLabel(r) === a.name;
    };
    /** const holds: (MenuRow, MenuPlace) => Boolean */
    const holds = (r, a) => (subRows(r) ?? []).some((x) => named(x, a) || holds(x, a));
    /** const placed: (MenuRow[], MenuRow) => MenuRow[] */
    const placed = (items, r) => {
      const at = next.flatMap((a) => {
        const own = items.findIndex((x) => named(x, a));
        const i = own < 0 ? items.findIndex((x) => holds(x, a)) : own;
        return i < 0 ? [] : [a.after ? i + 1 : i];
      }).at(0) ?? items.length;
      return [...items.slice(0, at), r, ...items.slice(at)];
    };
    /** const inSubmenu: (MenuRow[], String) => MenuRow[] */
    const inSubmenu = (items, name) => {
      const at = items.findIndex((r) => subRows(r) !== null && subLabel(r) === name);
      if (at < 0) return placed(items, sub(name, [row]));
      return items.map((r, i) => (i === at ? sub(name, placed(subRows(r) ?? [], row)) : r));
    };
    this.menus = this.menus.map((m) => {
      if (m.label !== label) return m;
      return menuOf(m.label, submenu.map((name) => inSubmenu(m.items, name)).at(0) ?? placed(m.items, row));
    });
    this.render();
  }

  // Rows as the Menu component takes them: commands resolved now (title,
  // key, check), unknown ones left out, separators never doubled.
  resolve(rows) {
    /** const out: MenuItem[] */
    const out = [];
    const lastIsRow = () => out.length > 0 && out[out.length - 1].kind !== "separator";
    for (const r of rows) {
      if (r.kind === "separator") { if (lastIsRow()) out.push(SEPARATOR); continue; }
      const rows2 = subRows(r);
      if (rows2 !== null) {
        const items = this.resolve(rows2);
        if (items.length) out.push(submenu(subLabel(r), items));
        continue;
      }
      const row = commandRow(r);
      if (row === null) continue;
      const command = row.command;
      const ed /*: MenuEditor */ = this.editor;
      const titles = listOf(ed.title(command));
      if (titles.length === 0) continue;
      const title = titles[0];
      const checked = row.checked;
      const enabled = listOf(row.when).every((k) => this.context(k));
      out.push(actionOf(row.label ?? title, ed.keyLabel(command).at(0) ?? null, checked !== null ? this.isChecked(checked) : null, !enabled, () => { ed.run(command); }));
    }
    return lastIsRow() || !out.length ? out : out.slice(0, -1);
  }

  // Whether a toggle's check is on now.
  isChecked(c) {
    const ed /*: MenuEditor */ = this.editor;
    if (c.kind === "setting") return ed.isOn("setting", c.name);
    if (c.kind === "state") return ed.isOn("state", c.name);
    if (c.kind === "context") return this.context(c.name);
    return this.reads(c.name);
  }
  // The editor's menu context key `name` now. One this client has no
  // value for is refused (a plugin's row that names one is refused as it
  // is added: `addMenuItem`).
  /** method context(name: String) => Boolean */
  context(name) {
    const ed /*: MenuEditor */ = this.editor;
    for (const on of ed.menuContext(name)) return on;
    throw new Error(`menu: the editor's menu context key "${name}" has no value in this client`);
  }

  isOpen(i) { return this.opened.includes(i); }

  // Open menu `i` under its title (beside it when the titles stand in a
  // column); `keys`: highlight its first row. Left and Right past its
  // edges open the menus either side.
  show(i, keys) {
    const n = this.menus.length;
    for (const title of found(this.titles.get(i))) {
      // A menu bar's menu: a skin may join it to its title.
      const look = { cls: "of-bar", minWidth: 0, joint: [], fieldText: [] };
      const spec = menuSpec((e) => e.timeStamp === this.pressedAt, (d) => { this.show((i + d + n) % n, true); }, () => {
        if (!this.isOpen(i)) return;
        this.opened = [];
        this.render();
      });
      this.layer.show(this.resolve(rowsOf(this.menus, i)), anchorUnder(title, this.stacked()), look, spec, keys);
      this.opened = [i];
      this.render();
    }
  }

  // Whether the titles stand in a column (a skin's), each under the last.
  /** method stacked() => Boolean */
  stacked() {
    for (const a of found(this.titles.get(0))) for (const b of found(this.titles.get(1))) return b.top >= a.bottom - 1;
    return false;
  }

  close() { if (this.opened.length > 0) this.layer.close(); }
}
