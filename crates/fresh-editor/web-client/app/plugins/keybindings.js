// The keybinding editor: every command with its keys, searchable; select
// one and press Enter (or click Add Key) to record a new key. A binding is
// written to the editor's configuration (`keybindings`) as the editor's own
// keybinding editor writes it, so the terminal editor has it too; a command
// of this page's own (with no editor action) cannot be bound.

import * as fresh from "../js/api.js";
import * as ui from "../js/ui.js";

export function activate(app) {
  // The search typed, and the selected row.
  let query = "", selected = 0;
  // The command whose new key is being recorded, if any.
  /** let recording: String | Null */
  let recording = null;
  const rows = () => {
    const byCmd = fresh.keysByCommand(app);
    const keysOf = (id) => byCmd.get(id) ?? [];
    const q = query.toLowerCase();
    const all /*: CommandInfo[] */ = fresh.commands(app);
    return all
      .filter((c) => !q || c.title.toLowerCase().includes(q) || c.id.includes(q) || keysOf(c.id).some((k) => k.toLowerCase().includes(q)))
      .sort((a, b) => a.title.localeCompare(b.title))
      .map((c) => ({ ...c, keys: keysOf(c.id), bindable: fresh.bindable(app, c.id) }));
  };
  // (Each into the configuration of the window shown as it starts.)
  const record = async (row) => {
    if (!row) return;
    const win = fresh.windowId(app);
    if (!row.bindable) { fresh.message(app, `${row.title} is this page's own command: the editor has no action to bind a key to`); return; }
    recording = row.id;
    refresh();
    const key = await fresh.captureKey(app);
    recording = null;
    if (key) {
      await fresh.bindInConfig(app, win, key, row.id, false);
      fresh.message(app, `${key} → ${row.title}`);
    }
    refresh();
  };
  // Take the user's bindings of the row's keys out of the configuration
  // (the keymap's own stay).
  const remove = async (row) => {
    if (!row || !row.bindable) return;
    const win = fresh.windowId(app);
    for (const k of row.keys) await fresh.bindInConfig(app, win, k, row.id, true);
    refresh();
  };
  // Redraw the editor if it is on screen.
  const refresh = () => {
    const panel = fresh.shown(app, "keys");
    if (panel) render(panel);
  };
  const render = (panel) => {
    panel.render(ui.col(ui.BOX, [
      ui.row({ ...ui.BOX, class: "ui-bar" }, [
        ui.input({ ...ui.INPUT, key: "q", value: query, placeholder: "Search commands or keys", grow: true, list: ["keys"], onInput: (q) => { query = q; selected = 0; refresh(); }, onEnter: () => { record(rows()[selected]); } }),
        ui.text({ ...ui.TEXT, dim: true }, recording !== null ? "Press the new key (Esc cancels)…" : "Enter: add a key · Delete in the list: remove yours"),
        ui.button({ ...ui.BUTTON, onClick: () => record(rows()[selected]) }, "Add Key"),
        ui.button({ ...ui.BUTTON, onClick: () => remove(rows()[selected]) }, "Remove Mine"),
        ui.button({ ...ui.BUTTON, onClick: () => panel.close() }, "Close"),
      ]),
      ui.list({
        ...ui.listProps("keys", rows(), (r) => ui.row(ui.BOX, [
          ui.text({ ...ui.TEXT, dim: !r.bindable }, r.title),
          ui.spacer(),
          ui.text({ ...ui.TEXT, mono: true, color: ["ui.accent_fg"] }, recording === r.id ? "…" : r.keys.join(", ")),
          ui.text({ ...ui.TEXT, dim: true }, r.source !== "core" ? r.source : ""),
        ])),
        selected: [selected],
        onSelect: (_r, i) => { selected = i; },
        onActivate: (r) => { record(r); },
        onKey: (e, r) => { if (e.key === "Delete") { e.preventDefault(); for (const x of r) remove(x); } },
      }),
    ]));
  };
  fresh.register(app, "keys.editor", {
    title: "Keybindings: Open Editor",
    hidden: false,
    run: () => {
      const panel = fresh.panel(app, { id: "keys", title: "Keybindings", place: "dialog", onClose: null });
      render(panel);
      panel.focus("q");
    },
  });
  // Its key is the editor's `keyboard_shortcuts` (keymap.js).
}
