// The Settings: the editor's settings screen, drawn here. Its pages, their
// settings and each one's control are the editor's (the server builds them
// with the settings screen's own state: `settings.pages`); this draws them,
// keeps what is edited until Save, and hands it back to be written as the
// editor writes it (`settings.save`), to the user's file or the project's.
// A map's entry or an array's item is edited in the editor's entry editor
// (`settings.entry`, saved by `settings.entry_save`): a dialog floating
// over the Settings, and a map or array inside an entry in another over
// it, as the editor stacks its entry dialogs.

import * as fresh from "../js/api.js";
import * as ui from "../js/ui.js";
import { listOf } from "../js/maybe.js";

// An entry being edited: the setting it is of, the field of the entry
// below holding it ("" for the setting's own), its index (none: a new
// one), and its fields as edited.
/** type OpenEntry = {
 *   path: String,
 *   field: String,
 *   title: String,
 *   entry: Number | Null,
 *   items: SettingItem[],
 *   isNew: Boolean,
 *   noDelete: Boolean,
 * } */

/** const NO_PAGES: SettingsPages */
const NO_PAGES = { pages: [], layer: "user" };

// The layers settings are written to, as the editor's screen offers them.
const LAYERS = [{ value: "user", label: "User" }, { value: "project", label: "Project" }];

// A setting's value as a line of text (a list, its items; JSON, compact).
/** function shownValue(c: SettingControl) => String */
function shownValue(c) {
  if (c.kind === "toggle") return c.checked ? "on" : "off";
  if (c.kind === "number") return String(c.percent ? Math.round(c.value * 100) : c.value);
  if (c.kind === "dropdown") return c.options[c.selected] ?? "";
  if (c.kind === "text") return c.value;
  if (c.kind === "text_list") return c.items.join(", ");
  if (c.kind === "dual_list") return c.included.join(", ");
  if (c.kind === "map") return `${c.entries.length} entries`;
  if (c.kind === "object_array") return `${c.items.length} items`;
  if (c.kind === "json") return c.text.replace(/\s+/g, " ");
  return c.type_name;
}

export function activate(app) {
  /** let pages: SettingsPages */
  let pages = NO_PAGES;
  let layer = "user";
  // The window the Settings were opened in: its folder's (its project
  // layer, and the user's on its host), as the editor's are its active
  // window's, whichever is shown while they are edited.
  let win = fresh.windowId(app);
  let page = 0;
  let query = "";
  // The controls as edited (by path); the page settings edited; the
  // entries' changes and the settings reset, as the editor records them.
  /** const held: Map<String, SettingControl> */
  const held = new Map();
  /** const edited: Set<String> */
  const edited = new Set();
  /** const changes: Map<String, Json> */
  const changes = new Map();
  /** const deletions: Set<String> */
  const deletions = new Set();
  /** let entry: OpenEntry[] */
  let entry = [];
  let busy = false;

  const unsaved = () => edited.size + changes.size + deletions.size;
  const clear = () => { held.clear(); edited.clear(); changes.clear(); deletions.clear(); entry = []; };
  /** const control: (SettingItem) => SettingControl */
  const control = (it) => held.get(it.path) ?? it.control;
  const refresh = () => { const p = fresh.shown(app, "settings"); if (p) render(p); };

  const load = async () => {
    busy = true;
    refresh();
    try { pages = await fresh.settingsPages(app, win, layer); } catch (e) { fresh.showError(app, e); }
    busy = false;
    refresh();
  };

  // A page setting edited.
  /** const edit: (SettingItem, SettingControl) => Undefined */
  const edit = (it, c) => {
    held.set(it.path, c);
    edited.add(it.path);
    deletions.delete(it.path);
    refresh();
  };
  // A setting reset: taken out of the layer edited, so it inherits.
  /** const reset: (SettingItem) => Undefined */
  const reset = (it) => {
    held.delete(it.path);
    edited.delete(it.path);
    changes.delete(it.path);
    deletions.add(it.path);
    refresh();
  };

  const save = async () => {
    if (unsaved() === 0) return;
    busy = true;
    refresh();
    try {
      /** const edits: SettingEdit[] */
      const edits = [...held].filter(([path]) => edited.has(path)).map(([path, c]) => ({ path, control: c, is_null: false }));
      pages = await fresh.settingsSave(app, win, layer, edits, [...changes].map(([path, value]) => ({ path, value })), [...deletions]);
      clear();
      fresh.message(app, `Settings saved to ${LAYERS.find((l) => l.value === layer)?.label ?? layer}`);
    } catch (e) { fresh.showError(app, e); }
    busy = false;
    refresh();
  };

  // The kinds of field drawn as one keyed control, which can take the
  // keyboard.
  /** const FOCUSABLE: String[] */
  const FOCUSABLE = ["toggle", "number", "dropdown", "text", "text_list", "json"];
  // The keyboard to the top entry's first field it can take (none open, or
  // none it can: the search), so it stays in the Settings as entry dialogs
  // open and close.
  const focusTop = () => {
    for (const p of listOf(fresh.shown(app, "settings"))) {
      const fields = entry.slice(-1).flatMap((o) => o.items.filter((f) => !f.read_only && FOCUSABLE.includes(f.control.kind)));
      p.focus(fields.length > 0 ? `entry${entry.length - 1}:${fields[0].path}` : "q");
    }
  };
  // The top entry dialog closed, its edits dropped.
  const closeTop = () => {
    entry = entry.slice(0, -1);
    refresh();
    focusTop();
  };

  // The open entries as the server rebuilds them, one over another.
  /** const levels: (OpenEntry[]) => EntryLevel[] */
  const levels = (open) => open.map((o) => ({ field: o.field, entry: o.entry, items: o.items.map((f) => ({ path: f.path, control: f.control, is_null: f.is_null })) }));
  /** const settingAt: (String) => SettingItem[] */
  const settingAt = (path) => pages.pages.flatMap((p) => p.items).filter((x) => x.path === path);

  // Entry `index` (none: a new one) of the map or array setting `it` — or,
  // `f` being a field of the open entry `below`, of that field — in an
  // entry editor over those open.
  /** const openEntry: (
   *   String,
   *   String,
   *   OpenEntry[],
   *   String,
   *   Number | Null,
   *   String,
   * ) => Promise<Undefined> */
  const openEntry = async (path, field, below, name, index, title) => {
    for (const it of settingAt(path)) {
      try {
        /** const e: SettingsEntry */
        const e = await fresh.settingsEntry(app, win, path, control(it), levels([...below, { path, field, title, entry: index, items: [], isNew: false, noDelete: false }]));
        const head = below.map((o) => `${o.title} › `).slice(-1).join("");
        entry = [...below, { path, field, title: `${head}${name} › ${title}`, entry: index, items: e.items, isNew: e.is_new, noDelete: e.no_delete }];
      } catch (err) { fresh.showError(app, err); }
    }
    refresh();
    focusTop();
  };
  // The top entry saved (or, `del`, removed), as the editor's entry editor
  // does: the first into its setting, one over another into its field
  // there.
  /** const saveEntry: (Boolean) => Promise<Undefined> */
  const saveEntry = async (del) => {
    for (const top of entry.slice(-1)) {
      for (const it of settingAt(top.path)) {
        try {
          /** const r: SettingsEntrySaved */
          const r = await fresh.settingsEntrySave(app, win, top.path, control(it), levels(entry), del);
          entry = entry.slice(0, -1);
          for (const o of entry.slice(-1)) {
            o.items = o.items.map((g) => (g.path === top.field ? { ...g, control: r.control, is_null: false } : g));
          }
          if (entry.length === 0) {
            held.set(top.path, r.control);
            for (const c of r.changes) { changes.set(c.path, c.value); deletions.delete(c.path); }
            for (const d of r.deletions) { deletions.add(d); changes.delete(d); }
          }
        } catch (err) { fresh.showError(app, err); }
      }
    }
    refresh();
    focusTop();
  };

  // ------------------------------------------------------------ drawing

  // The control of setting `it` (shown as `c`), changing by `set`; a map's
  // or array's entry opened by `open` (its index, none: a new one).
  /** const controlView: (
   *   String,
   *   SettingItem,
   *   SettingControl,
   *   (SettingControl) => Undefined,
   *   (Number | Null, String) => Undefined,
   * ) => UINode */
  const controlView = (key, it, c, set, open) => {
    if (it.read_only) return ui.text({ ...ui.TEXT, dim: true, mono: true }, shownValue(c));
    if (c.kind === "toggle") {
      return ui.checkbox({ ...ui.CHECKBOX, key, checked: c.checked && !c.inherited, title: c.inherited ? "Inherited" : "", onChange: (v) => { set({ ...c, checked: v, inherited: false }); } }, "");
    }
    if (c.kind === "number") {
      const shown = c.percent ? Math.round(c.value * 100) : c.value;
      return ui.input({
        ...ui.INPUT, key, value: String(shown), placeholder: "",
        onInput: (v) => {
          const n = Number(v);
          if (v.trim() === "" || Number.isNaN(n)) return;
          const value = c.percent ? n / 100 : c.integer ? Math.round(n) : n;
          for (const lo of listOf(c.min)) if (value < lo) return;
          for (const hi of listOf(c.max)) if (value > hi) return;
          set({ ...c, value });
        },
      });
    }
    if (c.kind === "dropdown") {
      return ui.select({ key, options: c.options.map((label, i) => ({ value: i, label })), selected: c.selected, onChange: (i) => { set({ ...c, selected: i }); } });
    }
    if (c.kind === "text") return ui.input({ ...ui.INPUT, key, value: c.value, placeholder: c.placeholder, grow: true, onInput: (v) => { set({ ...c, value: v }); } });
    if (c.kind === "text_list") {
      return ui.textarea({
        ...ui.TEXTAREA, key, rows: Math.max(2, Math.min(8, c.items.length + 1)), value: c.items.join("\n"), placeholder: "One per line",
        onInput: (v) => { set({ ...c, items: v.split("\n").map((s) => s.trim()).filter((s) => s !== "") }); },
      });
    }
    if (c.kind === "json") return ui.textarea({ ...ui.TEXTAREA, key, rows: 6, value: c.text, placeholder: "JSON", onInput: (v) => { set({ ...c, text: v }); } });
    if (c.kind === "dual_list") {
      // The options in use, in their order, then the rest: each switched in
      // or out (an option a sibling list holds is not offered).
      const rest = c.options.filter((o) => !c.included.includes(o.value) && !c.excluded.includes(o.value));
      const ordered = [...c.included.flatMap((v) => c.options.filter((o) => o.value === v)), ...rest];
      return ui.col({ ...ui.BOX, class: "settings-dual" }, ordered.map((o) => ui.row({ ...ui.BOX, class: "settings-dual-row" }, [
        ui.checkbox({
          ...ui.CHECKBOX, key: `${key}:${o.value}`, checked: c.included.includes(o.value),
          onChange: (on) => { set({ ...c, included: on ? [...c.included, o.value] : c.included.filter((v) => v !== o.value) }); },
        }, o.name),
      ])));
    }
    // A plain-valued map: its rows a key and a value each, edited in place.
    if (c.kind === "map") {
      for (const inl of listOf(c.inline)) {
        /** const put: (SettingEntry[], SettingControl[]) => Undefined */
        const put = (entries, values) => {
          /** const inline: InlineValues | Null */
          const inline = { values, blank: inl.blank };
          set({ ...c, entries, inline });
        };
        return ui.col({ ...ui.BOX, class: "settings-entries" }, [
          ...c.entries.map((e, i) => ui.row({ ...ui.BOX, class: "settings-pair" }, [
            ui.input({
              ...ui.INPUT, key: `${key}:k${i}`, value: e.key, placeholder: "Key",
              onInput: (v) => { put(c.entries.map((x, j) => (j === i ? { ...x, key: v } : x)), inl.values); },
            }),
            ...inl.values.slice(i, i + 1).map((v) => controlView(`${key}:v${i}`, it, v, (x) => { put(c.entries, inl.values.map((y, j) => (j === i ? x : y))); }, open)),
            ...(c.no_add ? [] : [ui.button({ ...ui.BUTTON, title: "Remove", onClick: () => { put(c.entries.filter((_x, j) => j !== i), inl.values.filter((_y, j) => j !== i)); } }, "✕")]),
          ])),
          ...(c.no_add ? [] : [ui.row(ui.BOX, [ui.button({ ...ui.BUTTON, onClick: () => { put([...c.entries, { key: "", value: null }], [...inl.values, inl.blank]); } }, "Add Entry")])]),
        ]);
      }
    }
    if (c.kind === "map" || c.kind === "object_array") {
      const rows = c.kind === "map" ? c.entries.map((e, i) => ({ i, text: e.key, detail: c.previews[i] ?? "" })) : c.rows.map((r, i) => ({ i, text: r.text, detail: r.detail }));
      const canAdd = c.editable && (c.kind === "object_array" || !c.no_add);
      return ui.col({ ...ui.BOX, class: "settings-entries" }, [
        ...rows.map((r) => ui.row({ ...ui.BOX, class: "settings-entry" }, [
          ui.text({ ...ui.TEXT, mono: true }, r.text),
          ui.text({ ...ui.TEXT, dim: true }, r.detail),
          ...(c.editable ? [ui.button({ ...ui.BUTTON, onClick: () => { open(r.i, [r.text, r.detail].find((t) => t !== "") ?? `#${r.i + 1}`); } }, "Edit")] : []),
        ])),
        ...(canAdd ? [ui.row(ui.BOX, [ui.button({ ...ui.BUTTON, onClick: () => { open(null, "new"); } }, c.kind === "map" ? "Add Entry" : "Add Item")])] : []),
      ]);
    }
    return ui.text({ ...ui.TEXT, dim: true }, `${c.type_name}: edited in the config file`);
  };

  // A setting's card, laid on one grid so every card's control and action
  // line up: its name and badges, its control (a wide one on a row of its
  // own), its action (Reset, Inherit) and its description.
  /** const WIDE: String[] */
  const WIDE = ["text_list", "json", "dual_list", "map", "object_array"];
  /** const card: (
   *   String,
   *   String,
   *   UINode[],
   *   SettingControl,
   *   UINode,
   *   UINode[],
   *   String | Null,
   * ) => UINode */
  const card = (cls, name, badges, c, control, action, description) => {
    const wide = WIDE.includes(c.kind);
    return ui.col({ ...ui.BOX, class: `settings-item${cls}` }, [
      ui.row({ ...ui.BOX, class: "settings-name" }, [ui.text({ ...ui.TEXT, bold: true }, name), ...badges]),
      ...(wide ? [] : [ui.row({ ...ui.BOX, class: "settings-control" }, [control])]),
      ui.row({ ...ui.BOX, class: "settings-action" }, action),
      ...(wide ? [ui.row({ ...ui.BOX, class: "settings-control settings-wide" }, [control])] : []),
      ...listOf(description).map((d) => ui.prose({ ...ui.BOX, class: "settings-desc" }, d)),
    ]);
  };
  /** const itemView: (SettingItem, Boolean) => UINode */
  const itemView = (it, inEntry) => {
    const c = control(it);
    const changed = edited.has(it.path) || changes.has(it.path) || deletions.has(it.path);
    return card(
      changed ? " changed" : "",
      it.name,
      changed ? [ui.text({ ...ui.TEXT, class: "settings-badge changed" }, "unsaved")] : it.modified ? [ui.text({ ...ui.TEXT, class: "settings-badge", title: "Set in this layer" }, it.layer)] : [],
      c,
      controlView(it.path, it, c, (x) => { edit(it, x); }, (i, t) => { openEntry(it.path, "", [], it.name, i, t); }),
      !inEntry && it.modified && !deletions.has(it.path) && !it.read_only ? [ui.button({ ...ui.BUTTON, title: "Take it out of this layer: it inherits", onClick: () => { reset(it); } }, "Reset")] : [],
      it.description
    );
  };

  // A field of entry `o`, the `depth`th of those open, edited there.
  /** const fieldView: (OpenEntry, Number, SettingItem) => UINode */
  const fieldView = (o, depth, f) => card(
    "",
    f.name,
    f.nullable && f.is_null ? [ui.text({ ...ui.TEXT, class: "settings-badge" }, "inherited")] : [],
    f.control,
    controlView(
      `entry${depth}:${f.path}`, f, f.control,
      (x) => { o.items = o.items.map((g) => (g.path === f.path ? { ...g, control: x, is_null: false } : g)); refresh(); },
      (i, t) => { openEntry(o.path, f.path, entry.slice(0, depth + 1), f.name, i, t); }
    ),
    f.nullable && !f.is_null && !f.read_only ? [ui.button({ ...ui.BUTTON, title: "Leave it unset: it inherits", onClick: () => { o.items = o.items.map((g) => (g.path === f.path ? { ...g, is_null: true } : g)); refresh(); } }, "Inherit")] : [],
    f.description
  );

  // The settings to show: the page's, in its sections, or every page's
  // that the search matches.
  /** const shownItems: () => SettingItem[] */
  const shownItems = () => {
    const q = query.trim().toLowerCase();
    if (q === "") return pages.pages[page]?.items ?? [];
    return pages.pages.flatMap((p) => p.items).filter((it) => it.name.toLowerCase().includes(q) || it.path.toLowerCase().includes(q) || listOf(it.description).some((d) => d.toLowerCase().includes(q)));
  };
  // The open entries, each a dialog floating over the Settings and the
  // ones below it (dimmed; only the top one takes the mouse): its head,
  // then its fields, scrolled.
  /** const entriesView: () => UINode[] */
  const entriesView = () => {
    if (entry.length === 0) return [];
    return [ui.col({ ...ui.BOX, class: "settings-modals" }, entry.map((o, depth) => {
      const top = depth === entry.length - 1;
      return ui.col({ ...ui.BOX, class: top ? "settings-scrim top" : "settings-scrim", key: `scrim${depth}` }, [
        ui.col({ ...ui.BOX, class: "settings-modal" }, [
          ui.row({ ...ui.BOX, class: "settings-entry-head" }, [
            ui.text({ ...ui.TEXT, bold: true }, o.title),
            ui.spacer(),
            ...(!o.isNew && !o.noDelete ? [ui.button({ ...ui.BUTTON, disabled: !top, onClick: () => { saveEntry(true); } }, "Delete")] : []),
            ui.button({ ...ui.BUTTON, disabled: !top, onClick: closeTop }, "Cancel"),
            ui.button({ ...ui.BUTTON, primary: true, disabled: !top, onClick: () => { saveEntry(false); } }, "Done"),
          ]),
          ui.col({ ...ui.BOX, class: "settings-items", key: `entry${depth}:${o.path}:${o.title}` }, o.items.map((f) => fieldView(o, depth, f))),
        ]),
      ]);
    }))];
  };

  // The right side: the settings shown.
  /** const bodyView: () => UINode */
  const bodyView = () => {
    const items = shownItems();
    /** const out: UINode[] */
    const out = [];
    let section = "";
    for (const it of items) {
      const s = query.trim() === "" ? it.section ?? "" : "";
      if (s !== section && s !== "") out.push(ui.text({ ...ui.TEXT, class: "settings-section" }, s));
      section = s;
      out.push(itemView(it, false));
    }
    if (items.length === 0) out.push(ui.text({ ...ui.TEXT, dim: true }, busy ? "Loading…" : "No settings match"));
    // Keyed by the page (or the search): another one starts at its top.
    return ui.col({ ...ui.BOX, class: "settings-items", key: query.trim() === "" ? `page:${page}` : "search" }, out);
  };

  /** const render: (Panel) => Undefined */
  const render = (panel) => {
    const n = unsaved();
    panel.render(ui.col({ ...ui.BOX, class: "settings" }, [
      ui.row({ ...ui.BOX, class: "settings-bar ui-bar" }, [
        ui.input({ ...ui.INPUT, key: "q", value: query, placeholder: "Search settings", grow: true, onInput: (q) => { query = q; entry = []; refresh(); } }),
        ui.text({ ...ui.TEXT, dim: true }, "Save to"),
        ui.select({
          key: "layer", options: LAYERS, selected: Math.max(0, LAYERS.findIndex((l) => l.value === layer)),
          onChange: (v) => { if (v !== layer) { layer = v; clear(); load(); } },
        }),
        ui.text({ ...ui.TEXT, dim: true }, n > 0 ? `${n} unsaved` : ""),
        ui.button({ ...ui.BUTTON, disabled: n === 0, onClick: () => { clear(); refresh(); } }, "Discard"),
        ui.button({ ...ui.BUTTON, primary: true, disabled: n === 0 || busy, onClick: () => { save(); } }, "Save"),
        ui.button({ ...ui.BUTTON, onClick: () => panel.close() }, "Close"),
      ]),
      ui.row({ ...ui.BOX, class: "settings-body" }, [
        ui.list({
          ...ui.listProps("settings-pages", pages.pages, (p) => ui.text(ui.TEXT, p.display_name)),
          class: "settings-pages",
          selected: query.trim() === "" ? [page] : [],
          activateOnClick: true,
          onSelect: (_p, i) => { page = i; query = ""; entry = []; refresh(); },
          onActivate: (_p, i) => { page = i; query = ""; entry = []; refresh(); },
        }),
        bodyView(),
      ]),
      ...entriesView(),
    ]));
  };

  const open = () => {
    const was = listOf(fresh.shown(app, "settings")).length > 0;
    if (!was) win = fresh.windowId(app);
    const panel = fresh.panel(app, {
      id: "settings", title: "Settings", place: "dialog",
      onClose: () => { if (unsaved() > 0) fresh.message(app, "Settings closed: unsaved changes discarded"); clear(); },
    });
    // Escape closes the top entry dialog first, then the Settings.
    if (!was) {
      panel.onKey((e) => {
        if (e.key !== "Escape" || entry.length === 0) return false;
        closeTop();
        return true;
      });
    }
    render(panel);
    panel.focus("q");
    load();
  };
  fresh.register(app, "settings.open", { title: "Settings: Open", hidden: false, run: open });
  // Its key is the editor's `open_settings` (keymap.js).
  fresh.on(app, "settings.changed", () => { if (fresh.shown(app, "settings") && unsaved() === 0 && !busy) load(); });
}
