/// <reference path="./lib/fresh.d.ts" />
import {
  button,
  col,
  flexSpacer,
  hintBar,
  label,
  row,
  spacer,
  type StyledSegment,
  toggle,
  type WidgetSpec,
  WidgetPanel,
  key as widgetKey,
} from "./lib/widgets.ts";

const editor = getEditor();

// ═════════════════════════════════════════════════════════════════════
//   WELCOME SCREEN
//
//   One page, in this order:
//
//   1. What's new — the latest release's notes as written, compiled in
//      from CHANGELOG.md at build time (`editor.releaseNotes()`), so every
//      release's page is current with no manual step: the same headings
//      and bullets as the published release notes, nothing shortened. A
//      build without the changelog has no such section.
//   2. Nerd Font icons — a checkbox for `editor.nerd_font_icons`, with
//      sample glyphs beside it so the reader can tell whether their
//      terminal's font has them. It saves the setting the way Settings
//      does and takes effect on the next frame.
//   3. The essentials — the palette, opening files, the explorer,
//      settings, a terminal, help, and how to quit — each with the
//      reader's own keybinding — and the startup checkboxes.
//
//   Lifecycle, unchanged from the page this replaces: when Fresh
//   launches, the page opens as a tab *behind* whatever is already
//   there. It never takes the foreground on its own, never closes
//   another buffer, and never reopens because something else went away.
//   A file launch (`fresh FILE`, `$EDITOR`) or piped input (`cmd | fresh`,
//   `fresh -`) does not open it, nor does a client attaching to a session
//   another page is watching (a second browser page). Closing it
//   is the reader's (Escape, or the tab's ×), and `Welcome` in the
//   palette brings it back. `show_on_startup` (plugin setting, and the
//   toggle at the bottom of the page) turns the startup open off.
// ═════════════════════════════════════════════════════════════════════

const C = {
  title: "syntax.keyword",
  heading: "syntax.function",
  body: "editor.fg",
  muted: "editor.line_number_fg",
  gutter: "editor.line_number_fg",
  key: "ui.help_key_fg",
  mark: "syntax.type",
  /** A bold lead in the release notes: the headline of each change. */
  strong: "syntax.type",
  hoverFg: "ui.menu_hover_fg",
};

const LINK = { underline: true };
const HOVER_LINK = { fg: C.hoverFg, bold: true, underline: true };

const RELEASES_URL = "github.com/sinelaw/fresh/releases";

/** The page's text column, at most. */
const MEASURE = 76;

/** Sample Nerd Font glyphs: a folder and the Rust logo. Private-use code
 *  points — a terminal without a Nerd Font draws boxes or nothing. */
const NERD_SAMPLES = "\u{e5ff}  \u{e7a8}";

// ── State ────────────────────────────────────────────────────────────

let bufferId: number | null = null;
let panel: WidgetPanel | null = null;
let opening = false;
let paneWidth = 0;
/** The pane width the page was last laid out for. */
let lastShape = "";

/** What the page last asked a setting to become, while the editor is
 *  still catching up. `saveSetting` is queued, so a repaint right after
 *  a click still reads the old value from the config snapshot; this
 *  bridges that gap and is dropped as soon as the snapshot agrees. */
const pending = new Map<string, boolean>();

function settingWithPending(path: string, live: boolean): boolean {
  if (!pending.has(path)) return live;
  const want = pending.get(path)!;
  if (want === live) {
    pending.delete(path);
    return live;
  }
  return want;
}

type CoreConfig = {
  auto_attach?: boolean;
  editor?: { nerd_font_icons?: boolean };
};

function coreConfig(): CoreConfig {
  return (editor.getConfig() ?? {}) as CoreConfig;
}

function nerdFontIcons(): boolean {
  return settingWithPending(
    "editor.nerd_font_icons",
    coreConfig().editor?.nerd_font_icons === true,
  );
}

/** Auto Attach (`auto_attach`): whether a bare `fresh` runs in the shared
 *  background daemon. On by default, so unset reads as on. */
function autoAttach(): boolean {
  return settingWithPending("auto_attach", coreConfig().auto_attach !== false);
}

editor.defineConfigBoolean("show_on_startup", {
  default: true,
  description: "Open the welcome screen when Fresh starts, as a tab behind whatever is already open.",
});

/** Where `show_on_startup` lives in the config: the page's toggle saves it
 *  there, as Settings → Plugins → welcome_screen does, so the two are the
 *  same setting. */
const STARTUP_SETTING = "plugins.welcome_screen.settings.show_on_startup";

function showOnStartup(): boolean {
  const cfg = (editor.getPluginConfig() ?? {}) as { show_on_startup?: boolean };
  return settingWithPending(STARTUP_SETTING, cfg.show_on_startup !== false);
}

/** The toggle used to write a separate global-state override, which then
 *  outranked the setting for good — Settings could not turn the page back
 *  on. Carry a choice made that way over to the setting, once. */
function migrateStartupOverride(): void {
  const legacy = editor.getGlobalState("showOnStartup");
  if (typeof legacy !== "boolean") return;
  editor.setGlobalState("showOnStartup", null);
  if (legacy !== showOnStartup()) {
    pending.set(STARTUP_SETTING, legacy);
    editor.saveSetting(STARTUP_SETTING, legacy);
  }
}
migrateStartupOverride();

// ── Layout helpers ───────────────────────────────────────────────────

// The page says what its text is (a line, a paragraph, a heading) and
// each client lays it out: the terminal wraps at its cells, the browser
// at its own measure. Nothing here counts columns.

/** A line of styled text, kept whole. */
function line(segments: StyledSegment[]): WidgetSpec {
  return label(segments);
}

function blank(): WidgetSpec {
  return spacer(0);
}

function heading(t: string): WidgetSpec {
  return label(t, { style: { fg: C.heading, bold: true } });
}

/** `w` set in by `n` (the terminal's indent; the browser's panel has its
 *  own margin). */
function indented(n: number, w: WidgetSpec): WidgetSpec {
  return n > 0 ? row(spacer(n), w) : w;
}

/** A paragraph, wrapped where it is drawn, set in by `indent`. */
function para(text: string, fg: string, indent = 0): WidgetSpec {
  return indented(indent, label(text, { wrap: true, style: { fg } }));
}

function viewportWidth(): number {
  if (paneWidth > 0) return paneWidth;
  const vp = editor.getViewport();
  return vp && vp.width > 0 ? vp.width : 100;
}

function measure(): number {
  return Math.min(Math.max(20, viewportWidth() - 4), MEASURE);
}

/** Centre the page's column with the host's page-view margins (the same
 *  hint markdown compose mode uses), rather than padding every row. */
function applyComposeWidth(): void {
  if (bufferId === null) return;
  const w = measure() + 1;
  editor.setLayoutHints(bufferId, null, w < viewportWidth() ? { composeWidth: w } : {});
}

/** The reader's own binding for an action, or `null` when it is unbound. */
function keyFor(action: string, mode?: string): string | null {
  if (mode) return editor.getKeybindingLabel(action, mode);
  return editor.getKeybindingLabel(action, "normal") ??
    editor.getKeybindingLabel(action, "global");
}

function keySeg(k: string): StyledSegment {
  return { text: k, style: { fg: C.key, bold: true } };
}

// ── Sections ─────────────────────────────────────────────────────────

function title(): WidgetSpec[] {
  const notes = editor.releaseNotes();
  const t = notes
    ? editor.t("title.version", { version: notes.version })
    : editor.t("title.plain");
  return [
    blank(),
    line([{ text: t, style: { fg: C.title, bold: true } }]),
    para(editor.t("tagline"), C.muted),
  ];
}

/** The release notes as written, from their first heading on (the lines
 *  above it are the changelog's own preamble — where to follow the
 *  project, where settings live — not news), drawn the way they read: `###` headings,
 *  bullets (nested ones indented) with their continuation lines, quotes,
 *  and paragraphs; inside them **bold**, `code` and [links](url). Nothing
 *  is shortened, reordered or dropped. */
function whatsNew(): WidgetSpec[] {
  const notes = editor.releaseNotes();
  if (!notes || !notes.markdown.trim()) return [];
  const out: WidgetSpec[] = [
    blank(),
    heading(editor.t("news.heading", { version: notes.version })),
  ];
  const blocks = noteBlocks(notes.markdown);
  const first = blocks.findIndex((b) => b.kind === "heading");
  for (const block of first > 0 ? blocks.slice(first) : blocks) {
    if (block.kind === "blank") {
      out.push(blank());
    } else if (block.kind === "heading") {
      out.push(indented(2, heading(block.text)));
    } else if (block.kind === "bullet") {
      // Its mark beside it, the text wrapping under itself; a nested
      // bullet has the hollow mark (the browser does not indent it).
      const mark = label(block.depth > 0 ? "◦" : "•", { style: { fg: C.gutter } });
      out.push(row(spacer(2 * (block.depth + 1)), mark, spacer(1), label(inline(block.text, C.body), { wrap: true })));
    } else {
      const fg = block.kind === "quote" ? C.muted : C.body;
      out.push(richPara(inline(block.text, fg), 2));
    }
  }
  out.push(blank());
  out.push(para(editor.t("news.full", { url: RELEASES_URL }), C.muted, 2));
  return out;
}

type NoteBlock =
  | { kind: "blank" }
  | { kind: "heading"; text: string }
  | { kind: "bullet"; depth: number; text: string }
  | { kind: "quote" | "para"; text: string };

/** The markdown's lines grouped into blocks: an indented line that is not
 *  a bullet continues the block above it, as markdown reads it. */
function noteBlocks(markdown: string): NoteBlock[] {
  const out: NoteBlock[] = [];
  let open: Extract<NoteBlock, { text: string }> | null = null;
  for (const raw of markdown.split("\n")) {
    const text = raw.trim();
    const indent = raw.length - raw.trimStart().length;
    const bullet = /^[*-] (.*)$/.exec(text);
    const head = /^#{1,6} (.*)$/.exec(text);
    if (!text) {
      // One blank row between blocks, however many the source has.
      if (out.length > 0 && out[out.length - 1].kind !== "blank") out.push({ kind: "blank" });
      open = null;
    } else if (head) {
      open = null;
      out.push({ kind: "heading", text: head[1] });
    } else if (bullet) {
      open = { kind: "bullet", depth: indent >= 2 ? 1 : 0, text: bullet[1] };
      out.push(open);
    } else if (open && (indent > 0 || open.kind !== "bullet")) {
      open.text += " " + text.replace(/^> ?/, "");
    } else if (text.startsWith(">")) {
      open = { kind: "quote", text: text.replace(/^> ?/, "") };
      out.push(open);
    } else {
      open = { kind: "para", text };
      out.push(open);
    }
  }
  return out;
}

/** Markdown's inline marks as styled segments: **bold**, `code`, and
 *  [text](url) as underlined text, nested as the notes nest them (code in
 *  a bold lead). The marks themselves are not shown; the words are. */
function inline(text: string, fg: string, bold = false): StyledSegment[] {
  const out: StyledSegment[] = [];
  const re = /\*\*(.+?)\*\*|`([^`]+)`|\[([^\]]+)\]\(([^)]+)\)/g;
  let at = 0;
  let m: RegExpExecArray | null;
  while ((m = re.exec(text)) !== null) {
    if (m.index > at) out.push({ text: text.slice(at, m.index), style: { fg, bold } });
    if (m[1] !== undefined) out.push(...inline(m[1], C.strong, true));
    else if (m[2] !== undefined) out.push({ text: m[2], style: { fg: C.key, bold } });
    else out.push(...inline(m[3], fg, bold).map((seg) => ({ ...seg, style: { ...seg.style, underline: true } })));
    at = re.lastIndex;
  }
  if (at < text.length) out.push({ text: text.slice(at), style: { fg, bold } });
  return out;
}

/** Styled text wrapped where it is drawn, set in by `indent`. */
function richPara(segs: StyledSegment[], indent = 0): WidgetSpec {
  return indented(indent, label(segs, { wrap: true }));
}

function nerdFont(): WidgetSpec[] {
  return [
    blank(),
    row(
      toggle(nerdFontIcons(), editor.t("nerd.label"), { key: "nerdFontToggle" }),
      spacer(3),
      line([{ text: NERD_SAMPLES, style: { fg: C.mark } }]),
    ),
    para(editor.t("nerd.hint"), C.muted, 4),
  ];
}

type Essential = { key: string; label: string; action: string; hint?: string };

function essentialsList(): Essential[] {
  return [
    { key: "ess_palette", label: editor.t("ess.palette"), action: "quick_open", hint: editor.t("ess.palette_hint") },
    { key: "ess_open", label: editor.t("ess.open"), action: "open" },
    { key: "ess_new", label: editor.t("ess.new"), action: "new" },
    { key: "ess_explorer", label: editor.t("ess.explorer"), action: "toggle_file_explorer" },
    { key: "ess_settings", label: editor.t("ess.settings"), action: "open_settings" },
    { key: "ess_terminal", label: editor.t("ess.terminal"), action: "open_terminal" },
    { key: "ess_help", label: editor.t("ess.help"), action: "show_help" },
  ];
}

/** Each essential with the reader's key for it at the row's end, where
 *  both clients line the keys up; a hint under its essential. */
function essentials(): WidgetSpec[] {
  const out: WidgetSpec[] = [blank(), heading(editor.t("ess.heading"))];
  for (const e of essentialsList()) {
    const k = keyFor(e.action);
    out.push(row(
      spacer(2),
      label("▸", { style: { fg: C.mark } }),
      spacer(1),
      button(e.label, { key: e.key, bare: true, style: LINK, hoverStyle: HOVER_LINK }),
      flexSpacer(),
      ...(k ? [label(k, { role: "key" })] : []),
    ));
    if (e.hint) out.push(para(e.hint, C.muted, 6));
  }
  return out;
}

/** The keys the reader already knows, and the way out. Built from the
 *  keymap, so a rebound key is shown as it is; an unbound one drops out. */
function familiar(): WidgetSpec[] {
  const verbs: [string, string][] = [
    ["save", editor.t("keys.save")],
    ["undo", editor.t("keys.undo")],
    ["search", editor.t("keys.find")],
    ["copy", editor.t("keys.copy")],
    ["paste", editor.t("keys.paste")],
    ["quit", editor.t("keys.quit")],
  ];
  const have = verbs
    .map(([action, word]) => [keyFor(action), word] as const)
    .filter((p): p is readonly [string, string] => !!p[0]);
  return [
    blank(),
    // A hint bar: each client fits it to its width, the last to go first —
    // but the way out stays.
    row(spacer(2), hintBar(have.map(([k, word], i) => ({ keys: k, label: word, priority: word === editor.t("keys.quit") ? have.length : have.length - 1 - i })))),
    para(editor.t("keys.mouse"), C.muted, 2),
  ];
}

function footer(): WidgetSpec[] {
  const out: WidgetSpec[] = [
    blank(),
    toggle(showOnStartup(), editor.t("startup.label"), { key: "startupToggle" }),
    toggle(autoAttach(), editor.t("attach.label"), { key: "autoAttachToggle" }),
    para(editor.t(autoAttach() ? "attach.on_hint" : "attach.off_hint"), C.muted, 4),
    blank(),
  ];
  const k = keyFor("welcome_close", "welcome");
  const segs: StyledSegment[] = [];
  if (k) {
    segs.push(keySeg(k), { text: " " + editor.t("close.closes") + " · ", style: { fg: C.muted } });
  }
  segs.push({ text: editor.t("close.reopen"), style: { fg: C.muted } });
  // Wrapped, not cut: on a narrow pane it is longer than the measure.
  out.push(richPara(segs, 2), blank());
  return out;
}

function buildSpec(): WidgetSpec {
  return col(
    ...title(),
    ...whatsNew(),
    ...nerdFont(),
    ...essentials(),
    ...familiar(),
    ...footer(),
  );
}

function render(): void {
  if (!panel) return;
  panel.set(buildSpec());
}

// ── Lifecycle ────────────────────────────────────────────────────────

/** `force` is the reader asking for the page by name (the `Welcome`
 *  command): it overrides `showOnStartup` and brings the page to the
 *  front. Startup passes `false`: the page becomes a tab behind whatever
 *  is open, and a file launch skips it entirely. */
async function openWelcome(force: boolean): Promise<void> {
  if (bufferId !== null) {
    editor.showBuffer(bufferId);
    return;
  }
  if (opening) return;
  if (!force && !showOnStartup()) return;
  if (!force && (editor.fileLaunch() || editor.stdinLaunch() || editor.attachLaunch())) return;
  opening = true;
  try {
    const res = await editor.createVirtualBuffer({
      name: "Welcome",
      mode: "welcome",
      readOnly: true,
      showLineNumbers: false,
      scrollable: false,
      showCursors: false,
      editingDisabled: true,
      highlightCurrentLine: false,
      // Startup never takes the view; only the palette brings it forward.
      background: !force,
    });
    bufferId = res.bufferId;
    // A page: one host-owned scrolling window over the whole document,
    // with focus following the caret, and nothing focused at rest.
    panel = new WidgetPanel(bufferId, undefined, {
      autoFocusFirst: false,
      page: true,
      focusFollowsCursor: true,
    });
    // Mounting the panel cleared the cursor readout; turn it back on so
    // the status bar reports where the reader is.
    editor.setBufferShowCursors(bufferId, true);
    applyComposeWidth();
    lastShape = shape();
    render();
    if (force) editor.showBuffer(bufferId);
  } catch (e) {
    editor.error(`welcome: ${e}`);
  }
  opening = false;
}

function closeWelcome(): void {
  if (bufferId === null) return;
  const id = bufferId;
  panel?.unmount();
  panel = null;
  bufferId = null;
  editor.closeBuffer(id, true);
}

registerHandler("welcome_open", () => {
  void openWelcome(true);
});
editor.registerCommand("%cmd.welcome", "%cmd.welcome_desc", "welcome_open");

registerHandler("welcomeOnReady", async () => {
  await openWelcome(false);
});

/** Only housekeeping for this page's own buffer: emptying the workspace
 *  does not reopen the page, and opening a file does not close it. */
registerHandler("welcomeOnBufferClosed", (e: { buffer_id: number }) => {
  if (bufferId !== null && e.buffer_id === bufferId) {
    panel = null;
    bufferId = null;
  }
});

/** Re-lay the page when its size changes. A page created behind a file
 *  hears no resize, so coming to the front re-measures too. */
function shape(): string {
  return `${viewportWidth()}`;
}

function relayout(): void {
  const sh = shape();
  if (sh === lastShape) return;
  lastShape = sh;
  applyComposeWidth();
  render();
}

registerHandler("welcomeOnBufferActivated", (e: { buffer_id: number }) => {
  if (bufferId === null || e.buffer_id !== bufferId) return;
  paneWidth = 0;
  editor.setTimeout(0, "welcomeCatchUpOnShow");
});
registerHandler("welcomeCatchUpOnShow", async () => {
  if (bufferId === null || editor.getActiveBufferId() !== bufferId) return;
  paneWidth = 0;
  const sh = shape();
  if (sh === lastShape) return;
  lastShape = sh;
  applyComposeWidth();
  // The width hint must land before the panel lays out against it.
  await editor.flush();
  render();
});
registerHandler(
  "welcomeOnViewportChanged",
  (d: { buffer_id: number; width: number }) => {
    if (bufferId === null || d.buffer_id !== bufferId) return;
    if (typeof d.width === "number" && d.width > 0) paneWidth = d.width;
    relayout();
  },
);

editor.on("ready", "welcomeOnReady");
editor.on("buffer_activated", "welcomeOnBufferActivated");
editor.on("buffer_closed", "welcomeOnBufferClosed");
editor.on("viewport_changed", "welcomeOnViewportChanged");

// ── Keyboard ─────────────────────────────────────────────────────────

function dispatch(action: ReturnType<typeof widgetKey>): void {
  panel?.command(action);
}

registerHandler("welcome_tab", () => dispatch(widgetKey("Tab")));
registerHandler("welcome_shift_tab", () => dispatch(widgetKey("Shift+Tab")));
registerHandler("welcome_enter", () => dispatch(widgetKey("Enter")));
registerHandler("welcome_space", () => dispatch(widgetKey("Space")));
registerHandler("welcome_close", () => closeWelcome());

editor.defineMode(
  "welcome",
  [
    ["Tab", "welcome_tab"],
    // Shift+Tab arrives as BackTab (CSI Z), sometimes still carrying SHIFT.
    ["BackTab", "welcome_shift_tab"],
    ["S-BackTab", "welcome_shift_tab"],
    ["Return", "welcome_enter"],
    ["Space", "welcome_space"],
    ["Escape", "welcome_close"],
  ],
  true,
  // No text field on the page, so no text input: every key the mode does
  // not bind is the editor's own (Ctrl+P, F1, the arrows, selection, copy).
  false,
  true,
);

// ── Widget events ────────────────────────────────────────────────────

function saveToggle(path: string, next: boolean, on: string, off: string): void {
  pending.set(path, next);
  editor.saveSetting(path, next);
  editor.setStatus(editor.t(next ? on : off));
  render();
}

function activate(k: string, checked?: boolean): void {
  const e = essentialsList().find((x) => x.key === k);
  if (e) {
    editor.executeAction(e.action);
    return;
  }
  switch (k) {
    case "nerdFontToggle":
      // Saved the way Settings saves it, and applied now: the explorer,
      // tab icons and the theme's Nerd Font glyphs switch on the next frame.
      saveToggle(
        "editor.nerd_font_icons",
        checked ?? !nerdFontIcons(),
        "status.nerd_on",
        "status.nerd_off",
      );
      return;
    case "autoAttachToggle":
      saveToggle("auto_attach", checked ?? !autoAttach(), "status.attach_on", "status.attach_off");
      return;
    case "startupToggle":
      saveToggle(
        STARTUP_SETTING,
        checked ?? !showOnStartup(),
        "status.startup_on",
        "status.startup_off",
      );
      return;
  }
}

editor.on("widget_event", (args) => {
  if (!panel || args.panel_id !== panel.id()) return;
  const k = typeof args.widget_key === "string" ? args.widget_key : "";
  if (args.event_type === "toggle") {
    const checked = (args.payload as { checked?: boolean } | undefined)?.checked;
    activate(k, typeof checked === "boolean" ? checked : undefined);
    return;
  }
  if (args.event_type === "activate") activate(k);
});

editor.debug("Welcome screen plugin loaded");
