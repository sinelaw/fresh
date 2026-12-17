/// <reference path="../lib/fresh.d.ts" />

/**
 * The Export dialog of "Markdown: Export…": what to make (an HTML page or a
 * PDF), where, and how — the page typeset (headings in sizes) or as the
 * compose view shows it (one monospace face), its fonts, the document's
 * drawn blocks drawn by their programs or left as written, the page light or
 * in the editor's theme, its images put in the file, and the file opened once
 * it is made.
 *
 * One floating dialog: the form on the left, and on the right a picture of
 * the page as it will come out (drawn by the plugin, `ctx.preview`, and
 * handed back with `showExportPreview`), drawn again as the choices change.
 * The choices are kept for the next export; the path is the document's own,
 * with the format's extension, each time.
 */

import {
  FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, divider, flexSpacer, image, label,
  number, radio, row, spacer, text, textInputChar, toggle,
} from "../lib/widgets.ts";

const editor = getEditor();

export type ExportFormat = "html" | "pdf";
export type ExportStyle = "book" | "article" | "modern" | "magazine" | "terminal";

/** The styles, in the order the dialog offers them. */
const STYLES: ExportStyle[] = ["book", "article", "modern", "magazine", "terminal"];

/** What an export makes, and how. */
export type ExportOptions = {
  format: ExportFormat;
  /** The file to write. */
  path: string;
  /** A typeset page in one of the designs (book, article, modern, magazine:
   * `page_designs.ts`); "terminal": the compose view's
   * page, one monospace face at one size. */
  style: ExportStyle;
  /** The text's typeface (a typeset style's), empty for the style's own. */
  textFont: string;
  /** The code's typeface, and the terminal style's every line's. */
  codeFont: string;
  /** The text's size, in CSS pixels. */
  fontSize: number;
  /** Draw the blocks a program draws (diagrams, formulas, music); false:
   * every block as written. */
  draw: boolean;
  /** The page's colors: ink on paper, or the editor theme's. */
  colors: "paper" | "theme";
  /** Put the document's images in the file, so it stands alone. */
  embedImages: boolean;
  /** Open the file once it is made. */
  open: boolean;
};

/** The choices kept between exports (not the path: each document's own). */
type Kept = Omit<ExportOptions, "path">;

const KEPT_STATE = "exportOptions";
const DEFAULTS: Kept = {
  format: "html", style: "book", textFont: "", codeFont: "", fontSize: 16,
  draw: true, colors: "paper", embedImages: true, open: false,
};

function kept(): Kept {
  const v = editor.getGlobalState(KEPT_STATE) as Partial<Kept> | null;
  if (!v || typeof v !== "object") return { ...DEFAULTS };
  const str = (x: unknown) => (typeof x === "string" ? x : "");
  const bool = (x: unknown, d: boolean) => (typeof x === "boolean" ? x : d);
  return {
    format: v.format === "pdf" ? "pdf" : "html",
    // An earlier version's "document" is the article.
    style: STYLES.includes(v.style as ExportStyle) ? v.style as ExportStyle : v.style === ("document" as string) ? "article" : DEFAULTS.style,
    textFont: str(v.textFont),
    codeFont: str(v.codeFont),
    fontSize: typeof v.fontSize === "number" && v.fontSize >= 6 && v.fontSize <= 48 ? v.fontSize : DEFAULTS.fontSize,
    draw: bool(v.draw, DEFAULTS.draw),
    colors: v.colors === "theme" ? "theme" : "paper",
    embedImages: bool(v.embedImages, DEFAULTS.embedImages),
    open: bool(v.open, DEFAULTS.open),
  };
}

/** `path` with the format's extension in place of an export's own. */
export function withFormatExtension(path: string, format: ExportFormat): string {
  return /\.(?:html?|pdf)$/i.test(path) ? path.replace(/\.(?:html?|pdf)$/i, `.${format}`) : path;
}

/** What the dialog is told about the document and the editor. */
export type ExportDialogContext = {
  /** The document's name, for the title. */
  name: string;
  /** Where the export goes by default, without its extension. */
  stem: string;
  /** The folder a relative path is in. */
  dir: string;
  /** The folder is trusted, so programs may draw the blocks. */
  trusted: boolean;
  /** The document has blocks a program draws. */
  hasDrawn: boolean;
  /** The buffer isn't Markdown: it is exported as a listing, which has
   * nothing to draw and no images. */
  listing: boolean;
  /** The document's files are on this computer (a PDF can be made). */
  local: boolean;
  /** The font families this computer has (`mono`: fixed-width ones). */
  fonts(mono: boolean): Promise<string[]>;
  /** The choices changed (or the dialog opened): draw the preview, at most
   * `room` cells, and hand it to `showExportPreview`. */
  preview(options: ExportOptions, room: PreviewRoom): void;
  /** Make the export. */
  run(options: ExportOptions): void;
  /** The dialog closed (exported or not): put the preview away. */
  closed(): void;
};

/** The room the preview has, in cells. */
export type PreviewRoom = { cols: number; rows: number };

/** What the preview shows: the page's picture, or why there is none. */
type Preview = { handle: number; cols: number; rows: number; caption: string } | { message: string };

type State = Kept & { path: string; error: string; ctx: ExportDialogContext; room: PreviewRoom; preview: Preview };

const MODE = "markdown-export-dialog";
/** The label column: labels are right-aligned into it (the panel is
 * mounted `labelAlign: "right"`), so every field opens on one column, and
 * notes and toggles indent into the field column after it. */
const LABEL_W = 12;
const NOTE_STYLE = { fg: "ui.menu_disabled_fg", italic: true } as const;
const RULE_STYLE = { fg: "ui.menu_disabled_fg" } as const;
/** Blank columns inside the frame, on either side. */
const PAD = 2;
/** The dialog's share of the screen, and the preview's of the dialog. */
const WIDTH_PCT = 94;
const HEIGHT_PCT = 92;
/** Columns between the form and the preview. */
const GAP = 3;
/** Rows of the dialog that are not the preview's picture: the frame, a
 * blank row above, the preview's heading and caption, and the rule, the
 * buttons and the blank rows around them below (one to spare). */
const CHROME_ROWS = 11;

let panel: FloatingWidgetPanel | null = null;
let state: State | null = null;

/** The room the preview's picture has on this screen. */
function previewRoom(): PreviewRoom {
  const screen = editor.getScreenSize();
  const inner = Math.floor(screen.width * WIDTH_PCT / 100) - 4;
  return {
    cols: Math.max(10, Math.floor((inner - GAP - 2 * PAD) / 2) - 1),
    rows: Math.max(6, Math.floor(screen.height * HEIGHT_PCT / 100) - CHROME_ROWS),
  };
}

function releasePreview(p: Preview): void {
  if ("handle" in p) editor.releaseProgramImage(p.handle);
}

/** Shows the page's picture (`loadImageFile`'s, which the dialog then owns
 * and lets go of), or a message in its place. Dropped when the dialog is
 * closed. */
export function showExportPreview(p: Preview): void {
  if (!state) {
    releasePreview(p);
    return;
  }
  const old = state.preview;
  state.preview = p;
  render();
  releasePreview(old);
}

function options(s: State): ExportOptions {
  const path = s.path.trim();
  return {
    format: s.format,
    path: path === "" || editor.pathIsAbsolute(path) ? path : editor.pathJoin(s.ctx.dir, path),
    style: s.style,
    textFont: s.textFont.trim(),
    codeFont: s.codeFont.trim(),
    fontSize: s.fontSize,
    draw: s.draw && s.ctx.trusted,
    colors: s.colors,
    embedImages: s.embedImages,
    open: s.open,
  };
}

function t(key: string, args?: Record<string, string>): string {
  return editor.t(key, args);
}

/** A section's heading: its name, and a quiet rule to the column's edge. */
function section(title: string): WidgetSpec {
  return divider({ title, style: RULE_STYLE });
}

function previewSpec(s: State): WidgetSpec {
  const p = s.preview;
  // Blank rows under a message keep the dialog's shape while the page is
  // drawn.
  return col(
    section(t("export.preview")),
    label("handle" in p ? p.caption : p.message, { style: NOTE_STYLE }),
    image("handle" in p ? p.handle : 0, s.room.rows),
  );
}

/** The form and the preview side by side, the dialog's own frame the only
 * box: each half under its sections' headings, a blank margin inside the
 * frame, and the buttons under a rule. */
function spec(s: State): WidgetSpec {
  return col(
    spacer(0),
    row(spacer(PAD), col(formSpec(s)), spacer(GAP), col(previewSpec(s)), spacer(PAD)),
    ...footerSpec(s),
  );
}

function formSpec(s: State): WidgetSpec {
  // A note under a field, in the field column (its wrapped lines too).
  const note = (msg: string) => label(msg, { labelWidth: LABEL_W, style: NOTE_STYLE, wrap: true });
  const children: WidgetSpec[] = [
    section(t("export.section_output")),
    radio(["HTML", "PDF"], {
      selectedIndex: s.format === "pdf" ? 1 : 0, label: t("export.format"), labelWidth: LABEL_W, key: "export-format",
    }),
    text({ value: s.path, label: t("export.path"), labelWidth: LABEL_W, fullWidth: true, key: "export-path" }),
  ];
  if (s.format === "pdf") children.push(note(s.ctx.local ? t("export.pdf_note") : t("export.pdf_remote")));
  children.push(
    spacer(0),
    section(t("export.section_page")),
    radio(STYLES.map((st) => t(`export.style_${st}`)), {
      selectedIndex: STYLES.indexOf(s.style), label: t("export.style"), labelWidth: LABEL_W, key: "export-style",
    }),
    note(t(`export.style_${s.style}_note`)),
  );
  if (s.style !== "terminal") {
    children.push(text({
      value: s.textFont, label: t("export.text_font"), labelWidth: LABEL_W, fullWidth: true, combo: true,
      placeholder: t("export.font_default"), key: "export-text-font",
    }));
  }
  children.push(
    text({
      value: s.codeFont, label: s.style === "terminal" ? t("export.font") : t("export.code_font"), labelWidth: LABEL_W,
      fullWidth: true, combo: true, placeholder: t("export.font_default"), key: "export-code-font",
    }),
    number(s.fontSize, { min: 6, max: 48, step: 1, integer: true, label: t("export.font_size"), labelWidth: LABEL_W, key: "export-size" }),
    radio([t("export.colors_paper"), t("export.colors_theme")], {
      selectedIndex: s.colors === "theme" ? 1 : 0, label: t("export.colors"), labelWidth: LABEL_W, key: "export-colors",
    }),
    spacer(0),
    section(t("export.section_options")),
  );
  // Toggles chip first, in the field column.
  const flag = (on: boolean, text: string, key: string, disabled = false) =>
    toggle(on, text, { key, labelWidth: LABEL_W, ...(disabled ? { disabled } : {}) });
  if (!s.ctx.listing) {
    children.push(flag(s.draw && s.ctx.trusted, t("export.draw"), "export-draw", !s.ctx.trusted));
    if (!s.ctx.trusted && s.ctx.hasDrawn) children.push(note(t("export.draw_untrusted")));
    children.push(flag(s.embedImages, t("export.embed_images"), "export-images"));
  }
  children.push(flag(s.open, t("export.open"), "export-open"));
  if (s.error) {
    children.push(spacer(0), label(`✗ ${s.error}`, { labelWidth: LABEL_W, style: { fg: "diagnostic.error_fg", bold: true }, wrap: true }));
  }
  return col(...children);
}

/** The buttons, right-aligned under a rule, each with its key. */
function footerSpec(s: State): WidgetSpec[] {
  return [
    spacer(0),
    divider({ style: RULE_STYLE }),
    spacer(0),
    row(
      flexSpacer(),
      button(t("export.cancel"), { key: "export-cancel", hint: "Esc" }),
      spacer(3),
      button(t("export.run"), {
        intent: "primary", key: "export-run", hint: "Ctrl+Enter", disabled: s.format === "pdf" && !s.ctx.local,
      }),
      spacer(PAD),
    ),
    spacer(0),
  ];
}

function render(): void {
  if (panel && state) panel.update(spec(state));
}

/** The preview is drawn again a moment after the last change. */
function changed(): void {
  if (state) state.ctx.preview(options(state), state.room);
}

function close(): void {
  const s = state;
  panel?.unmount();
  panel = null;
  state = null;
  if (!s) return;
  releasePreview(s.preview);
  s.ctx.closed();
}

function submit(): void {
  const s = state;
  if (!s) return;
  if (s.path.trim() === "") {
    s.error = editor.t("export.err_path");
    render();
    return;
  }
  if (s.format === "pdf" && !s.ctx.local) return;
  const o = options(s);
  // The folder's trust is not a choice: Draw is kept as the user left it.
  const keep: Kept = { ...o, draw: s.draw };
  delete (keep as Partial<ExportOptions>).path;
  editor.setGlobalState(KEPT_STATE, keep);
  const run = s.ctx.run;
  close();
  run(o);
}

/** The fonts offered for a font field: this computer's, narrowed by what
 * is typed. */
async function suggestFonts(key: string, typed: string): Promise<void> {
  const s = state;
  if (!s || !panel) return;
  const all = await s.ctx.fonts(key === "export-code-font");
  if (state !== s || !panel) return;
  const q = typed.trim().toLowerCase();
  const items = all.filter((f) => f.toLowerCase().includes(q) && f.toLowerCase() !== q).slice(0, 200);
  panel.setCompletions(key, items);
}

/** Opens the Export dialog. */
export function openExportDialog(ctx: ExportDialogContext): void {
  close();
  const k = kept();
  const path = `${ctx.stem}.${k.format}`;
  state = { ...k, path, error: "", ctx, room: previewRoom(), preview: { message: t("export.preview_wait") } };
  panel = new FloatingWidgetPanel();
  panel.mount(spec(state), {
    widthPct: WIDTH_PCT,
    heightPct: HEIGHT_PCT,
    focusMarker: true,
    labelAlign: "right",
    title: t("export.title", { name: ctx.name }),
    closable: true,
    mode: MODE,
  });
  panel.setFocusKey("export-run");
  changed();
}

function handle(e: WidgetEvt): void {
  const s = state!;
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  const index = typeof payload.index === "number" ? payload.index : -1;
  switch (e.event_type) {
    case "change":
      switch (e.widget_key) {
        case "export-path":
          if (typeof payload.value === "string") s.path = payload.value;
          if (s.error) {
            s.error = "";
            render();
          }
          return;
        case "export-text-font":
        case "export-code-font":
          if (typeof payload.value !== "string") return;
          if (e.widget_key === "export-text-font") s.textFont = payload.value;
          else s.codeFont = payload.value;
          void suggestFonts(e.widget_key, payload.value);
          changed();
          return;
        case "export-size":
          if (typeof payload.value === "number") s.fontSize = payload.value;
          changed();
          return;
        case "export-format": {
          s.format = index === 1 ? "pdf" : "html";
          // The path follows the format, when it names one.
          const path = withFormatExtension(s.path, s.format);
          if (path !== s.path) {
            s.path = path;
            panel?.setValue("export-path", path, editor.utf8ByteLength(path));
          }
          render();
          changed();
          return;
        }
        case "export-style":
          s.style = STYLES[index] ?? s.style;
          render();
          changed();
          return;
        case "export-colors":
          s.colors = index === 1 ? "theme" : "paper";
          changed();
          return;
      }
      return;
    case "completion_request":
      if (e.widget_key === "export-text-font" || e.widget_key === "export-code-font") {
        void suggestFonts(e.widget_key, e.widget_key === "export-text-font" ? s.textFont : s.codeFont);
      }
      return;
    case "completion_accept":
      if (e.widget_key) panel?.setCompletions(e.widget_key, []);
      return;
    case "focus":
      // Leaving a font field puts its list away.
      for (const key of ["export-text-font", "export-code-font"]) if (e.widget_key !== key) panel?.setCompletions(key, []);
      return;
    case "toggle": {
      const checked = typeof payload.checked === "boolean" ? payload.checked : null;
      if (e.widget_key === "export-draw") s.draw = checked ?? !s.draw;
      else if (e.widget_key === "export-images") s.embedImages = checked ?? !s.embedImages;
      else if (e.widget_key === "export-open") s.open = checked ?? !s.open;
      if (e.widget_key === "export-draw" || e.widget_key === "export-images") changed();
      return;
    }
    case "activate":
      if (e.widget_key === "export-run") submit();
      else if (e.widget_key === "export-cancel") close();
      return;
    case "cancel":
      close();
      return;
  }
}

/** The dialog's keys and events; call once at startup. */
export function registerExportDialog(): void {
  // The focused control answers a key first (a field types, a radio
  // steps, Tab walks the form); these are the dialog's own.
  editor.defineMode(MODE, [
    ["Return", "markdownExportDialogSubmit", "on:export-path"],
    ["C-Return", "markdownExportDialogSubmit"],
    ["Escape", "markdownExportDialogClose"],
  ], true, true);
  registerHandler("markdownExportDialogSubmit", () => submit());
  registerHandler("markdownExportDialogClose", () => close());
  // Typed text goes to the focused field.
  registerHandler("mode_text_input", (args: { text: string }) => {
    if (panel && state && args?.text) {
      panel.command(textInputChar(args.text));
    }
  });
  editor.on("widget_event", (e) => {
    const evt = e as WidgetEvt;
    if (panel && state && evt.panel_id === panel.id()) handle(evt);
  });
  // The screen changed size: the preview takes the room it has now.
  editor.on("resize", () => {
    if (!state) return;
    const room = previewRoom();
    if (room.cols === state.room.cols && room.rows === state.room.rows) return;
    state.room = room;
    render();
    changed();
  });
}
