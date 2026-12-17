/// <reference path="../lib/fresh.d.ts" />

/**
 * The Export dialog of "Markdown: Export…" and "Print…": what to make (an
 * HTML page, a PDF, or the page printed on a printer), where, and how — the
 * page typeset (headings in sizes) or as the compose view shows it (one
 * monospace face), its fonts, the document's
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
  FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, divider, flexSpacer, hintBar, image, label,
  number, radio, row, spacer, text, textInputChar, toggle,
} from "../lib/widgets.ts";

const editor = getEditor();

/** An HTML page, a PDF, or the PDF sent to a printer. */
export type ExportFormat = "html" | "pdf" | "printer";

/** The formats, in the order the dialog offers them. */
const FORMATS: ExportFormat[] = ["html", "pdf", "printer"];
export type ExportStyle = "book" | "article" | "modern" | "magazine" | "terminal";

/** The styles, in the order the dialog offers them. */
const STYLES: ExportStyle[] = ["book", "article", "modern", "magazine", "terminal"];

/** What an export makes, and how. */
export type ExportOptions = {
  format: ExportFormat;
  /** The file to write (not for a printer). */
  path: string;
  /** The printer to print on, empty for the default one. */
  printer: string;
  /** How many copies to print. */
  copies: number;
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

/** The choices kept between exports (not the path: each document's own).
 * The format kept is the file's (HTML or PDF): "Export…" opens with it,
 * and "Print…" with the printer. */
type Kept = Omit<ExportOptions, "path">;

const KEPT_STATE = "exportOptions";
const DEFAULTS: Kept = {
  format: "html", printer: "", copies: 1, style: "book", textFont: "", codeFont: "", fontSize: 16,
  draw: true, colors: "paper", embedImages: true, open: false,
};

function kept(): Kept {
  const v = editor.getGlobalState(KEPT_STATE) as Partial<Kept> | null;
  if (!v || typeof v !== "object") return { ...DEFAULTS };
  const str = (x: unknown) => (typeof x === "string" ? x : "");
  const bool = (x: unknown, d: boolean) => (typeof x === "boolean" ? x : d);
  return {
    format: v.format === "pdf" ? "pdf" : "html",
    printer: str(v.printer),
    copies: typeof v.copies === "number" && v.copies >= 1 && v.copies <= 99 ? Math.floor(v.copies) : DEFAULTS.copies,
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
  /** The document's files are on this computer (a PDF can be made). */
  local: boolean;
  /** The font families this computer has (`mono`: fixed-width ones). */
  fonts(mono: boolean): Promise<string[]>;
  /** The printers this computer can print on. */
  printers(): Promise<string[]>;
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

type State = Kept & {
  path: string; error: string; ctx: ExportDialogContext; room: PreviewRoom; preview: Preview;
  /** The file's format, for when the printer is chosen and then left. */
  fileFormat: "html" | "pdf";
};

const MODE = "markdown-export-dialog";
const LABEL_W = 12;
const NOTE_STYLE = { fg: "ui.menu_disabled_fg", italic: true } as const;
/** The dialog's share of the screen, and the preview's of the dialog. */
const WIDTH_PCT = 94;
const HEIGHT_PCT = 92;
/** Columns between the form and the preview. */
const GAP = 3;
/** Rows of the dialog that are not the preview's picture: the frame, the
 * preview's heading, and the buttons and hints below. */
const CHROME_ROWS = 8;

let panel: FloatingWidgetPanel | null = null;
let state: State | null = null;

/** The room the preview's picture has on this screen. */
function previewRoom(): PreviewRoom {
  const screen = editor.getScreenSize();
  const inner = Math.floor(screen.width * WIDTH_PCT / 100) - 4;
  return {
    cols: Math.max(10, Math.floor((inner - GAP) / 2) - 1),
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
    printer: s.printer.trim(),
    copies: s.copies,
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

function previewSpec(s: State): WidgetSpec {
  const p = s.preview;
  const heading = `${t("export.preview")} · ${"handle" in p ? p.caption : p.message}`;
  // Blank rows under a message keep the dialog's shape while the page is
  // drawn.
  return col(label(heading, { style: NOTE_STYLE }), image("handle" in p ? p.handle : 0, s.room.rows));
}

/** The form and the preview side by side, the dialog's own frame the only
 * box: the two halves are told apart by what is in them. */
function spec(s: State): WidgetSpec {
  return col(
    row(col(formSpec(s)), spacer(GAP), col(previewSpec(s))),
    spacer(0),
    ...footerSpec(s),
  );
}

function formSpec(s: State): WidgetSpec {
  const indent = () => label("", { labelWidth: LABEL_W });
  const note = (msg: string) => label(msg, { labelWidth: LABEL_W, style: NOTE_STYLE, wrap: true });
  const printing = s.format === "printer";
  const children: WidgetSpec[] = [
    radio(["HTML", "PDF", t("export.format_printer")], {
      selectedIndex: FORMATS.indexOf(s.format), label: t("export.format"), labelWidth: LABEL_W, key: "export-format",
    }),
  ];
  if (printing) {
    children.push(
      text({
        value: s.printer, label: t("export.printer"), labelWidth: LABEL_W, fullWidth: true, combo: true,
        placeholder: t("export.printer_default"), key: "export-printer",
      }),
      number(s.copies, { min: 1, max: 99, step: 1, integer: true, label: t("export.copies"), labelWidth: LABEL_W, key: "export-copies" }),
    );
  } else {
    children.push(text({ value: s.path, label: t("export.path"), labelWidth: LABEL_W, fullWidth: true, key: "export-path" }));
  }
  if (s.format !== "html") {
    children.push(note(!s.ctx.local ? t("export.pdf_remote") : printing ? t("export.printer_note") : t("export.pdf_note")));
  }
  children.push(
    spacer(0),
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
    row(indent(), toggle(s.draw && s.ctx.trusted, t("export.draw"), { key: "export-draw", disabled: !s.ctx.trusted })),
  );
  if (!s.ctx.trusted && s.ctx.hasDrawn) children.push(note(t("export.draw_untrusted")));
  // A PDF, printed or not, has its pictures in it; only an HTML page links
  // to them, and only a file is opened.
  if (s.format === "html") children.push(row(indent(), toggle(s.embedImages, t("export.embed_images"), { key: "export-images" })));
  if (!printing) children.push(row(indent(), toggle(s.open, t("export.open"), { key: "export-open" })));
  if (s.error) {
    children.push(label(`✗ ${s.error}`, { labelWidth: LABEL_W, style: { fg: "diagnostic.error_fg", bold: true }, wrap: true }));
  }
  return col(...children);
}

function footerSpec(s: State): WidgetSpec[] {
  const run = s.format === "printer" ? t("export.print") : t("export.run");
  return [
    row(
      flexSpacer(),
      button(t("export.cancel"), { key: "export-cancel", hint: "Esc" }),
      spacer(3),
      button(run, {
        intent: "primary", key: "export-run", hint: "Ctrl+Enter", disabled: s.format !== "html" && !s.ctx.local,
      }),
      spacer(1),
    ),
    hintBar([
      { keys: "Tab", label: t("export.hint_next") },
      { keys: "Ctrl+Enter", label: run },
      { keys: "Esc", label: t("export.cancel") },
    ]),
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
  if (s.format !== "printer" && s.path.trim() === "") {
    s.error = editor.t("export.err_path");
    render();
    return;
  }
  if (s.format !== "html" && !s.ctx.local) return;
  const o = options(s);
  // The folder's trust is not a choice: Draw is kept as the user left it;
  // and the format kept is the file's.
  const keep: Kept = { ...o, draw: s.draw, format: s.fileFormat };
  delete (keep as Partial<ExportOptions>).path;
  editor.setGlobalState(KEPT_STATE, keep);
  const run = s.ctx.run;
  close();
  run(o);
}

/** The fields that offer a list as they are typed in. */
const LISTED = ["export-text-font", "export-code-font", "export-printer"];

/** What a listed field offers: this computer's fonts, or its printers,
 * narrowed by what is typed. */
async function suggest(key: string, typed: string): Promise<void> {
  const s = state;
  if (!s || !panel) return;
  const all = key === "export-printer" ? await s.ctx.printers() : await s.ctx.fonts(key === "export-code-font");
  if (state !== s || !panel) return;
  const q = typed.trim().toLowerCase();
  const items = all.filter((f) => f.toLowerCase().includes(q) && f.toLowerCase() !== q).slice(0, 200);
  panel.setCompletions(key, items);
}

/** Opens the Export dialog; `print`: as "Print…", the printer chosen. */
export function openExportDialog(ctx: ExportDialogContext, print = false): void {
  close();
  const k = kept();
  const fileFormat = k.format === "pdf" ? "pdf" : "html";
  const path = `${ctx.stem}.${fileFormat}`;
  state = {
    ...k, format: print ? "printer" : fileFormat, fileFormat, path, error: "", ctx, room: previewRoom(),
    preview: { message: t("export.preview_wait") },
  };
  panel = new FloatingWidgetPanel();
  panel.mount(spec(state), {
    widthPct: WIDTH_PCT,
    heightPct: HEIGHT_PCT,
    focusMarker: true,
    title: t(print ? "export.print_title" : "export.title", { name: ctx.name }),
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
          void suggest(e.widget_key, payload.value);
          changed();
          return;
        case "export-printer":
          if (typeof payload.value !== "string") return;
          s.printer = payload.value;
          void suggest(e.widget_key, payload.value);
          return;
        case "export-copies":
          if (typeof payload.value === "number") s.copies = payload.value;
          return;
        case "export-size":
          if (typeof payload.value === "number") s.fontSize = payload.value;
          changed();
          return;
        case "export-format": {
          s.format = FORMATS[index] ?? s.format;
          if (s.format !== "printer") s.fileFormat = s.format;
          // The path follows the format, when it names one.
          s.path = withFormatExtension(s.path, s.fileFormat);
          render();
          if (s.format !== "printer") panel?.setValue("export-path", s.path, editor.utf8ByteLength(s.path));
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
      if (e.widget_key && LISTED.includes(e.widget_key)) {
        const typed = { "export-text-font": s.textFont, "export-code-font": s.codeFont, "export-printer": s.printer }[e.widget_key];
        void suggest(e.widget_key, typed ?? "");
      }
      return;
    case "completion_accept":
      if (e.widget_key) panel?.setCompletions(e.widget_key, []);
      return;
    case "focus":
      // Leaving a listed field puts its list away.
      for (const key of LISTED) if (e.widget_key !== key) panel?.setCompletions(key, []);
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
    ["Return", "markdownExportDialogSubmit", "on:export-copies"],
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
