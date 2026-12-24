/// <reference path="../lib/fresh.d.ts" />

/**
 * The Export dialog of "Export…": what to make (an HTML page or a
 * PDF), where, and how — the page typeset (headings in sizes) or as the
 * compose view shows it (one monospace face), its fonts, the document's
 * drawn blocks drawn by their programs or left as written, the page light or
 * in the editor's theme, its images put in the file, and the file opened once
 * it is made.
 *
 * One floating dialog: the form on the left, and on the right a picture of
 * the page as it will come out (drawn by the plugin, `ctx.preview`, and
 * handed back with `showExportPreview`), drawn again as the choices change.
 * A design's fonts that aren't installed are offered for download
 * (`showExportFonts`).
 * The choices are kept for the next export; the path is the document's own,
 * with the format's extension, each time.
 */

import {
  FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, divider, dropdown, flexSpacer, image, label,
  number, radio, row, scroll, spacer, text, textInputChar, toggle,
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
  /** Draw the front matter's title, subtitle, author and date as a title
   * block over the text, as Pandoc and most Jekyll and Hugo themes do.
   * Off: the front matter is the file's metadata only, and the text's own
   * `#` headings are its titles. */
  titleBlock: boolean;
  /** Open the file once it is made. */
  open: boolean;
  /** Open the folder it is in once it is made. */
  openFolder: boolean;
};

/** The choices kept between exports (not the path: each document's own). */
type Kept = Omit<ExportOptions, "path">;

const KEPT_STATE = "exportOptions";
const DEFAULTS: Kept = {
  format: "html", style: "book", textFont: "", codeFont: "", fontSize: 16,
  draw: true, colors: "paper", embedImages: true, titleBlock: false, open: false, openFolder: false,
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
    titleBlock: bool(v.titleBlock, DEFAULTS.titleBlock),
    open: bool(v.open, DEFAULTS.open),
    openFolder: bool(v.openFolder, DEFAULTS.openFolder),
  };
}

/** Where each document was last exported, by its default stem: the next
 * export starts there, in that export's name. */
const PATHS_STATE = "exportPaths";

function savedPath(stem: string): string | null {
  const v = editor.getGlobalState(PATHS_STATE) as Record<string, unknown> | null;
  const p = v && typeof v === "object" ? v[stem] : null;
  return typeof p === "string" && p !== "" ? p : null;
}

function savePath(stem: string, path: string): void {
  const v = editor.getGlobalState(PATHS_STATE) as Record<string, unknown> | null;
  editor.setGlobalState(PATHS_STATE, { ...(v && typeof v === "object" ? v : {}), [stem]: path });
}

/** `path` as Save to shows it: relative to the document's folder `dir`
 * when it is in it (`paper.pdf`, `out/paper.pdf`), else in full. A short
 * value fits the field, so what is edited is what is seen.
 *
 * Either separator is one: `pathJoin` writes `/` and a Windows folder
 * comes with `\`, so `C:\docs` holds `C:/docs/paper.pdf`. */
export function shownPath(path: string, dir: string): string {
  if (dir === "") return path;
  const slashed = (p: string) => p.replace(/\\/g, "/");
  const d = slashed(dir);
  const base = d.endsWith("/") ? d : d + "/";
  return slashed(path).startsWith(base) && path.length > base.length ? path.slice(base.length) : path;
}

/** Whether Save to's `typed` value is outside the document's folder: a
 * full path, or one that climbs out with `..`. */
export function leavesFolder(typed: string, dir: string): boolean {
  const t = typed.trim();
  if (t === "") return false;
  if (editor.pathIsAbsolute(t)) return shownPath(t, dir) === t;
  return t.split(/[\\/]/).includes("..");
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
  /** The document's front matter has a title: a title block can be drawn
   * from it (with its subtitle, author and date). */
  frontMatter: boolean;
  /** This build of Fresh has the typesetter (a PDF and the preview can be
   * made). */
  typesetter: boolean;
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
type Preview = { handle: number; cols: number; rows: number; pages: number } | { message: string };

/** Fonts the page wants that aren't installed (`showExportFonts`). */
export type FontOffer = {
  /** Those that can be downloaded, for the note. */
  families: string[];
  /** Downloads them: null once they are installed, else why not;
   * `progress` says how far it has got. Null where the editor can't
   * download them (the note names them all the same). */
  download: ((progress: (message: string) => void) => Promise<string | null>) | null;
  /** Those Fontsource doesn't have under an open license: named, with no
   * offer. */
  unavailable: string[];
};

/** The fonts the dialog offers, and their download under way, failed or
 * done (`done`: those it downloaded). */
type Fonts = { offer: FontOffer | null; busy: string; error: string; done: string };

/** What is at the path now: a file the export replaces, or no folder yet,
 * which the export makes. */
type Target = { replaces: boolean; newFolder: string };

type State = Kept & {
  path: string; error: string; ctx: ExportDialogContext; room: PreviewRoom; preview: Preview; fonts: Fonts; target: Target;
  /** The key of the control that has the focus. */
  focus: string;
};

const MODE = "markdown-export-dialog";
const NOTE_STYLE = { fg: "ui.menu_disabled_fg", italic: true } as const;
const RULE_STYLE = { fg: "ui.menu_disabled_fg" } as const;
/** Blank columns inside the frame, on either side. */
const PAD = 2;
/** The dialog's share of the screen. */
const WIDTH_PCT = 94;
const HEIGHT_PCT = 92;
/** Columns between the form and the preview. */
const GAP = 3;
/** Columns a panel with a focus marker opens each row with. */
const GUTTER = 2;
/** The least room, inside the frame, the form and the preview side by side
 * take; on a smaller screen the form has the dialog to itself. */
const TWO_COLUMNS_MIN = { cols: 68, rows: 16 };
/** Below this many rows inside the frame the buttons go without the blank
 * rows around them. */
const ROOMY_ROWS = 26;
/** The label column's narrowest and widest: labels are right-aligned into
 * it (the panel is mounted `labelAlign: "right"`), so every field opens on
 * one column, and notes and toggles indent into the field column after
 * it. */
const LABEL_MIN = 6;
const LABEL_MAX = 16;
/** Columns a row is kept short of the form's estimated width by, so one
 * that is judged to fit does. */
const SLACK = 2;

let panel: FloatingWidgetPanel | null = null;
let state: State | null = null;

/** How the dialog fits this screen, the part that follows from its size
 * alone. */
type Frame = {
  /** The preview beside the form; false: the form alone. */
  twoColumns: boolean;
  /** The form column's width, its gutter included and its scrollbar's
   * column not. */
  formCols: number;
  /** Rows inside the frame. */
  rows: number;
  /** The buttons without the blank rows around them. */
  compactFooter: boolean;
  /** The preview's picture's room (none without the preview). */
  room: PreviewRoom;
};

function frame(): Frame {
  const screen = editor.getScreenSize();
  // Inside the ring, less the two columns a dialog keeps on its right to
  // mirror the focus-marker gutter on its left.
  const cols = Math.floor(screen.width * WIDTH_PCT / 100) - 2 - GUTTER;
  const rows = Math.floor(screen.height * HEIGHT_PCT / 100) - 2;
  const twoColumns = cols >= TWO_COLUMNS_MIN.cols && rows >= TWO_COLUMNS_MIN.rows;
  const compactFooter = rows < ROOMY_ROWS;
  // The form and the preview share what the margins and the gap leave; the
  // form's window keeps a column for its scrollbar.
  const share = twoColumns ? Math.floor((cols - GAP - 2 * PAD) / 2) : cols - 2 * PAD;
  const formCols = share - 1;
  // The picture starts under its heading, past the gutter, and leaves a
  // column for its window's scrollbar; above it the blank top row and its
  // heading; below it the footer and a row to spare.
  const room = twoColumns
    ? {
      cols: Math.max(10, share - GUTTER - 1),
      rows: Math.max(4, rows - 1 - 1 - footerRows(compactFooter) - 1),
    }
    : { cols: 0, rows: 0 };
  return { twoColumns, formCols, rows, compactFooter, room };
}

function footerRows(compact: boolean): number {
  return compact ? 2 : 5;
}

function width(text: string): number {
  return editor.stringWidth(text);
}

/** Rows a `text` takes wrapped into `room` columns. */
function wrappedRows(text: string, room: number): number {
  if (room <= 0) return 1;
  // Words don't break, so a wrapped row is a little short of full.
  return Math.max(1, Math.ceil(width(text) / Math.max(1, room - 4)));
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

/** How far the drawing of the preview has got: shown only while there is no
 * picture yet. A picture stays until the next one replaces it, so the
 * preview never goes blank while it is drawn again. */
export function showExportProgress(message: string): void {
  if (!state || "handle" in state.preview) return;
  state.preview = { message };
  render();
}

/** Offers the fonts the page wants (none: `null`), with a button that
 * downloads them. Kept while a download is under way. */
export function showExportFonts(offer: FontOffer | null): void {
  if (!state || state.fonts.busy) return;
  const key = (o: FontOffer | null) => o ? `${o.families.join("\n")}|${o.unavailable.join("\n")}|${o.download !== null}` : "";
  const was = key(state.fonts.offer);
  state.fonts.offer = offer && (offer.families.length > 0 || offer.unavailable.length > 0) ? offer : null;
  if (key(state.fonts.offer) !== was) render();
}

/** Downloads the fonts offered, then draws the preview again in them. */
async function downloadFonts(): Promise<void> {
  const s = state;
  const download = s?.fonts.offer?.download;
  if (!s || !download || s.fonts.busy) return;
  s.fonts.error = "";
  s.fonts.busy = t("export.fonts_starting");
  render();
  let failed: string | null;
  try {
    failed = await download((message) => {
      if (state !== s) return;
      s.fonts.busy = message;
      render();
    });
  } catch (e) {
    failed = e instanceof Error ? e.message : String(e);
  }
  if (state !== s) return;
  s.fonts.busy = "";
  if (failed !== null) s.fonts.error = failed;
  else {
    s.fonts.done = s.fonts.offer?.families.join(", ") ?? "";
    // The button goes with the offer: the focus goes back to the font.
    s.fonts.offer = s.fonts.offer && s.fonts.offer.unavailable.length > 0
      ? { ...s.fonts.offer, families: [], download: null }
      : null;
    // The Terminal style has no text font: its code font, then.
    if (s.focus === "export-fonts") panel?.setFocusKey(s.style === "terminal" ? "export-code-font" : "export-text-font");
  }
  render();
  changed();
}

/** Why a PDF can't be made, as a message key, when the format is PDF and
 * it can't: this Fresh has no typesetter. (Where the document is doesn't
 * matter: the typesetter hands back the PDF's bytes, written through the
 * document's own filesystem as an HTML page is, on another machine too.) */
function pdfBlocked(s: State): string | null {
  return s.format === "pdf" && !s.ctx.typesetter ? "export.no_pdf" : null;
}

function options(s: State): ExportOptions {
  const typed = s.path.trim();
  // A name with no extension gets the format's: a page or a PDF without
  // one is not opened as either.
  const named = typed !== "" && !/[\\/]$/.test(typed);
  const path = named && editor.pathExtname(typed) === "" ? `${typed}.${s.format}` : typed;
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
    titleBlock: s.titleBlock && s.ctx.frontMatter,
    open: s.open,
    openFolder: s.openFolder,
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
  // The page as wide as the column, cut at the bottom of the room: the
  // rest scrolls into view, with the wheel or, once Tab has focused the
  // page, the arrow and page keys.
  // A PDF's heading counts its pages, so a page too many shows as the
  // choices change (a web page has none).
  if ("handle" in p) {
    const page = image(p.handle, p.rows, { key: "export-preview-page", focusable: true });
    const title = s.format === "pdf" ? t("export.preview_pages", { count: p.pages.toLocaleString() }) : t("export.preview");
    return col(section(title), scroll([page], { key: "export-preview" }));
  }
  // While there is no picture, why; and blank rows under it, so the dialog
  // keeps its shape while the page is drawn.
  return col(
    section(t("export.preview")),
    label(p.message, { style: NOTE_STYLE, wrap: true }),
    image(0, Math.max(1, s.room.rows - 1)),
  );
}

/** The form and the preview side by side, the dialog's own frame the only
 * box: each half under its sections' headings, a blank margin inside the
 * frame, and the buttons under a rule. A screen too small for both has the
 * form alone. The form fits itself to the screen (`formSpec`), and what
 * still does not fit scrolls, the buttons staying put under it. */
function spec(s: State): WidgetSpec {
  const f = frame();
  const form = formSpec(s, f);
  const scrolled = scroll([form.spec], { key: "export-form" });
  const body = f.twoColumns
    ? row(spacer(PAD), scrolled, spacer(GAP), col(previewSpec(s)), spacer(PAD))
    : row(spacer(PAD), scrolled, spacer(PAD));
  return col(...(form.top ? [spacer(0)] : []), body, ...footerSpec(s, f));
}

/** A row of the form, the rows it takes at the form's width, and, for one
 * the form can go without, when it goes: the lowest first. */
type Item = { spec: WidgetSpec; rows: number; drop?: number };

/** The form, and whether the dialog keeps its blank top row. */
function formSpec(s: State, f: Frame): { spec: WidgetSpec; top: boolean } {
  // The label column: the longest label, in this language.
  const labels = ["format", "path", "style", "text_font", "code_font", "font", "font_size", "colors"]
    .map((k) => t(`export.${k}`));
  const lw = Math.min(LABEL_MAX, Math.max(LABEL_MIN, ...labels.map(width)));
  // The field column: past the gutter, the labels and their ": ".
  const fieldCols = f.formCols - GUTTER - lw - 2;
  const items: Item[] = [];
  const add = (spec: WidgetSpec, rows = 1, drop?: number) => items.push({ spec, rows, drop });
  // A note under a field, in the field column (its wrapped lines too).
  const note = (msg: string, drop?: number) =>
    add(label(msg, { labelWidth: lw, style: NOTE_STYLE, wrap: true }), wrappedRows(msg, fieldCols), drop);
  // A choice: its options in a row when they fit in one, else a list that
  // drops down.
  const choice = (opts: string[], selectedIndex: number, name: string, key: string) => {
    const one = GUTTER + lw + 2 + opts.reduce((n, o) => n + 4 + width(o), 0) + 2 * (opts.length - 1);
    add(one <= f.formCols - SLACK
      ? radio(opts, { selectedIndex, label: name, labelWidth: lw, key })
      : dropdown(opts, { selectedIndex, label: name, labelWidth: lw, key }));
  };
  // The blank row before a section goes early when rows run short; the
  // sections' headings late, the fields are their own names.
  const gap = () => add(spacer(0), 1, 3);
  const heading = (key: string) => add(section(t(key)), 1, 5);
  // The dialog's blank top row, the last to go.
  const top = { spec: spacer(0), rows: 1, drop: 6 };
  items.push(top);

  heading("export.section_output");
  choice(["HTML", "PDF"], s.format === "pdf" ? 1 : 0, t("export.format"), "export-format");
  // A path too long for the field shows its end: the file's name.
  add(text({ value: s.path, label: t("export.path"), labelWidth: lw, fullWidth: true, elide: "head", key: "export-path" }));
  const blocked = pdfBlocked(s);
  if (blocked) note(t(blocked));
  if (s.target.replaces) note(t("export.replaces", { name: editor.pathBasename(options(s).path) }));
  if (s.target.newFolder) note(t("export.new_folder", { dir: s.target.newFolder }));
  else if (leavesFolder(s.path, s.ctx.dir)) note(t("export.outside_folder", { dir: editor.pathDirname(options(s).path) }));
  gap();
  heading("export.section_page");
  choice(STYLES.map((st) => t(`export.style_${st}`)), STYLES.indexOf(s.style), t("export.style"), "export-style");
  if (s.style !== "terminal") {
    add(text({
      value: s.textFont, label: t("export.text_font"), labelWidth: lw, fullWidth: true, combo: true,
      placeholder: t("export.font_default"), key: "export-text-font",
    }));
  }
  add(text({
    value: s.codeFont, label: s.style === "terminal" ? t("export.font") : t("export.code_font"), labelWidth: lw,
    fullWidth: true, combo: true, placeholder: t("export.font_default"), key: "export-code-font",
  }));
  add(number(s.fontSize, { min: 6, max: 48, step: 1, integer: true, label: t("export.font_size"), labelWidth: lw, key: "export-size" }));
  choice([t("export.colors_paper"), t("export.colors_theme")], s.colors === "theme" ? 1 : 0, t("export.colors"), "export-colors");
  // The design's fonts, when they aren't installed: a button downloads
  // them, under the note that names them. The button stays while they
  // download, so the focus Enter left on it stays there too.
  const offer = s.fonts.offer;
  if (offer && offer.families.length > 0) {
    const names = offer.families.join(", ");
    // Offered only where it can be downloaded; elsewhere just named.
    note(offer.download ? t("export.fonts_missing", { names }) : t("export.fonts_absent", { names }));
    if (offer.download) add(row(spacer(lw + 2), button(t("export.fonts_download"), { key: "export-fonts" })));
  }
  if (offer && offer.unavailable.length > 0) note(t("export.fonts_unavailable", { names: offer.unavailable.join(", ") }));
  if (s.fonts.busy) note(s.fonts.busy);
  if (s.fonts.error) note(`✗ ${s.fonts.error}`);
  if (s.fonts.done) note(`✓ ${t("export.fonts_done", { names: s.fonts.done })}`);
  gap();
  heading("export.section_options");
  // Toggles chip first: in the field column when each one's words fit on
  // its row there, else from the gutter, so they wrap less.
  const flags: [boolean, string, string, boolean][] = [];
  if (!s.ctx.listing) {
    flags.push([s.draw && s.ctx.trusted, t("export.draw"), "export-draw", !s.ctx.trusted]);
    flags.push([s.embedImages, t("export.embed_images"), "export-images", false]);
    if (s.ctx.frontMatter) flags.push([s.titleBlock, t("export.title_block"), "export-title-block", false]);
  }
  flags.push([s.open, t("export.open"), "export-open", false]);
  flags.push([s.openFolder, t("export.open_folder"), "export-open-folder", false]);
  const chip = 4;
  const indent = flags.every(([, text]) => GUTTER + lw + 2 + chip + width(text) <= f.formCols - SLACK) ? lw : 0;
  const head = GUTTER + (indent ? indent + 2 : 0) + chip;
  for (const [on, text, key, disabled] of flags) {
    add(
      toggle(on, text, { key, labelWidth: indent, ...(disabled ? { disabled } : {}) }),
      wrappedRows(text, f.formCols - head),
    );
    if (key === "export-draw" && !s.ctx.trusted && s.ctx.hasDrawn) note(t("export.draw_untrusted"), 4);
  }
  if (s.error) {
    const msg = `✗ ${s.error}`;
    add(spacer(0), 1, 3);
    add(label(msg, { labelWidth: lw, style: { fg: "diagnostic.error_fg", bold: true }, wrap: true }), wrappedRows(msg, fieldCols));
  }
  // What doesn't fit goes, the least needed first, so the buttons stay on
  // the screen.
  const budget = f.rows - footerRows(f.compactFooter);
  let rows = items.reduce((n, i) => n + i.rows, 0);
  const ranks = [...new Set(items.map((i) => i.drop).filter((d): d is number => d !== undefined))].sort((a, b) => a - b);
  const dropped = new Set<number>();
  for (const rank of ranks) {
    if (rows <= budget) break;
    dropped.add(rank);
    rows -= items.filter((i) => i.drop === rank).reduce((n, i) => n + i.rows, 0);
  }
  const kept = items.filter((i) => i !== top && (i.drop === undefined || !dropped.has(i.drop)));
  return { spec: col(...kept.map((i) => i.spec)), top: !dropped.has(top.drop) };
}

/** The buttons, right-aligned under a rule, each with its key; on a short
 * screen, without the blank rows around them. */
function footerSpec(s: State, f: Frame): WidgetSpec[] {
  const buttons = row(
    flexSpacer(),
    button(t("export.cancel"), { key: "export-cancel", hint: "Esc" }),
    spacer(3),
    // Alt+Enter, the shortcut every terminal sends (Ctrl+Enter reaches
    // only those with the kitty keyboard protocol; tmux sends it as Enter).
    button(t(s.target.replaces ? "export.replace" : "export.run"), {
      intent: "primary", key: "export-run", hint: "Alt+Enter", disabled: pdfBlocked(s) !== null,
    }),
    spacer(PAD),
  );
  const rule = divider({ style: RULE_STYLE });
  return f.compactFooter ? [rule, buttons] : [spacer(0), rule, spacer(0), buttons, spacer(0)];
}

function render(): void {
  if (panel && state) panel.update(spec(state));
}

/** Looks at what is at the path, for the notes under it: a file there, or
 * no folder yet. */
async function checkTarget(): Promise<void> {
  const s = state;
  if (!s) return;
  const path = options(s).path;
  const dir = path === "" ? "" : editor.pathDirname(path);
  const [there, folder] = path === "" ? [false, true] : await Promise.all([editor.fileExistsAsync(path), editor.fileExistsAsync(dir)]);
  // The path changed while it looked: the later look answers.
  if (state !== s || options(s).path !== path) return;
  const target: Target = { replaces: there, newFolder: folder || dir === "" ? "" : dir };
  if (target.replaces !== s.target.replaces || target.newFolder !== s.target.newFolder) {
    s.target = target;
    render();
  }
}

/** The preview is drawn again a moment after the last change. */
function changed(): void {
  // Without the preview's column there is nothing to draw.
  if (state && state.room.cols > 0) state.ctx.preview(options(state), state.room);
}

/** Keeps the dialog's choices for the next export, cancelled or not. */
function keep(s: State): void {
  // The folder's trust is not a choice, nor is a document without a title
  // to set: Draw and the title block are kept as the user left them.
  const o = options(s);
  const k: Kept = { ...o, draw: s.draw, titleBlock: s.titleBlock };
  delete (k as Partial<ExportOptions>).path;
  editor.setGlobalState(KEPT_STATE, k);
}

function close(): void {
  const s = state;
  panel?.unmount();
  panel = null;
  state = null;
  if (!s) return;
  keep(s);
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
  if (pdfBlocked(s) !== null) return;
  const o = options(s);
  savePath(s.ctx.stem, o.path);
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
  const path = shownPath(withFormatExtension(savedPath(ctx.stem) ?? `${ctx.stem}.${k.format}`, k.format), ctx.dir);
  state = {
    ...k, path, error: "", ctx, room: frame().room, preview: { message: t("export.preview_wait") },
    fonts: { offer: null, busy: "", error: "", done: "" }, target: { replaces: false, newFolder: "" }, focus: "export-run",
  };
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
  // As tall as `heightPct`, so the form's window has rows to take.
  editor.floatingPanelControl(panel.id(), "fill", 1);
  panel.setFocusKey("export-run");
  changed();
  void checkTarget();
}

function handle(e: WidgetEvt): void {
  const s = state!;
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  const index = typeof payload.index === "number" ? payload.index : -1;
  switch (e.event_type) {
    case "change":
      switch (e.widget_key) {
        case "export-path": {
          const outside = leavesFolder(s.path, s.ctx.dir);
          if (typeof payload.value === "string") s.path = payload.value;
          if (s.error || leavesFolder(s.path, s.ctx.dir) !== outside) {
            s.error = "";
            render();
          }
          void checkTarget();
          return;
        }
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
          void checkTarget();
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
      s.focus = e.widget_key ?? "";
      // Leaving a font field puts its list away.
      for (const key of ["export-text-font", "export-code-font"]) if (e.widget_key !== key) panel?.setCompletions(key, []);
      return;
    case "toggle": {
      const checked = typeof payload.checked === "boolean" ? payload.checked : null;
      if (e.widget_key === "export-draw") s.draw = checked ?? !s.draw;
      else if (e.widget_key === "export-images") s.embedImages = checked ?? !s.embedImages;
      else if (e.widget_key === "export-title-block") s.titleBlock = checked ?? !s.titleBlock;
      else if (e.widget_key === "export-open") s.open = checked ?? !s.open;
      else if (e.widget_key === "export-open-folder") s.openFolder = checked ?? !s.openFolder;
      else return;
      // The spec says what is checked, so the box changes only when it is
      // drawn again.
      render();
      // Opening the file or its folder doesn't change the page.
      if (e.widget_key !== "export-open" && e.widget_key !== "export-open-folder") changed();
      return;
    }
    case "activate":
      if (e.widget_key === "export-run") submit();
      else if (e.widget_key === "export-cancel") close();
      else if (e.widget_key === "export-fonts") void downloadFonts();
      return;
    case "cancel":
      close();
      return;
  }
}

/** The dialog's keys and events; call once at startup. */
export function registerExportDialog(): void {
  // The focused control answers a key first (a field types, a radio
  // steps, Tab walks the form); these are the dialog's own. Ctrl+Enter
  // and Alt+Enter export from any control: many terminals (tmux among
  // them) send Ctrl+Enter as a plain Enter, Alt+Enter gets through.
  editor.defineMode(MODE, [
    ["Return", "markdownExportDialogSubmit", "on:export-path"],
    ["C-Return", "markdownExportDialogSubmit", "shortcut"],
    ["M-Return", "markdownExportDialogSubmit", "shortcut"],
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
    // The form fits itself to the new size; the preview is drawn again
    // when its room changed.
    const room = frame().room;
    const same = room.cols === state.room.cols && room.rows === state.room.rows;
    state.room = room;
    render();
    if (!same) changed();
  });
}
