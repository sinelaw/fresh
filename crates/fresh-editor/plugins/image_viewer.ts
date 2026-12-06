/// <reference path="./lib/fresh.d.ts" />

const editor = getEditor();

/**
 * Image Viewer: an image file opens as the picture, not as its bytes.
 *
 * Fresh draws no image format itself. A program that shows pictures in kitty
 * does — by default `kitten icat`, kitty's own tool, which reads PNG, JPEG,
 * GIF, WebP, BMP and TIFF (and anything ImageMagick reads, where that is
 * installed). It runs in a terminal no pane shows, sized to the pane the file
 * opened in (`captureProgramImage`), and what it draws is shown in a
 * read-only buffer that takes the file's place, under a line with the file's name
 * (`placeProgramImage`): as kitty graphics, sixel or colored half blocks,
 * depending on the terminal Fresh runs in.
 *
 * Only with the editor's External Image Programs setting on (Settings → Editor
 * → Display, `editor.external_image_programs`; off by default): otherwise
 * image files open as bytes.
 *
 * When the program can't draw the file — not installed, an untrusted
 * workspace, a format it doesn't read — the file stays open as it would
 * without this plugin, and the status bar says why. Files on another
 * machine (an SSH or Kubernetes window) are left alone: the program runs on
 * this one.
 */

editor.defineConfigString("command", {
  default: "kitten",
  description:
    "The program that draws an image file, found on PATH: one that shows pictures in kitty, " +
    "such as kitten (with the icat arguments), chafa or timg. Leave empty to open image files as bytes.",
});

editor.defineConfigStringArray("args", {
  default: ["icat", "--place", "{width}x{height}@0x0", "--align", "left", "--transfer-mode=stream", "--stdin=no", "{file}"],
  description:
    "Arguments for the command. {file} is the image file, {width} and {height} the columns " +
    "and rows of the pane it fits in.",
});

editor.defineConfigStringArray("extensions", {
  default: ["png", "jpg", "jpeg", "gif", "webp", "bmp", "tif", "tiff"],
  description: "File extensions opened as pictures.",
});

/** The virtual line the picture is drawn on. */
const PICTURE_NS = "image-viewer";

interface Settings {
  command: string;
  args: string[];
  extensions: string[];
}

function settings(): Settings {
  const cfg = (editor.getPluginConfig() ?? {}) as Partial<Record<keyof Settings, unknown>>;
  const strings = (v: unknown, d: string[]) =>
    Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : d;
  return {
    command: typeof cfg.command === "string" ? cfg.command.trim() : "kitten",
    args: strings(cfg.args, ["icat", "--place", "{width}x{height}@0x0", "--align", "left", "--transfer-mode=stream", "--stdin=no", "{file}"]),
    extensions: strings(cfg.extensions, ["png", "jpg", "jpeg", "gif", "webp", "bmp", "tif", "tiff"])
      .map((e) => e.toLowerCase().replace(/^\./, "")),
  };
}

/** The editor's switch for drawing images with external programs
 * (Settings → Editor → Display). */
function externalImageProgramsOn(): boolean {
  return editor.getConfig()?.editor?.external_image_programs === true;
}

/** Whether `windowId`'s files are on this computer. */
function isLocal(windowId: WindowId): boolean {
  const window = editor.listWindows().find((w) => w.id === windowId);
  return window === undefined || !window.remote;
}

/** A picture shown: its file, the program and size it was drawn with, and
 * the watch following its file (null while it is asked for, or when it
 * could not be set up). */
interface Shown {
  path: string;
  command: string;
  args: string[];
  width: number;
  height: number;
  watch: number | null;
}

/** The pictures shown, by the buffer showing each. */
const shown = new Map<number, Shown>();

/** A program writing an image changes it several times over: it is drawn
 * again this long after the first change, once, with what it wrote. */
const SETTLE_MS = 200;
/** The buffers whose files changed, not yet drawn again. */
const changed = new Set<number>();

async function showPicture(path: string, fileBuffer: number, windowId: WindowId): Promise<void> {
  const s = settings();
  if (!s.command || !externalImageProgramsOn()) return;
  const ext = editor.pathExtname(path).toLowerCase().replace(/^\./, "");
  if (!s.extensions.includes(ext) || !isLocal(windowId)) return;

  // The pane it opened in, less the line naming the file.
  const viewport = editor.getViewport();
  const width = Math.max(4, (viewport?.width ?? 80) - 1);
  const height = Math.max(2, (viewport?.height ?? 24) - 1);
  const values: Record<string, string> = { file: path, width: String(width), height: String(height) };
  const args = s.args.map((a) => a.replace(/\{(file|width|height)\}/g, (_m, name: string) => values[name]));
  const name = editor.pathBasename(path) || path;

  let drawn: { handle: number; cols: number; rows: number };
  try {
    drawn = await editor.captureProgramImage(s.command, args, width, height);
  } catch (e) {
    editor.setStatus(editor.t("status.not_drawn", { name, command: s.command, error: String(e) }));
    return;
  }
  const { bufferId } = await editor.createVirtualBuffer({
    name,
    readOnly: true,
    editingDisabled: true,
    showLineNumbers: false,
    highlightCurrentLine: false,
    // The name, not the whole path: a path wider than the pane would wrap,
    // and the picture under it is placed for a one-row line.
    entries: [{ text: `${name}\n` }],
  });
  place(bufferId, drawn.handle);
  // The picture takes the file's place.
  editor.closeBuffer(fileBuffer);

  // Its file followed on disk: drawn again when it changes.
  const picture: Shown = { path, command: s.command, args, width, height, watch: null };
  shown.set(bufferId, picture);
  editor.watchPath(path, false).then(
    (handle) => {
      // Closed while the watch was being set up.
      if (shown.get(bufferId) !== picture) editor.unwatchPath(handle);
      else picture.watch = handle;
    },
    (e) => { editor.debug(`image_viewer: ${path} not followed: ${e}`); },
  );
}

/** Picture `handle` shown in `bufferId`, under the line naming its file, in
 * place of the one shown before. */
function place(bufferId: number, handle: number): void {
  editor.clearVirtualTextNamespace(bufferId, PICTURE_NS);
  editor.placeProgramImage(bufferId, 0, handle, PICTURE_NS, false);
  // Placed, the picture is held by its placement: the handle isn't needed.
  editor.releaseProgramImage(handle);
}

/** The pictures whose files changed, drawn again by their programs as
 * they were first drawn. One that cannot be keeps the picture it had, and
 * the status bar says why. */
async function redrawChanged(): Promise<void> {
  await editor.delay(SETTLE_MS);
  const buffers = [...changed];
  changed.clear();
  for (const bufferId of buffers) {
    const p = shown.get(bufferId);
    if (p === undefined) continue;
    let drawn: { handle: number; cols: number; rows: number };
    try {
      drawn = await editor.captureProgramImage(p.command, p.args, p.width, p.height);
    } catch (e) {
      const name = editor.pathBasename(p.path) || p.path;
      editor.setStatus(editor.t("status.not_drawn", { name, command: p.command, error: String(e) }));
      continue;
    }
    // Closed while it was drawn.
    if (shown.get(bufferId) !== p) editor.releaseProgramImage(drawn.handle);
    else place(bufferId, drawn.handle);
  }
}

editor.on("after_file_open", (e) => {
  showPicture(e.path, e.buffer_id, e.window_id).catch((err) => editor.error(`image_viewer: ${err}`));
});

editor.on("path_changed", (data) => {
  for (const [bufferId, p] of shown) {
    if (p.watch !== data.handle) continue;
    if (changed.size === 0) redrawChanged().catch((err) => editor.error(`image_viewer: ${err}`));
    changed.add(bufferId);
  }
});

editor.on("buffer_closed", (data) => {
  const p = shown.get(data.buffer_id);
  if (p === undefined) return;
  shown.delete(data.buffer_id);
  if (p.watch !== null) editor.unwatchPath(p.watch);
});
