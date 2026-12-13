/// <reference path="./lib/fresh.d.ts" />

import { externalImageProgramsOn, fillArgs, type Picture, READ_IN_PROCESS } from "./lib/images.ts";

const editor = getEditor();

/**
 * Image Viewer: an image file opens as the picture, not as its bytes.
 *
 * PNG, JPEG, GIF (its first frame), WebP and BMP files the editor reads
 * itself (`loadImageFile`; a build without the `image-formats` feature reads
 * only PNG): no program runs, so they are shown whatever the External Image
 * Programs setting says. Other formats (TIFF), and files the editor can't
 * read, are drawn by a program that shows pictures in kitty — by default
 * `kitten icat`, kitty's own tool, which reads PNG, JPEG, GIF, WebP, BMP and
 * TIFF (and anything ImageMagick reads, where that is installed) — only with
 * that setting on (Settings → Editor → Display,
 * `editor.external_image_programs`; off by default). The program runs in a
 * terminal no pane shows, sized to the pane the file opened in
 * (`captureProgramImage`).
 *
 * The picture is shown in a read-only buffer that takes the file's place,
 * under a line with the file's name (`placeProgramImage`): as kitty
 * graphics, sixel or colored half blocks, depending on the terminal Fresh
 * runs in. To open a format as bytes, take it out of `extensions`; to have
 * the editor read none itself, turn `built_in` off.
 *
 * When the file can't be drawn — not an image, the program not installed,
 * an untrusted workspace — it stays open as it would without this plugin,
 * and the status bar says why. Files on another machine (an SSH or
 * Kubernetes window) are left alone: they are read, and the program run, on
 * this one.
 */

editor.defineConfigBoolean("built_in", {
  default: true,
  description:
    "Read PNG, JPEG, GIF, WebP and BMP files in the editor itself, with no program. Off: they open " +
    "as bytes, or are drawn by the command when External Image Programs is on.",
});

editor.defineConfigString("command", {
  default: "kitten",
  description:
    "The program that draws an image file the editor doesn't read itself (it reads PNG, JPEG, GIF, " +
    "WebP and BMP), found on PATH: one that shows pictures in kitty, such as kitten (with the icat " +
    "arguments), chafa or timg. Runs only with External Image Programs on. Leave empty to run none.",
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
  builtIn: boolean;
  command: string;
  args: string[];
  extensions: string[];
}

function settings(): Settings {
  const cfg = (editor.getPluginConfig() ?? {}) as Partial<Record<string, unknown>>;
  const strings = (v: unknown, d: string[]) =>
    Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : d;
  return {
    builtIn: cfg.built_in !== false,
    command: typeof cfg.command === "string" ? cfg.command.trim() : "kitten",
    args: strings(cfg.args, ["icat", "--place", "{width}x{height}@0x0", "--align", "left", "--transfer-mode=stream", "--stdin=no", "{file}"]),
    extensions: strings(cfg.extensions, ["png", "jpg", "jpeg", "gif", "webp", "bmp", "tif", "tiff"])
      .map((e) => e.toLowerCase().replace(/^\./, "")),
  };
}

/** Whether `windowId`'s files are on this computer. */
function isLocal(windowId: WindowId): boolean {
  const window = editor.listWindows().find((w) => w.id === windowId);
  return window === undefined || !window.remote;
}

/** How a file is drawn: by the editor (`inProcess`), by a program
 * (`command` and `args`; empty when none may run), or the editor first and
 * the program where the editor can't read it. */
interface Drawer {
  path: string;
  inProcess: boolean;
  command: string;
  args: string[];
  width: number;
  height: number;
}

/** A picture shown: how it was drawn, and the watch following its file
 * (null while it is asked for, or when it could not be set up). */
interface Shown extends Drawer {
  watch: number | null;
}

/** `d`'s file drawn, as a handle to place; rejects with why it can't be,
 * naming what tried last ("Fresh", or the program). */
async function draw(d: Drawer): Promise<Picture> {
  if (d.inProcess) {
    try {
      return await editor.loadImageFile(d.path, d.width, d.height);
    } catch (e) {
      // Not what its name says, or a build that reads only PNG: the
      // program may still draw it, where one may run.
      if (!d.command) throw new Error(`Fresh: ${e}`);
    }
  }
  try {
    return await editor.captureProgramImage(d.command, d.args, d.width, d.height);
  } catch (e) {
    throw new Error(`${d.command}: ${e}`);
  }
}

/** The cells a picture may fill in a pane `width` × `height`: the pane,
 * less the line naming the file. */
function room(width: number, height: number): { width: number; height: number } {
  return { width: Math.max(4, width - 1), height: Math.max(2, height - 1) };
}

/** The pictures shown, by the buffer showing each. */
const shown = new Map<number, Shown>();

/** A program writing an image changes it several times over: it is drawn
 * again this long after the first change, once, with what it wrote. */
const SETTLE_MS = 200;
/** The buffers whose files changed, or whose panes did, not yet drawn
 * again. */
const changed = new Set<number>();

/** `bufferId`'s picture drawn again, after `SETTLE_MS`. */
function redrawSoon(bufferId: number): void {
  if (changed.size === 0) redrawChanged().catch((err) => editor.error(`image_viewer: ${err}`));
  changed.add(bufferId);
}

async function showPicture(path: string, fileBuffer: number, windowId: WindowId): Promise<void> {
  const s = settings();
  const ext = editor.pathExtname(path).toLowerCase().replace(/^\./, "");
  if (!s.extensions.includes(ext) || !isLocal(windowId)) return;
  const inProcess = s.builtIn && READ_IN_PROCESS.has(ext);
  const command = externalImageProgramsOn() ? s.command : "";
  if (!inProcess && !command) return;

  // The pane it opened in. Before the first frame (a file named on the
  // command line) that is the whole window: the picture is drawn again to
  // fit once the pane is laid out (`viewport_changed`).
  const viewport = editor.getViewport();
  const { width, height } = room(viewport?.width ?? 80, viewport?.height ?? 24);
  const args = command ? fillArgs(s.args, path, width, height) : [];
  const name = editor.pathBasename(path) || path;
  const drawer: Drawer = { path, inProcess, command, args, width, height };

  let drawn: Picture;
  try {
    drawn = await draw(drawer);
  } catch (e) {
    editor.setStatus(editor.t("status.not_drawn", { name, error: errorText(e) }));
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
  const picture: Shown = { ...drawer, watch: null };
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

/** `e`'s message, without the "Error: " a thrown Error prints with. */
function errorText(e: unknown): string {
  return e instanceof Error ? e.message : String(e);
}

/** The pictures whose files or panes changed, drawn again as they were
 * first drawn, at their panes' sizes. One that cannot be keeps the picture
 * it had, and the status bar says why. */
async function redrawChanged(): Promise<void> {
  await editor.delay(SETTLE_MS);
  const buffers = [...changed];
  changed.clear();
  for (const bufferId of buffers) {
    const p = shown.get(bufferId);
    if (p === undefined) continue;
    let drawn: Picture;
    try {
      drawn = await draw(p);
    } catch (e) {
      const name = editor.pathBasename(p.path) || p.path;
      editor.setStatus(editor.t("status.not_drawn", { name, error: errorText(e) }));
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
    if (p.watch === data.handle) redrawSoon(bufferId);
  }
});

// A picture's pane laid out (the first frame), or resized: the picture is
// drawn again to fit it.
editor.on("viewport_changed", (e) => {
  const p = shown.get(e.buffer_id);
  if (p === undefined) return;
  const fit = room(e.width, e.height);
  if (fit.width === p.width && fit.height === p.height) return;
  p.width = fit.width;
  p.height = fit.height;
  if (p.command) p.args = fillArgs(settings().args, p.path, p.width, p.height);
  redrawSoon(e.buffer_id);
});

editor.on("buffer_closed", (data) => {
  const p = shown.get(data.buffer_id);
  if (p === undefined) return;
  shown.delete(data.buffer_id);
  if (p.watch !== null) editor.unwatchPath(p.watch);
});
