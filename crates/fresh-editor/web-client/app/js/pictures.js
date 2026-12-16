// The pictures a document shows: an image line's file (`addDocumentLine`'s
// `src`), read through the server (`fs.read_bytes`, on the filesystem of
// the workspace of the buffer showing it, wherever that is: each window
// has its own) and decoded by the browser once. Each is
// kept as an object URL with its natural size, so a block drawing it is
// laid out at its size before the picture is painted. A file that cannot
// be read or decoded has no picture: its line names it, as the terminal
// editor's does without one.

import { rpcIn, failure } from "./rpc.js";
import { found } from "./maybe.js";

// Image types by extension, for the bytes' blob (the ones markdown_compose
// shows; a type the browser does not decode has no picture).
const TYPES = new Map([
  ["png", "image/png"], ["jpg", "image/jpeg"], ["jpeg", "image/jpeg"], ["gif", "image/gif"],
  ["webp", "image/webp"], ["bmp", "image/bmp"], ["tif", "image/tiff"], ["tiff", "image/tiff"],
]);

// A picture: its object URL and natural size in pixels.
/** type Picture = {url: String, width: Number, height: Number} */
// What is known of a file: read and decoded, being read (with what to do
// once it is, the picture shown meanwhile — the one read before it changed
// — and whether it changed again since it was asked for), changed on disk
// since it was read (its picture shown until it is read again), or not to
// be shown (why).
/** type PictureState =
 *   | {kind: "ready", picture: Picture}
 *   | {kind: "loading", waiting: (() => Undefined)[], shown: Picture[], again: Boolean}
 *   | {kind: "stale", picture: Picture}
 *   | {kind: "failed", why: String} */

// The bytes of base64 `b64`.
/** function bytesOf(b64: String) => Uint8Array */
export function bytesOf(b64) {
  const bin = atob(b64);
  const out = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
  return out;
}

// Text `text` as base64 of its UTF-8 bytes.
/** function base64Of(text: String) => String */
export function base64Of(text) {
  let bin = "";
  for (const b of new TextEncoder().encode(text)) bin += String.fromCharCode(b);
  return btoa(bin);
}

// The blob type of file `path`, by its extension ("" for none known).
/** function typeOf(path: String) => String */
export function typeOf(path) {
  const m = /\.([^./]+)$/.exec(path);
  return (m === null ? "" : TYPES.get(m[1].toLowerCase())) ?? "";
}

// An image's bytes decoded: its object URL and natural size.
/** function decoded(bytes: Uint8Array, type: String) => Promise<Picture> */
export async function decoded(bytes, type) {
  const blob = new Blob([bytes], { type });
  const bitmap = await createImageBitmap(blob);
  const width = bitmap.width, height = bitmap.height;
  bitmap.close();
  return { url: URL.createObjectURL(blob), width, height };
}

export class Pictures {
  // Workspace `workspace`'s pictures (its files are read there).
  /** method constructor(workspace: WindowId) => Undefined */
  constructor(workspace) {
    /** this.workspace: WindowId */
    this.workspace = workspace;
    /** this.files: Map<String, PictureState> */
    this.files = new Map();
  }

  // The picture of file `path` (a list of at most one: none while it is
  // first read, or when it cannot be; while it is read again after it
  // changed, the one read before). Asked for first, or after it changed,
  // it is read, and `ready` is called once it is in (or known not to be).
  /** method of(path: String, ready: () => Undefined) => Picture[] */
  of(path, ready) {
    const st = this.files.get(path);
    if (st === undefined) return this.reading(path, ready, []);
    if (st.kind === "stale") return this.reading(path, ready, [st.picture]);
    if (st.kind === "ready") return [st.picture];
    if (st.kind === "loading") {
      if (!st.waiting.includes(ready)) st.waiting.push(ready);
      return st.shown;
    }
    return [];
  }

  // File `path` read, `ready` called once it is in, `shown` (its picture
  // read before, if any) shown meanwhile: that.
  /** method reading(path: String, ready: () => Undefined, shown: Picture[]) => Picture[] */
  reading(path, ready, shown) {
    this.files.set(path, { kind: "loading", waiting: [ready], shown, again: false });
    this.load(path);
    return shown;
  }

  // File `path` changed on disk (the server said so, `fs.changed`): read
  // again when it is next asked for, its picture shown until then; one
  // being read is read again once that read is in, as it may have read
  // what was there before; one that could not be read is tried again.
  /** method changed(path: String) => Undefined */
  changed(path) {
    const st = this.files.get(path);
    if (st === undefined) return;
    if (st.kind === "ready") this.files.set(path, { kind: "stale", picture: st.picture });
    else if (st.kind === "loading") st.again = true;
    else if (st.kind === "failed") this.files.delete(path);
  }

  // Why file `path` has no picture ("" while it may still have one).
  /** method why(path: String) => String */
  why(path) {
    const st = this.files.get(path);
    return st !== undefined && st.kind === "failed" ? st.why : "";
  }

  // File `path`'s picture: its bytes read through the server, decoded.
  /** method read(path: String) => Promise<Picture> */
  read(path) {
    return rpcIn(this.workspace, "fs.read_bytes", { path }).then((r) => decoded(bytesOf(r.data64), typeOf(path)));
  }

  /** method load(path: String) => Undefined */
  load(path) {
    /** const done: (PictureState) => Undefined */
    const done = (st) => {
      const was = this.files.get(path);
      if (was === undefined || was.kind !== "loading") { this.files.set(path, st); return; }
      // The picture read before goes once this one is in.
      for (const old of was.shown) if (st.kind !== "ready" || old.url !== st.picture.url) URL.revokeObjectURL(old.url);
      if (was.again) {
        // Changed again while it was read: read once more, this one shown
        // meanwhile.
        const shown = st.kind === "ready" ? [st.picture] : [];
        this.files.set(path, { kind: "loading", waiting: was.waiting, shown, again: false });
        this.load(path);
        return;
      }
      this.files.set(path, st);
      for (const f of was.waiting) f();
    };
    this.read(path)
      .then((picture) => { done({ kind: "ready", picture }); })
      .catch((e) => {
        const why = failure(e);
        console.warn(`picture ${path}: ${why}`);
        done({ kind: "failed", why });
      });
  }
}

// Each window's pictures, by its workspace's id (made the first time).
/** const held: Map<WindowId, Pictures> */
const held = new Map();
// Workspace `workspace`'s pictures.
/** function picturesOf(workspace: WindowId) => Pictures */
export function picturesOf(workspace) {
  for (const p of found(held.get(workspace))) return p;
  const p = new Pictures(workspace);
  held.set(workspace, p);
  return p;
}
// Workspace `workspace`'s window was let go of: its pictures go.
/** function forgetPictures(workspace: WindowId) => Undefined */
export function forgetPictures(workspace) {
  for (const p of found(held.get(workspace))) for (const st of p.files.values()) {
    if (st.kind === "ready" || st.kind === "stale") URL.revokeObjectURL(st.picture.url);
  }
  held.delete(workspace);
}
