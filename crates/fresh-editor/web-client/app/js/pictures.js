// The pictures a document shows: an image line's file (`addDocumentLine`'s
// `src`), read through the server (`fs.read_bytes`, on the workspace's
// filesystem, wherever that is) and decoded by the browser once. Each is
// kept as an object URL with its natural size, so a block drawing it is
// laid out at its size before the picture is painted. A file that cannot
// be read or decoded has no picture: its line names it, as the terminal
// editor's does without one.

import { rpc, failure } from "./rpc.js";

// Image types by extension, for the bytes' blob (the ones markdown_compose
// shows; a type the browser does not decode has no picture).
const TYPES = new Map([
  ["png", "image/png"], ["jpg", "image/jpeg"], ["jpeg", "image/jpeg"], ["gif", "image/gif"],
  ["webp", "image/webp"], ["bmp", "image/bmp"], ["tif", "image/tiff"], ["tiff", "image/tiff"],
]);

// A picture: its object URL and natural size in pixels.
/** type Picture = {url: String, width: Number, height: Number} */
// What is known of a file: read and decoded, being read (with what to do
// once it is), or not to be shown (why).
/** type PictureState =
 *   | {kind: "ready", picture: Picture}
 *   | {kind: "loading", waiting: (() => Undefined)[]}
 *   | {kind: "failed", why: String} */

// The bytes of base64 `b64`.
/** function bytesOf(b64: String) => Uint8Array */
export function bytesOf(b64) {
  const bin = atob(b64);
  const out = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
  return out;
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
  constructor() {
    /** this.files: Map<String, PictureState> */
    this.files = new Map();
  }

  // The picture of file `path` (a list of at most one: none while it is
  // read, or when it cannot be). Asked for first, it is read, and `ready`
  // is called once it is in (or known not to be).
  /** method of(path: String, ready: () => Undefined) => Picture[] */
  of(path, ready) {
    const st = this.files.get(path);
    if (st === undefined) {
      this.files.set(path, { kind: "loading", waiting: [ready] });
      this.load(path);
      return [];
    }
    if (st.kind === "ready") return [st.picture];
    if (st.kind === "loading" && !st.waiting.includes(ready)) st.waiting.push(ready);
    return [];
  }

  // Why file `path` has no picture ("" while it may still have one).
  /** method why(path: String) => String */
  why(path) {
    const st = this.files.get(path);
    return st !== undefined && st.kind === "failed" ? st.why : "";
  }

  /** method load(path: String) => Undefined */
  load(path) {
    /** const done: (PictureState) => Undefined */
    const done = (st) => {
      const was = this.files.get(path);
      this.files.set(path, st);
      if (was !== undefined && was.kind === "loading") for (const f of was.waiting) f();
    };
    rpc("fs.read_bytes", { path })
      .then((r) => decoded(bytesOf(r.data64), typeOf(path)))
      .then((picture) => { done({ kind: "ready", picture }); })
      .catch((e) => {
        const why = failure(e);
        console.warn(`picture ${path}: ${why}`);
        done({ kind: "failed", why });
      });
  }
}

// This page's pictures.
export const pictures = new Pictures();
