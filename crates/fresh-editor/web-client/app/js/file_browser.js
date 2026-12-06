// The page's file picker (a plugin's `pickFile`, and Switch Project's
// folder): a file, or a folder, chosen folder by folder in the prompt. The server lists a folder (`fs.list`) and says
// whether a path is a file (`fs.stat`); what is shown, typed and chosen is
// the page's.

import { rpcIn } from "./rpc.js";
import { parentOf } from "./paths.js";

// A folder's entry as the server lists it (folders first, by name).
/** type Listed = {
 *   name: String,
 *   path: String,
 *   dir: Boolean,
 *   size: Number,
 *   hidden: Boolean,
 *   ignored: Boolean,
 *   symlink: Boolean,
 * } */
// A row of the picker: the folder above (`up`), or an entry.
/** type Pickable = {label: String, path: String, dir: Boolean, size: Number, up: Boolean} */

// Where a pick starts: folder `dir` (relative: under `root`), else the
// folder of the active file (`file`, a list of at most one), else `root`.
/** function startFolder(dir: String | Null, file: String[], root: String) => String */
export function startFolder(dir, file, root) {
  if (dir !== null) return dir.startsWith("/") ? dir : `${root}/${dir}`.replace(/\/+$/, "");
  return file.map((f) => parentOf(f)).at(0) ?? root;
}

// Folder `at` joined with the path `typed` (absolute: itself), without a
// trailing "/".
/** function joined(at: String, typed: String) => String */
export function joined(at, typed) {
  const p = typed.startsWith("/") ? typed : `${at === "/" ? "" : at}/${typed}`;
  return p.length > 1 ? p.replace(/\/+$/, "") : p;
}

export class FilePicker {
  // Of workspace `workspace` (the window it was opened in: its folders are
  // listed); hidden files shown as `hidden` says; a folder picked
  // (`folders`), else a file.
  /** constructor(workspace: WindowId, hidden: Boolean, folders: Boolean) */
  constructor(workspace, hidden, folders) {
    /** this.workspace: WindowId */
    this.workspace = workspace;
    this.hidden = hidden;
    this.folders = folders;
    // The folder shown, and its entries as last listed.
    this.at = "";
    /** this.entries: Listed[] */
    this.entries = [];
  }

  // Show folder `path`: whether it could be listed (if not, the folder
  // shown stays).
  /** method go(path: String) => Promise<Boolean> */
  async go(path) {
    try {
      /** const r: {entries: Listed[]} */
      const r = await rpcIn(this.workspace, "fs.list", { path });
      this.at = path;
      this.entries = r.entries;
      return true;
    } catch (_e) {
      return false;
    }
  }

  // Whether `path` is a folder (`dir`), else a file.
  /** method is(path: String, dir: Boolean) => Promise<Boolean> */
  async is(path, dir) {
    try {
      /** const st: {exists: Boolean, dir: Boolean} */
      const st = await rpcIn(this.workspace, "fs.stat", { path });
      return st.exists && st.dir === dir;
    } catch (_e) {
      return false;
    }
  }

  // The rows for text `q`: picking a folder, the folder shown ("./",
  // first, so Enter chooses it), then the folder above (none at the top),
  // neither while typing; then the entries whose name holds it, those
  // starting with it first; hidden ones only while they are shown.
  /** method rows(q: String) => Pickable[] */
  rows(q) {
    const t = q.toLowerCase();
    const here = this.folders && t === "" ? [{ label: "./", path: this.at, dir: true, size: 0, up: false }] : [];
    const up = this.at === "/" || t !== "" ? [] : [{ label: "../", path: parentOf(this.at), dir: true, size: 0, up: true }];
    const shown = this.entries.filter((e) => (this.hidden || !e.hidden) && e.name.toLowerCase().includes(t));
    const lead = (e) => (e.name.toLowerCase().startsWith(t) ? 0 : 1);
    const ranked = shown.map((e, i) => ({ e, i })).sort((a, b) => lead(a.e) - lead(b.e) || a.i - b.i).map((x) => x.e);
    return [...here, ...up, ...ranked.map((e) => ({ label: e.dir ? `${e.name}/` : e.name, path: e.path, dir: e.dir, size: e.size, up: false }))];
  }
}
