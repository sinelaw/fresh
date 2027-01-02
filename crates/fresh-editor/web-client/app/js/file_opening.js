// Fresh web: showing a file, as a click, the palette, a plugin or a link
// asks: in the order asked for (a click's preview, then the
// double-click's keep), a navigation Go Back returns from, at a line and
// column, and noted among the files opened lately.
//
// What it asks of the editor is `FileOpeningEditor` (main.js builds it).

import { Pane, View } from "./view.js";
import { filePath } from "./buffer.js";
import { failure } from "./rpc.js";
import { listOf } from "./maybe.js";

// What opening a file asks of the editor: the file's buffer (its document
// opened, not shown; whether a definition was followed there), the split a file goes to (the active one, unless
// that is the utility dock), noting a view's place for Go
// Back, showing a buffer in a split (as `showBufferIn`), showing the unsaved
// copies beside a file that changed on disk since, going to a line
// and column in a view, noting a file opened lately, remembering the
// layout, refreshing the status bar, and saying something.
/** type FileOpeningEditor = {
 *   loadFile: (String, Boolean) => Promise<Buffer>,
 *   fileTarget: () => Pane,
 *   pushHistory: (View) => Undefined,
 *   showBufferIn: (Pane, Buffer, String, {preview: Boolean | Null, focus: Boolean}) => View[],
 *   showCopies: (Buffer) => Promise<Undefined>,
 *   gotoLineIn: (View, Number, Number) => Promise<Undefined>,
 *   noteRecent: (String) => Undefined,
 *   remember: () => Undefined,
 *   updateStatus: () => Undefined,
 *   setStatus: (String) => Undefined,
 * } */

export class FileOpening {
  /** constructor(editor: FileOpeningEditor) */
  constructor(editor) {
    /** this.editor: FileOpeningEditor */
    this.editor = editor;
    // The file being opened (each waits for the one asked for before it).
    /** this.opening: Promise<Undefined> */
    this.opening = Promise.resolve(undefined);
  }

  // Show a file, as `at` says (OpenOptions, types/fresh.d.js). A
  // navigation: Go Back returns to where the active view was. A file shown
  // in a tab of its own (`preview` false) keeps a preview tab showing it.
  // Files open in the order they were asked for (a click's preview, then
  // the double-click's keep).
  /** method open(path: String, at: OpenOptions) => Promise<View[]> */
  async open(path, at) { return this.openIn([], path, at); }
  // As `open`, a "tab" being one of split `pane`'s (a list of at most
  // one; none: the split a file goes to, as it is when the file's turn
  // comes).
  /** method openIn(pane: Pane[], path: String, at: OpenOptions) => Promise<View[]> */
  async openIn(pane, path, at) {
    const ed = this.editor;
    const { line, column, place, preview, focus, followed } = at;
    const turn = this.opening;
    let done = () => {};
    this.opening = new Promise((r) => { done = () => { r(undefined); }; });
    try {
      await turn;
      const target = pane.at(0) ?? ed.fileTarget();
      const from = target.shown;
      const b = await ed.loadFile(path, followed);
      for (const f of from) ed.pushHistory(f);
      const v = ed.showBufferIn(target, b, place, { preview, focus });
      for (const p of filePath(b.origin)) ed.noteRecent(p);
      for (const w of v.slice(0, 1)) for (const l of listOf(line)) await ed.gotoLineIn(w, l - 1, column - 1);
      ed.updateStatus();
      if (preview !== true) await ed.showCopies(b);
      return v;
    } catch (e) {
      ed.setStatus(failure(e));
      return [];
    } finally {
      done();
    }
  }
  // A file in a tab of the split a file goes to, behind the one shown (the
  // tab it has there, if it has one).
  /** method openBehind(path: String) => Promise<Undefined> */
  async openBehind(path) {
    const b = await this.editor.loadFile(path, false);
    const pane = this.editor.fileTarget();
    if (pane.views.some((v) => v.buf === b)) return;
    pane.newTab(b, false);
    pane.renderTabs();
    this.editor.remember();
  }
}
