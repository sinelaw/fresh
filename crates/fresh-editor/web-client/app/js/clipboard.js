// Fresh web: text in and out of the active view. Copy and cut (the
// browser's, and the Edit commands'), paste, and text typed or pasted by
// another part (a macro).
//
// What it asks of the editor is `CopyPasteEditor` (main.js builds it).

import { View, sel } from "./view.js";
import { put, KEEP, heldTexts, lineAt } from "./editing.js";
import { listOf } from "./maybe.js";

// What a copy says when a selection reaches past the held text.
export const UNHELD_COPY = "The selection reaches past the loaded part of the file: nothing copied";

// What a copy takes from view `v` (a list of at most one: none when a
// selection reaches past the held text): its selections in document
// order, joined by newlines as paste hands them out, or with nothing
// selected the cursor's line.
/** function copyText(v: View) => String[] */
export function copyText(v) {
  if (v.selections().length === 0) return [lineAt(v.buf, v.primary.pos).text + "\n"];
  return heldTexts(v.buf, v.cursors, sel).map((held) => [...held.values()].sort((x, y) => x.start - y.start).map((h) => h.text).join("\n"));
}

// What the clipboard asks of the editor: the active split's view (a list
// of at most one), editing it (each cursor's replacement; text typed, as
// one undo step, or pasted; its cursor's line deleted), the macro being
// recorded's text, and saying something.
/** type CopyPasteEditor = {
 *   view: () => View[],
 *   replace: ((Cursor) => Replacement | Null) => Undefined,
 *   type: (String) => Undefined,
 *   deleteLine: () => Undefined,
 *   recordText: (String, Boolean) => Undefined,
 *   setStatus: (String) => Undefined,
 * } */

export class CopyPaste {
  /** constructor(editor: CopyPasteEditor) */
  constructor(editor) {
    /** this.editor: CopyPasteEditor */
    this.editor = editor;
  }

  // Text into the active view (unless it is read-only): typed (at every
  // cursor) or pasted (a line to each cursor when the counts match).
  /** method insertText(text: String, typed: Boolean) => Undefined */
  insertText(text, typed) {
    if (!this.editor.view().some((v) => !v.buf.readOnly)) return;
    if (typed) this.editor.type(text);
    else this.paste(text);
  }

  /** method paste(text: String) => Undefined */
  paste(text) {
    for (const v of this.editor.view()) {
      if (v.buf.readOnly) return;
      this.editor.recordText(text, false);
      // One line per cursor when the counts match, as editors do.
      const parts = text.split("\n");
      if (v.cursors.length > 1 && parts.length === v.cursors.length) {
        // A line to each cursor, in the order they are in the text.
        const sorted = [...v.cursors].sort((a, b) => a.pos - b.pos);
        this.editor.replace((c) => { const s = sel(c) ?? { start: c.pos, end: c.pos }; return put(s.start, s.end, parts[sorted.indexOf(c)]); });
      } else this.editor.type(text);
    }
  }

  // The browser's copy and cut (Ctrl+C, Ctrl+X): the text copied, as
  // `copied` takes it.
  /** method onCopy(e: DomEvent<El>, cut: Boolean) => Undefined */
  onCopy(e, cut) {
    for (const text of this.copied(cut)) {
      e.preventDefault();
      for (const data of listOf(e.clipboardData)) data.setData("text/plain", text);
    }
  }
  // What a copy takes from the active view (a list of at most one: none
  // without a view, or when a selection reaches past the held text); a
  // cut deletes it.
  /** method copied(cut: Boolean) => String[] */
  copied(cut) {
    return this.editor.view().flatMap((v) => {
      const text = copyText(v);
      if (text.length === 0) this.editor.setStatus(UNHELD_COPY);
      else if (cut && !v.buf.readOnly) {
        if (v.selections().length > 0) this.editor.replace((c) => { const s = sel(c); return s ? put(s.start, s.end, "") : KEEP; });
        else this.editor.deleteLine();
      }
      return text;
    });
  }
}
