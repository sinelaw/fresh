// Fresh web: a document's format, as the server names its choices: its
// language, its line ending and its encoding, each picked from a list
// (Set Language…, Set Line Ending…, Set Encoding…).
//
// What it asks of the editor is `DocFormatEditor` (main.js builds it).

/** import type { Buffer } from "./buffer.js" */
import { Palette, pickAmong } from "./palette.js";
import { rpcIn, attemptIn } from "./rpc.js";
import { some, none } from "./maybe.js";

// Line endings, as the pickers say them.
const LINE_ENDINGS = new Map([["LF", "LF — Unix, macOS"], ["CRLF", "CRLF — Windows"], ["CR", "CR — classic Mac"]]);

// The server's formats, none asked yet.
/** function noFormats() => DocFormats[] */
function noFormats() { return []; }

// What the pickers ask of the editor: the active view's buffer when it is
// a document's (a list of at most one), and saying something.
/** type DocFormatEditor = {
 *   activeFile: () => Buffer[],
 *   setStatus: (String) => Undefined,
 * } */

export class DocFormat {
  /** constructor(editor: DocFormatEditor, palette: Palette) */
  constructor(editor, palette) {
    /** this.editor: DocFormatEditor */
    this.editor = editor;
    /** this.palette: Palette */
    this.palette = palette;
    // The server's languages, encodings and line endings, once asked (at
    // most one).
    this.asked = noFormats();
  }

  // A document's language, line ending and encoding, as the server names
  // them (asked once, of workspace `workspace`: the window asking's).
  /** method formats(workspace: WindowId) => Promise<DocFormats> */
  async formats(workspace) {
    for (const f of this.asked) return f;
    const f /*: DocFormats */ = await rpcIn(workspace, "doc.formats", {});
    this.asked = [f];
    return f;
  }
  /** method pickLanguage() => Promise<Undefined> */
  async pickLanguage() {
    const files = this.editor.activeFile();
    if (files.length === 0) { this.editor.setStatus("Not a file"); return; }
    const b = files[0];
    const f = await this.formats(b.window);
    const choices = [{ label: "plain text", detail: "", value: none() }, ...f.languages.map((l) => ({ label: l.name, detail: l.language, value: some(l.language) }))];
    for (const language of await pickAmong(this.palette, "Language", choices, b.language)) {
      for (const r of b.file) {
        const o = await attemptIn(r.workspace, "doc.set", { doc: r.doc, language });
        if (o.kind === "refused") this.editor.setStatus(o.detail);
      }
    }
  }
  /** method pickLineEnding() => Promise<Undefined> */
  async pickLineEnding() {
    const files = this.editor.activeFile();
    if (files.length === 0) { this.editor.setStatus("Not a file"); return; }
    const b = files[0];
    const f = await this.formats(b.window);
    const choices = f.line_endings.map((l) => ({ label: LINE_ENDINGS.get(l) ?? l, detail: "", value: l }));
    for (const le of await pickAmong(this.palette, "Line ending (saving converts the file)", choices, b.lineEnding)) {
      if (le === b.lineEnding) continue;
      for (const r of b.file) {
        const o = await attemptIn(r.workspace, "doc.set", { doc: r.doc, line_ending: le });
        this.editor.setStatus(o.kind === "refused" ? o.detail : `${b.name} is saved with ${le} line endings`);
      }
    }
  }
  // An encoding, then what to do with it: read the file again in it, or
  // write the file in it on the next save.
  /** method pickEncoding() => Promise<Undefined> */
  async pickEncoding() {
    const files = this.editor.activeFile();
    if (files.length === 0) { this.editor.setStatus("Not a file"); return; }
    const b = files[0];
    const f = await this.formats(b.window);
    const choices = f.encodings.map((e) => ({ label: e.name, detail: e.description, value: e.name }));
    for (const enc of await pickAmong(this.palette, "Encoding", choices, b.encoding)) {
      const how = await this.palette.choose(`${b.name} in ${enc}`, [
        ...(b.large ? [] : [{ label: `Reopen with ${enc} (read the file again in it)`, value: "reopen" }]),
        { label: `Save with ${enc} (the next save writes it)`, value: "save" },
      ]);
      if (how === "save") {
        for (const r of b.file) {
          const o = await attemptIn(r.workspace, "doc.set", { doc: r.doc, encoding: enc });
          if (o.kind === "refused") this.editor.setStatus(o.detail);
        }
      }
      if (how === "reopen") {
        if (b.modified && !(await this.palette.confirm(`Reopening ${b.name} gives up its unsaved changes`, "Reopen"))) return;
        for (const r of b.file) {
          const o = await attemptIn(r.workspace, "doc.reload", { doc: r.doc, encoding: enc });
          this.editor.setStatus(o.kind === "refused" ? o.detail : `Reopened ${b.name} with ${enc}`);
        }
      }
    }
  }
}
