// The editor's file browser (Open File's, which a plugin's `pickFile`
// opens), as the server hosts it for this client (`browse.*`,
// src/workspace_server/host/file_browser.rs): its listing, sorting,
// filtering, selection and every step through folders are the editor's own
// code, and its dialog is laid out by the editor's own description and sent
// back folded into cells. This client draws the cells and sends the prompt's
// text, the keys and the pointer; it decides nothing about a file.

import { rpc } from "./rpc.js";
import { frameView, listenPointer } from "./widgets.js";
import { mount } from "../tree/tree.js";
import { elementBackend } from "../tree/dom.js";

// The browser as the server drew it: its rows, the prompt's text, whether
// a key was its own, and where it ended (`picked`: the file chosen, by its
// absolute path; `closed`: chosen or given up).
/** type BrowseFrame = {
 *   rows: WidgetRun[][],
 *   input: String,
 *   consumed: Boolean,
 *   picked: String | Null,
 *   closed: Boolean,
 * } */
// Where it starts and what it shows: a folder (none: the active file's,
// else the workspace's), the active file, and the hidden files (none: as
// the editor's configuration says).
/** type BrowseStart = {
 *   directory: String | Null,
 *   file: String | Null,
 *   showHidden: Boolean | Null,
 * } */

// The keys the prompt's text field keeps for its own editing (Backspace
// only while it has text: with none, it goes up a folder).
const FIELD_KEYS = new Set(["Left", "Right", "Home", "End", "Delete", "S-Left", "S-Right", "S-Home", "S-End", "C-a", "C-c", "C-v", "C-x", "C-z", "C-S-z", "C-y", "C-Left", "C-Right", "C-S-Left", "C-S-Right", "C-Backspace", "C-Delete"]);

// Whether key `name` (the keymap's name for it) in the browser's prompt
// is the browser's (sent to the server) rather than its text field's:
// a key that types (a character, Shift and a character, Space) is the
// field's, and so are its editing keys.
/** function browserKey(name: String, text: String) => Boolean */
export function browserKey(name, text) {
  if (name === "Backspace") return text === "";
  if (FIELD_KEYS.has(name)) return false;
  const plain = name.replace(/^S-/, "");
  return !(plain.length === 1 || plain === "Space");
}

export class FileBrowser {
  // `el` draws it (an element of the page with an id), its cells `cw` px
  // wide; `answered(frame, retyped)` hears each frame, after it is drawn,
  // and whether the browser put other text in the prompt than it was given
  // (a folder stepped into empties it).
  /** constructor(
   *   el: El,
   *   cw: Number,
   *   answered: (BrowseFrame, Boolean) => Undefined,
   * ) */
  constructor(el, cw, answered) {
    this.el = el;
    this.cw = cw;
    this.answered = answered;
    // The frame last drawn (a list of at most one), read by the drawing.
    /** this.drawn: {frame: BrowseFrame[]} */
    this.drawn = { frame: [] };
    // The prompt's text as the server last had it, and as it was last
    // sent.
    this.input = "";
    this.typed = "";
    this.closed = false;
    // Its operations, one after another, in the order they are made.
    /** this.queue: Promise<Undefined> */
    this.queue = Promise.resolve(undefined);
    /** const drawn: {frame: BrowseFrame[]} */
    const drawn = this.drawn;
    this.ui = mount(elementBackend(el), (b) => { for (const f of drawn.frame) frameView(b, f.rows, null, cw); });
  }

  // Operation `ask` after the ones before it, its frame drawn and heard
  // (none once the browser is gone); it sends text `text` (a list of at
  // most one: none, the operation leaves the text as the server has it).
  /** method send(ask: () => Promise<BrowseFrame>, text: String[]) => Promise<Undefined> */
  send(ask, text) {
    const run = this.queue.then(async () => {
      if (this.closed) return;
      const given = text.at(0) ?? this.input;
      const f = await ask();
      this.drawn.frame = [f];
      this.input = f.input;
      this.closed = f.closed;
      const retyped = f.input !== given;
      if (retyped) this.typed = f.input;
      this.el.style.setProperty("--cw", `${this.cw}px`);
      this.ui.flush();
      this.answered(f, retyped);
    });
    this.queue = run.catch((_e) => undefined);
    return run;
  }

  // Open it, `cols` by `rows` cells, in theme `theme`, where `start` says.
  /** method open(
   *   cols: Number,
   *   rows: Number,
   *   theme: String,
   *   start: BrowseStart,
   * ) => Promise<Undefined> */
  open(cols, rows, theme, start) {
    listenPointer(this.el, () => this.cw, (input) => { this.send(() => rpc("browse.pointer", { input }), []); });
    return this.send(() => rpc("browse.open", { width: cols, height: rows, theme, directory: start.directory, file: start.file, show_hidden: start.showHidden }), [""]);
  }
  // The prompt's text is now `text`.
  /** method text(text: String) => Undefined */
  text(text) {
    if (text === this.typed) return;
    this.typed = text;
    this.send(() => rpc("browse.text", { text }), [text]);
  }
  // Key `name`, the keymap's name for it.
  /** method key(name: String) => Undefined */
  key(name) { this.send(() => rpc("browse.key", { key: name }), []); }
  // Given up here: the server lets it go.
  /** method close() => Undefined */
  close() {
    if (this.closed) return;
    this.closed = true;
    this.queue = this.queue.then(() => rpc("browse.close", {})).then(() => undefined).catch((_e) => undefined);
  }
}
