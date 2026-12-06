// Fresh web: the workspace's terminals (terminal.js, the server's), as
// tabs: each one's buffer, the split terminals go to, Terminal: Toggle, a
// terminal running a command, and a terminal another client opened or
// relabelled.
//
// What it asks of the editor is `TerminalTabsEditor` (main.js builds it).

import { Pane, View } from "./view.js";
import { Terminals } from "./terminal.js";
import { Wasm } from "./wasm.js";
import { terminalBuffer, terminalOf } from "./buffer.js";
import { failure } from "./rpc.js";

// What the terminals' tabs ask of the editor: its buffers (and taking a
// new one), the splits (every one with tabs; those shown; the layout's
// own, groups aside), the active split, giving a split the keyboard,
// remembering the layout, closing a split, a new split under the active
// one, and saying something.
/** type TerminalTabsEditor = {
 *   buffers: () => Buffer[],
 *   addBuffer: (Buffer) => Undefined,
 *   everyPane: () => Pane[],
 *   panes: () => Pane[],
 *   leaves: () => Pane[],
 *   activePane: () => Pane,
 *   focusPane: (Pane) => Undefined,
 *   remember: () => Undefined,
 *   closePane: (Pane) => Promise<Undefined>,
 *   splitUnder: () => Pane,
 *   setStatus: (String) => Undefined,
 * } */

// Whether view `v` shows a terminal.
/** function showsTerminal(v: View) => Boolean */
function showsTerminal(v) { return terminalOf(v.buf.source).length > 0; }

export class TerminalTabs {
  /** constructor(editor: TerminalTabsEditor, terminals: Terminals, wasm: Wasm) */
  constructor(editor, terminals, wasm) {
    /** this.editor: TerminalTabsEditor */
    this.editor = editor;
    /** this.terminals: Terminals */
    this.terminals = terminals;
    /** this.wasm: Wasm */
    this.wasm = wasm;
  }

  // The tab buffer of terminal `id` (made the first time): kept while no
  // tab shows it (a split closed, or Terminal: Toggle hid it).
  /** method buffer(id: Number) => Buffer */
  buffer(id) {
    const had = this.editor.buffers().find((b) => terminalOf(b.source).includes(id));
    if (had !== undefined) return had;
    const b = terminalBuffer(id, this.terminals.label(id), this.wasm, this.terminals.workspace);
    b.keep = true;
    this.editor.addBuffer(b);
    return b;
  }
  // The tabs showing terminal `id`.
  /** method views(id: Number) => View[] */
  views(id) { return this.editor.everyPane().flatMap((p) => p.views.filter((v) => terminalOf(v.buf.source).includes(id))); }
  // Show terminal `id` in a tab of split `p`, which takes the keyboard.
  /** method show(id: Number, p: Pane) => Undefined */
  show(id, p) {
    p.show(this.buffer(id), false);
    this.editor.focusPane(p);
    this.editor.remember();
  }
  // The split terminals go to: the active one if it shows a terminal, else
  // the last one that does, else a new one under the active split.
  /** method pane() => Pane */
  pane() {
    const showing = (p) => p.shown.some(showsTerminal);
    const active = this.editor.activePane();
    if (showing(active)) return active;
    return this.editor.panes().filter(showing).at(-1) ?? this.editor.splitUnder();
  }
  // Terminal: Toggle. From a terminal, back to the editor (its split
  // closes, its terminals kept, when there is another); to a terminal: the
  // split showing one, else one not shown (a new one if none) in a split
  // under the editor.
  /** method toggle() => Promise<Undefined> */
  async toggle() {
    const ed = this.editor;
    const p = ed.activePane();
    if (p.shown.some(showsTerminal)) {
      if (ed.leaves().length > 1 && p.panelOf.length === 0 && p.views.every(showsTerminal)) await ed.closePane(p);
      return;
    }
    const showing = ed.panes().filter((x) => x.shown.some(showsTerminal)).at(-1);
    if (showing !== undefined) { ed.focusPane(showing); return; }
    const hidden = this.terminals.ids().filter((id) => this.views(id).length === 0);
    let ids = hidden;
    if (ids.length === 0) {
      try { ids = [await this.terminals.create(null, null, null)]; } catch (e) { ed.setStatus(`No terminal: ${failure(e)}`); return; }
    }
    for (const id of ids.slice(0, 1)) this.show(id, this.pane());
    for (const other of ids.slice(1)) this.pane().show(this.buffer(other), false);
  }
  // A terminal named `name` (none: its own) running `command` (an agent;
  // `resume` takes it up again later; none: the shell), in a tab of the
  // active split: its id.
  /** method run(
   *   name: String | Null,
   *   command: String | Null,
   *   resume: String | Null,
   * ) => Promise<Number> */
  async run(name, command, resume) {
    const id = await this.terminals.create(name, command, resume);
    this.show(id, this.editor.activePane());
    return id;
  }
  // Terminal `id`'s label changed: its tabs say so.
  /** method changed(id: Number) => Undefined */
  changed(id) {
    for (const b of this.editor.buffers()) if (terminalOf(b.source).includes(id)) b.name = this.terminals.label(id);
    for (const p of this.editor.panes()) if (p.views.some((v) => terminalOf(v.buf.source).includes(id))) p.renderTabs();
  }
  // Another client opened terminal `id`: it gets a tab here too, in the
  // split showing terminals (not taking the keyboard).
  /** method appeared(id: Number) => Undefined */
  appeared(id) {
    if (this.views(id).length > 0) return;
    const p = this.pane();
    p.show(this.buffer(id), false);
    p.scheduleRender();
  }
}
