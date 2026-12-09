// Fresh web: the keyboard's routing. The keymap (the editor's, the
// plugins' keys and the user's own), chords, the keys a focused terminal
// or panel leaves to the editor, and a key pressed in the editor: a
// buffer mode's binding, a widget panel's, else the keymap's.
//
// What it asks of the editor is `KeyboardEditor` (main.js builds it).

import { PluginPanel } from "./widget_runtime.js";
import { CompositeIn } from "./composite.js";
import { bindingsOf, keyText, actionOf, WEB_KEYS } from "./keymap.js";
import { rpcIn } from "./rpc.js";
import { listOf, found, some, none } from "./maybe.js";

// The plugins' key bindings, typed.
/** function noKeys() => Map<String, String> */
function noKeys() { return new Map(); }
// The keys a text field keeps for its own editing.
const FIELD_KEYS = new Set(["C-a", "C-c", "C-v", "C-x", "C-z", "C-S-z", "C-y", "C-Left", "C-Right", "C-S-Left", "C-S-Right", "C-Backspace", "C-Delete", "C-Home", "C-End", "C-S-Home", "C-S-End"]);

// Keys the keymap names its own way.
const KEY_NAMES = new Map([["ArrowUp", "Up"], ["ArrowDown", "Down"], ["ArrowLeft", "Left"], ["ArrowRight", "Right"], [" ", "Space"], ["Escape", "Esc"]]);

// The commands a focused terminal leaves to the editor (their keys): its
// toggle, moving between tabs, and the workspaces' (the dock, and the
// switcher: an agent's terminal is where Alt+Q is pressed most).
const TERMINAL_COMMANDS = new Set(["terminal.toggle", "view.nextTab", "view.prevTab", "orchestrator.focus", "workspace.next", "workspace.previous"]);

// A key as the keymap names it: its key and code, and whether Shift, Ctrl
// (or Meta) and Alt were held.
/** function keyNamed(
 *   key: String,
 *   code: String,
 *   shiftKey: Boolean,
 *   ctrlKey: Boolean,
 *   altKey: Boolean,
 * ) => String */
export function keyNamed(key, code, shiftKey, ctrlKey, altKey) {
  let k = found(KEY_NAMES.get(key)).at(0) ?? key;
  // A digit is named by its key, shifted or not (Shift+1 is "S-1", not "!").
  if (/^Digit\d$/.test(code)) k = code.slice(5);
  // A capital letter is the shifted letter, Shift held or not (Caps Lock).
  const capital = k.length === 1 && k !== k.toLowerCase();
  if (k.length === 1) k = k.toLowerCase();
  const shift = capital || (shiftKey && (k.length > 1 || /[a-z0-9]/.test(k)));
  return (ctrlKey ? "C-" : "") + (altKey ? "M-" : "") + (shift ? "S-" : "") + k;
}
// The character a key event typed (its `key`; a capital, a shifted
// symbol), as a terminal reports a typed key; "" for a key that types
// none, or one pressed with Ctrl (or Meta) or Alt (a binding's key, not
// text).
/** function typedBy(key: String, ctrlKey: Boolean, altKey: Boolean) => String */
export function typedBy(key, ctrlKey, altKey) {
  return [...key].length === 1 && !ctrlKey && !altKey ? key : "";
}
// A key as bound (`bound`: whether a binding names a key): its name, but
// an Alt+letter that typed a character no binding names (macOS's Option:
// Option+Q types "œ") is the letter's key where the client's own keys
// bind it (`WEB_KEYS`: Alt+Q, the workspace switcher). Nothing else moves:
// Option typing a character (Option+L's "@" on a German Mac), a dead key
// (Option+E's accent) and AltGr (Ctrl with Alt) stay what they type.
/** function keyBound(
 *   key: String,
 *   code: String,
 *   shiftKey: Boolean,
 *   ctrlKey: Boolean,
 *   altKey: Boolean,
 *   bound: (String) => Boolean,
 * ) => String */
export function keyBound(key, code, shiftKey, ctrlKey, altKey, bound) {
  const k = keyNamed(key, code, shiftKey, ctrlKey, altKey);
  if (!altKey || ctrlKey || key === "Dead" || !/^Key[A-Z]$/.test(code) || /^[a-zA-Z]$/.test(key) || bound(k)) return k;
  const at = keyNamed(code.slice(3).toLowerCase(), code, shiftKey, ctrlKey, altKey);
  return WEB_KEYS[at] !== undefined && bound(at) ? at : k;
}
/** function keyName(e: DomEvent<El>) => String */
function keyName(e) { return keyNamed(e.key, e.code, e.shiftKey, e.ctrlKey || e.metaKey, e.altKey); }

// What the keyboard asks of the editor: running a command, saying
// something, the active view's mode's binding for a key (a list of at
// most one), the widget panels mounted into the buffer shown, the
// composite buffer shown, with what runs an action its keys are bound to
// and what takes the text it copied, the hidden input that takes the
// keyboard, and that the keys changed (what the page says of them).
/** type KeyboardEditor = {
 *   run: (String) => Promise<Undefined>,
 *   setStatus: (String) => Undefined,
 *   modeBinding: (String) => ModeKey[],
 *   keyboardOwner: () => PluginPanel[],
 *   compositeShown: () => CompositeIn[],
 *   compositeAction: (EditorBinding) => Undefined,
 *   copied: (String) => Undefined,
 *   input: () => El,
 *   keysChanged: () => Undefined,
 * } */

export class Keyboard {
  /** constructor(editor: KeyboardEditor, editorKeymap: EditorKeymap) */
  constructor(editor, editorKeymap) {
    /** this.editor: KeyboardEditor */
    this.editor = editor;
    // The editor's keymap (`keymap.get`), read again with the settings.
    /** this.editorKeymap: EditorKeymap */
    this.editorKeymap = editorKeymap;
    this.keys = noKeys(); // key -> command, from plugins
    // The editor's plugins' actions: a handler name a binding can name
    // (`registerCommand`'s) -> the command that runs it.
    this.pluginActions = noKeys();
    // Keys a focused terminal leaves to the editor besides its commands'
    // (`TERMINAL_COMMANDS`): those parts ask for (`passKey`).
    /** this.terminalKeys: Set<String> */
    this.terminalKeys = new Set();
    // The keys of a chord typed so far (none: no chord is being typed).
    /** this.chord: String | Null */
    this.chord = null;
    // A chord of a panel's mode is being typed (the server holds its keys;
    // the status says them).
    /** this.bindings: Bindings */
    this.bindings = bindingsOf(this.editorKeymap, this.pluginActions, this.keys);
  }

  // A key pressed in a panel (a button, a list, a field) that the control
  // left alone: the editor runs it if it is bound and a chord (Ctrl, Alt
  // or an F key), except a field's own editing keys. True: it took it. A
  // terminal keeps its own (see terminalKey).
  panelKey(e) {
    const t = e.target;
    if (t === this.editor.input() || t.closest(".xterm") !== null) return false;
    const k = this.nameOf(e);
    if (!(e.ctrlKey || e.altKey || e.metaKey || /^F\d+$/.test(e.key))) return false;
    if (t.matches("input, textarea, select, [contenteditable]") && FIELD_KEYS.has(k)) return false;
    for (const cmd of found(this.keymap().get(k))) { this.editor.run(cmd); return true; }
    return false;
  }

  // A key pressed while a terminal has the keyboard: the editor runs the
  // ones it keeps (`TERMINAL_COMMANDS`' keys: the terminal's toggle,
  // moving between tabs and workspaces; and `terminalKeys`). True: it took
  // the key.
  terminalKey(e) {
    const k = e.type === "keydown" ? this.nameOf(e) : "";
    for (const cmd of found(this.keymap().get(k))) {
      if (!TERMINAL_COMMANDS.has(cmd) && !this.terminalKeys.has(k)) return false;
      e.preventDefault();
      this.editor.run(cmd);
      return true;
    }
    return false;
  }
  // Key `key` is left to the editor by a focused terminal too.
  /** method passKey(key: String) => Undefined */
  passKey(key) { this.terminalKeys.add(key); }

  // Key event `e` as the bindings name it (`keyBound`).
  /** method nameOf(e: DomEvent<El>) => String */
  nameOf(e) { return keyBound(e.key, e.code, e.shiftKey, e.ctrlKey || e.metaKey, e.altKey, (k) => this.keymap().has(k) || this.bindings.prefixes.has(k)); }

  // A key pressed in the editor.
  onKey(e) {
    if (["Control", "Shift", "Alt", "Meta"].includes(e.key)) return;
    const k = this.nameOf(e);
    // A chord being typed takes the key, as the editor's does: the chord
    // runs its command, waits for another key, or ends (the key with it).
    for (const held of listOf(this.chord)) {
      e.preventDefault();
      this.chord = none();
      this.chordKey(`${held} ${k}`);
      return;
    }
    // A plugin's panel holding the keyboard (the page's focus not in it
    // yet: it was given it this frame), else one shown in the active
    // split, takes the key, as the editor gives a panel its keys
    // (widget_runtime.js).
    for (const p of this.editor.keyboardOwner()) {
      e.preventDefault();
      p.given(k, typedBy(e.key, e.ctrlKey || e.metaKey, e.altKey));
      return;
    }
    // A buffer's mode's binding for the key (a plugin's buffer).
    for (const b of this.editor.modeBinding(k)) { e.preventDefault(); b.run(); return; }
    // A composite buffer's key is resolved by the server as the editor
    // resolves one: its pane and scroll keys, then the keymap's composite
    // context, whose moves, hunk jumps and copy the server makes; a key
    // bound to another action runs it here, and one it leaves is the
    // editor's.
    for (const c of this.editor.compositeShown()) {
      e.preventDefault();
      c.send({ kind: "key", key: k }, false).then((f) => {
        for (const x of listOf(f)) {
          for (const text of listOf(x.copied)) this.editor.copied(text);
          for (const b of listOf(x.action)) this.editor.compositeAction(b);
          if (!x.consumed) this.editorKey(k);
        }
      });
      return;
    }
    if (this.bindings.prefixes.has(k) || this.keymap().has(k)) { e.preventDefault(); this.editorKey(k); }
  }
  // Key `k` as the editor's keymap has it: a chord's first key waits for
  // the next, a bound key runs its command.
  /** method editorKey(k: String) => Undefined */
  editorKey(k) {
    if (this.bindings.prefixes.has(k)) { this.chordKey(k); return; }
    for (const cmd of found(this.keymap().get(k))) this.editor.run(cmd);
  }
  // The keys `seq` of a chord typed: one that begins a longer chord waits
  // for the next key; else the chord's command runs, if it has one.
  /** method chordKey(seq: String) => Undefined */
  chordKey(seq) {
    const said = keyText(seq).at(0) ?? seq;
    // (The chord being typed is the status bar's `{chord}`.)
    if (this.bindings.prefixes.has(seq)) { this.chord = some(seq); this.editor.setStatus(""); return; }
    const cmd = found(this.keymap().get(seq));
    this.editor.setStatus(cmd.length > 0 ? "" : `${said} does nothing here`);
    for (const c of cmd) this.editor.run(c);
  }

  // The chord being typed, as people write it (none: no chord is).
  /** method chordText() => String[] */
  chordText() { return listOf(this.chord).map((c) => keyText(c).at(0) ?? c); }

  // A plugin's key for `command`.
  /** method bindKey(key: String, command: String) => Undefined */
  bindKey(key, command) {
    this.keys.set(key, command);
    this.rebind();
  }

  // An editor plugin's action `name` runs `command`: a key the editor's
  // keymap binds to that action runs it.
  /** method pluginAction(name: String, command: String) => Undefined */
  pluginAction(name, command) {
    if (this.pluginActions.get(name) === command) return;
    this.pluginActions.set(name, command);
    this.rebind();
  }

  // Resolve with the next key pressed, as the keymap names it.
  /** method captureKey() => Promise<String | Null> */
  captureKey() {
    return new Promise((resolve) => {
      const f = (e) => {
        if (["Control", "Shift", "Alt", "Meta"].includes(e.key)) return;
        e.preventDefault();
        e.stopPropagation();
        window.removeEventListener("keydown", f, true);
        resolve(e.key === "Escape" ? null : keyName(e));
      };
      window.addEventListener("keydown", f, true);
    });
  }

  // The keymap, key -> command, and each command's keys (Bindings).
  keymap() { return this.bindings.byKey; }
  keysByCommand() { return this.bindings.byCommand; }
  // The keys bound to command `id` (none for most).
  /** method keyFor(id: String) => String[] */
  keyFor(id) { return this.bindings.byCommand.get(id) ?? []; }
  // The first key for command `id` as people write it ("Ctrl+Shift+K"): a
  // list of at most one.
  /** method keyLabel(id: String) => String[] */
  keyLabel(id) { return this.keyFor(id).slice(0, 1).flatMap(keyText); }
  // `what`, with command `id`'s key when it has one: "Go to Line (Ctrl+G)".
  /** method titled(what: String, id: String) => String */
  titled(what, id) { return this.keyLabel(id).map((k) => `${what} (${k})`).at(0) ?? what; }
  // The keymap changed (a plugin's key, the user's, the editor's): make it
  // again, and what the page says of the keys.
  /** method rebind() => Undefined */
  rebind() {
    this.bindings = bindingsOf(this.editorKeymap, this.pluginActions, this.keys);
    this.chord = none();
    this.editor.keysChanged();
  }
  // The editor's action command `id` runs (a list of at most one: none for
  // a command of this page's own).
  /** method actionOf(id: String) => String[] */
  actionOf(id) { return actionOf(id, this.pluginActions); }
  // Bind `key` to command `id` in the editor's configuration (`remove`:
  // take the user's binding of it out), as the editor's keybinding editor
  // writes one (`keymap.bind`): terminal and browser then both have it, and
  // the keymap comes back with the settings. False when `id` has no editor
  // action to bind. (The configuration of workspace `workspace`'s folder,
  // as the editor's is its active window's.)
  /** method bindInConfig(
   *   workspace: WindowId,
   *   key: String,
   *   id: String,
   *   remove: Boolean,
   * ) => Promise<Boolean> */
  async bindInConfig(workspace, key, id, remove) {
    for (const action of this.actionOf(id)) {
      await rpcIn(workspace, "keymap.bind", { keys: key, action, remove });
      return true;
    }
    return false;
  }
}
