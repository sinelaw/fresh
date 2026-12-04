// Fresh web: the keyboard's routing. The keymap (the editor's, the
// plugins' keys and the user's own), chords, the keys a focused terminal
// or panel leaves to the editor, and a key pressed in the editor: a
// buffer mode's binding, a widget panel's, else the keymap's.
//
// What it asks of the editor is `KeyboardEditor` (main.js builds it).

import { WidgetPanel } from "./widgets.js";
import { CompositeIn } from "./composite.js";
import { read, write } from "./store.js";
import { bindingsOf, keyText } from "./keymap.js";
import { listOf, found, some, none } from "./maybe.js";

// The user's own key bindings' storage key (it names their shape: what is
// kept in another shape is left alone). They bind this client's commands,
// most of which the editor has no action for, so this browser keeps them;
// the settings are the editor's (settings.js).
const KEYS_KEY = "fresh-web:keys";

// The user's own key bindings this browser remembers.
/** function loadUserKeys() => Dict<String> */
export function loadUserKeys() {
  /** const keys: Dict<String> | Null */
  const keys = read(KEYS_KEY);
  return keys ?? {};
}

// The plugins' key bindings, typed.
/** function noKeys() => Map<String, String> */
function noKeys() { return new Map(); }
// The keys a text field keeps for its own editing.
const FIELD_KEYS = new Set(["C-a", "C-c", "C-v", "C-x", "C-z", "C-S-z", "C-y", "C-Left", "C-Right", "C-S-Left", "C-S-Right", "C-Backspace", "C-Delete", "C-Home", "C-End", "C-S-Home", "C-S-End"]);

// Keys the keymap names its own way.
const KEY_NAMES = new Map([["ArrowUp", "Up"], ["ArrowDown", "Down"], ["ArrowLeft", "Left"], ["ArrowRight", "Right"], [" ", "Space"], ["Escape", "Esc"]]);

// The commands a focused terminal leaves to the editor (their keys): its
// toggle, moving between tabs, and the workspaces'.
const TERMINAL_COMMANDS = new Set(["terminal.toggle", "view.nextTab", "view.prevTab", "orchestrator.focus", "orchestrator.switch"]);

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
 *   panelsShown: () => WidgetPanel[],
 *   compositeShown: () => CompositeIn[],
 *   compositeAction: (EditorBinding) => Undefined,
 *   copied: (String) => Undefined,
 *   input: () => El,
 *   keysChanged: () => Undefined,
 * } */

export class Keyboard {
  /** constructor(editor: KeyboardEditor, editorKeymap: EditorKeymap, userKeys: Dict<String>) */
  constructor(editor, editorKeymap, userKeys) {
    /** this.editor: KeyboardEditor */
    this.editor = editor;
    // The editor's keymap (`keymap.get`), read again with the settings.
    /** this.editorKeymap: EditorKeymap */
    this.editorKeymap = editorKeymap;
    this.keys = noKeys(); // key -> command, from plugins
    // The editor's plugins' actions: a handler name a binding can name
    // (`registerCommand`'s) -> the command that runs it.
    this.pluginActions = noKeys();
    /** this.userKeys: Dict<String> */
    this.userKeys = userKeys;
    // Keys a focused terminal leaves to the editor besides its commands'
    // (`TERMINAL_COMMANDS`): those parts ask for (`passKey`).
    /** this.terminalKeys: Set<String> */
    this.terminalKeys = new Set();
    // The keys of a chord typed so far (none: no chord is being typed).
    /** this.chord: String | Null */
    this.chord = null;
    // A chord of a panel's mode is being typed (the server holds its keys;
    // the status says them).
    this.panelChord = false;
    /** this.bindings: Bindings */
    this.bindings = bindingsOf(this.editorKeymap, this.pluginActions, this.keys, this.userKeys);
  }

  // A key pressed in a panel (a button, a list, a field) that the control
  // left alone: the editor runs it if it is bound and a chord (Ctrl, Alt
  // or an F key), except a field's own editing keys. True: it took it. A
  // terminal keeps its own (see terminalKey).
  panelKey(e) {
    const t = e.target;
    if (t === this.editor.input() || t.closest(".xterm") !== null) return false;
    const k = keyName(e);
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
    const k = e.type === "keydown" ? keyName(e) : "";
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

  // A key pressed in the editor.
  onKey(e) {
    if (["Control", "Shift", "Alt", "Meta"].includes(e.key)) return;
    const k = keyName(e);
    // A chord being typed takes the key, as the editor's does: the chord
    // runs its command, waits for another key, or ends (the key with it).
    for (const held of listOf(this.chord)) {
      e.preventDefault();
      this.chord = none();
      this.chordKey(`${held} ${k}`);
      return;
    }
    // A widget panel mounted into the buffer shown takes every key first,
    // routed by the server as the editor routes a panel's keys: a shortcut
    // of the buffer's mode or a chord's next key, then the focused
    // control, then the mode's binding (a chord's first key held for the
    // next), then the panel's own; a command of the mode runs here
    // (widgets.js), and a key it leaves is the editor's.
    for (const w of this.editor.panelsShown()) {
      e.preventDefault();
      w.key(k, typedBy(e.key, e.ctrlKey || e.metaKey, e.altKey)).then((f) => {
        for (const x of listOf(f)) {
          if (x.chord !== "") { this.panelChord = true; this.editor.setStatus(`${x.chord} …`); continue; }
          if (this.panelChord) { this.panelChord = false; this.editor.setStatus(""); }
          if (!x.consumed) this.editorKey(k);
        }
      });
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
  // A key pressed in a sidebar section that holds the keyboard (a page
  // event, sections.js): the section's first, routed by the server as the
  // editor routes a focused section's keys; one it leaves is the editor's.
  /** method sectionKey(e: Ev, w: WidgetPanel) => Undefined */
  sectionKey(e, w) {
    const k = keyNamed(e.key, e.code, e.shiftKey, e.ctrlKey || e.metaKey, e.altKey);
    e.preventDefault();
    w.key(k, typedBy(e.key, e.ctrlKey || e.metaKey, e.altKey)).then((f) => { for (const x of listOf(f)) if (!x.consumed) this.editorKey(k); });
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
    if (this.bindings.prefixes.has(seq)) { this.chord = some(seq); this.editor.setStatus(`${said} …`); return; }
    const cmd = found(this.keymap().get(seq));
    this.editor.setStatus(cmd.length > 0 ? "" : `${said} does nothing here`);
    for (const c of cmd) this.editor.run(c);
  }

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
    this.bindings = bindingsOf(this.editorKeymap, this.pluginActions, this.keys, this.userKeys);
    this.chord = none();
    this.editor.keysChanged();
  }
  // Bind `key` to `command` for this user (null: unbind it), kept in the
  // browser.
  /** method setUserKey(key: String, command: String | Null) => Undefined */
  setUserKey(key, command) {
    const others = Object.entries(this.userKeys).filter(([k]) => k !== key);
    this.userKeys = Object.fromEntries(command === null ? others : [...others, [key, command]]);
    write(KEYS_KEY, this.userKeys);
    this.rebind();
  }
}
