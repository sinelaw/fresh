// A window of the editor: one workspace as this page holds it (the
// editor's `Window`, src/app/window). Its buffers and documents, its
// splits and tabs, its terminals, its language servers' state, its
// processes and watches, and what is remembered of it: all kept while
// another window is shown, so coming back to it shows it as it was left.
// The editor's own state (its settings, keymap and configuration, the
// module, the plugins, the page's chrome) is the page's, once (app.js).
//
// A window is made the first time the page shows its workspace
// (`App.show`), from what the server says of the workspace then
// (`workspace.hello`); its parts are made for it, bound to it (main.js
// `makeWindow`). The server's events tagged with its workspace are its
// own, shown or not: its documents stay current while another is shown.

import { Pane, View } from "./view.js";
import { Buffer } from "./buffer.js";
import { Terminals } from "./terminal.js";
import { TerminalTabs } from "./terminal_tabs.js";
import { LayoutMemory } from "./layout_memory.js";
import { Session } from "./session.js";
import { FileOpening } from "./file_opening.js";
import { hostText } from "./hosts.js";
import { leaf, panesOf, everyPaneOf } from "./splits.js";

// A place Go Back returns to: a buffer and a byte in it.
/** type NavSpot = {buf: Buffer, pos: Number} */
// Two splits scrolled together (`linkScroll`): the anchors pairing their
// lines, each [a's line, b's], and where the last row sync left them
// (`syncRows`; none yet): the split that led, its top, and the top it
// gave the other.
/** type ScrollLink = {
 *   a: Pane,
 *   b: Pane,
 *   anchors: () => Number[][],
 *   last: RowSync | Null,
 *   waiting: Boolean,
 * } */
/** type RowSync = {driver: Pane, driverTop: Number, partnerTop: Number} */

// A window's parts, made bound to it (main.js): its terminals and their
// tabs, what this browser remembers of its workspace and puts back, and
// the files it opens, in the order asked for.
/** type WindowParts = {
 *   terminals: Terminals,
 *   terminalTabs: TerminalTabs,
 *   session: Session,
 *   memory: LayoutMemory,
 *   files: FileOpening,
 * } */

export class EditorWindow {
  // The window of the workspace `hello` describes, its first split
  // `pane`, its parts `parts` (made for it).
  /** method constructor(hello: WorkspaceHello, pane: Pane, parts: WindowParts) => Undefined */
  constructor(hello, pane, parts) {
    // Its id: its workspace's, the one every request about it names.
    /** this.id: WindowId */
    this.id = hello.id;
    // What the server said of the workspace when the window was made.
    /** this.hello: WorkspaceHello */
    this.hello = hello;
    this.root = hello.root;
    this.hostName = hostText(hello.host);
    this.trusted = hello.trusted;
    // The editor's Workspace Trust as its plugins read it: the level, and
    // whether a person chose it (`workspaceTrustLevel`,
    // `workspaceTrustChosen`).
    /** this.trustLevel: String */
    this.trustLevel = hello.trust_level;
    /** this.trustChosen: Boolean */
    this.trustChosen = hello.trust_chosen;
    // What was refused for want of a decision about the folder, which the
    // person is asked about (`trust_wanted`, then `workspace.trust_state`).
    /** this.trustWanted: String[] */
    this.trustWanted = hello.trust_wanted;
    // The other projects files were opened from, and the trust of each.
    /** this.trustProjects: ProjectTrust[] */
    this.trustProjects = hello.trust_projects;
    // The languages with a server on the host, and each one's server
    // started so far, as `lsp.status` says.
    /** this.lspLanguages: Set<String> */
    this.lspLanguages = new Set(hello.lsp);
    /** this.lspStatus: Dict<LspState> */
    this.lspStatus = hello.servers;
    // Every file's diagnostics the language servers reported, open or not,
    // by its URI, in their terms (`lsp.published`): the editor's
    // `getAllDiagnostics`.
    /** this.published: Map<String, PublishedDiagnostic[]> */
    this.published = new Map(Object.entries(hello.published));
    // Its buffers by id, and those of documents by document.
    /** this.buffers: Map<Number, Buffer> */
    this.buffers = new Map();
    /** this.docs: Map<Number, Buffer> */
    this.docs = new Map();
    // Diagnostics of documents being opened, by document (App
    // `placeDiagnostics`).
    /** this.earlyDiagnostics: Map<Number, LspDiagnostics> */
    this.earlyDiagnostics = new Map();
    // Its splits: the layout, the active split, the splits by when they
    // were last made active (the latest first), the split filling the
    // editor area (a list of at most one), each split's size as laid out
    // (by its place in the layout), the split the pointer scrolled last
    // (a list of at most one: `syncScroll`) and the splits scrolled
    // together.
    /** this.layoutTree: Layout<Pane> */
    this.layoutTree = leaf(pane);
    /** this.activePane: Pane */
    this.activePane = pane;
    /** this.focusOrder: Pane[] */
    this.focusOrder = [pane];
    /** this.maximized: Pane[] */
    this.maximized = [];
    /** this.splitSizes: Map<String, Number> */
    this.splitSizes = new Map();
    /** this.scrollDriver: Pane[] */
    this.scrollDriver = [];
    /** this.scrollLinks: ScrollLink[] */
    this.scrollLinks = [];
    // Where Go Back and Go Forward go.
    /** this.history: {back: NavSpot[], fwd: NavSpot[]} */
    this.history = { back: [], fwd: [] };
    // Processes started in it (`startProcess`): the results waiting for
    // their exit, and exits that came before the start was answered; and
    // the paths watched (`fs.watch`), by watch.
    /** this.waiting: Map<Number, (ProcResult) => Undefined> */
    this.waiting = new Map();
    /** this.exited: Map<Number, ProcResult> */
    this.exited = new Map();
    // Processes with their streams piped (`startPipe`): who hears each's
    // output, and while one is being started, the output that came before
    // its start was answered.
    /** this.piped: Map<Number, (String, String) => Undefined> */
    this.piped = new Map();
    /** this.earlyData: Map<Number, {stream: String, data: String}[]> */
    this.earlyData = new Map();
    this.pipesStarting = 0;
    /** this.watches: Map<Number, (String) => Undefined> */
    this.watches = new Map();
    // Its buffers whose files changed on disk under unsaved changes while
    // it was not shown: the user is asked about each when it is.
    /** this.changedOnDisk: Set<Buffer> */
    this.changedOnDisk = new Set();
    // Whether it was started (App `startWindow`: the first time it is
    // shown).
    this.started = false;
    // Whether its sidebar shows: its own, as each of the editor's windows
    // has its own file explorer shown or not (the page shows the shown
    // window's; its layout memory keeps it, `LayoutMemory`).
    this.sidebar = true;
    /** this.terminals: Terminals */
    this.terminals = parts.terminals;
    /** this.terminalTabs: TerminalTabs */
    this.terminalTabs = parts.terminalTabs;
    /** this.session: Session */
    this.session = parts.session;
    /** this.memory: LayoutMemory */
    this.memory = parts.memory;
    /** this.files: FileOpening */
    this.files = parts.files;
  }

  // Its splits, in layout order (a group's panels in place of the split
  // showing the group); every split with tabs, groups' panels too.
  /** method panes() => Pane[] */
  panes() { return panesOf(this.layoutTree); }
  /** method everyPane() => Pane[] */
  everyPane() { return everyPaneOf(this.layoutTree); }
  // The views of buffer `b`, in every split.
  /** method viewsOf(b: Buffer) => View[] */
  viewsOf(b) { return this.panes().flatMap((p) => p.views.filter((v) => v.buf === b)); }
  // Whether split `p` is one of its own.
  /** method hasPane(p: Pane) => Boolean */
  hasPane(p) { return this.everyPane().includes(p); }
}
