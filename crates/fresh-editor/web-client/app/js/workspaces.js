// The server's workspaces as this page knows them: the list `hello` gave,
// kept up to date from the server's news of them (`workspace.added`,
// `workspace.changed`, `workspace.removed`, `workspace.status`), the dock's
// folders, and the one this page views. The editor's plugins see them as
// the editor's windows (editor_plugins.js `listWindows`); the orchestrator
// plugin draws them in the dock.
//
// What is the page's own: its title (the viewed workspace's name, host and
// trust) and the viewed workspace's terminals' states for its tabs. (Its
// work is seen as the plugin sees it, when it comes in front.)

import { hostText } from "./hosts.js";
import { listOf } from "./maybe.js";

// What the workspaces tell the page: its title changed, its terminals'
// states, and that the workspace it views was closed.
/** type WorkspacesEditor = {
 *   retitle: () => Undefined,
 *   terminals: (TermInfo[]) => Undefined,
 *   closed: () => Undefined,
 * } */

// A workspace's name as the dock shows it: the user's, else its agent's
// title, else the server's.
/** function displayName(w: WorkspaceEntry) => String */
export function displayName(w) {
  const agent = listOf(w.status).flatMap((s) => s.terminals).filter((t) => t.agent && t.title !== "").map((t) => t.title);
  return listOf(w.label).filter((l) => l !== "").at(0) ?? agent.at(0) ?? w.name;
}

export class Workspaces {
  /** method constructor(
   *   editor: WorkspacesEditor,
   *   list: WorkspaceEntry[],
   *   folders: String[],
   *   current: WindowId | Null,
   * ) => Undefined */
  constructor(editor, list, folders, current) {
    /** this.editor: WorkspacesEditor */
    this.editor = editor;
    /** this.list: WorkspaceEntry[] */
    this.list = list;
    /** this.folders: String[] */
    this.folders = folders;
    // The workspace this page views (none: none, or it was closed).
    /** this.current: WindowId | Null */
    this.current = current;
    this.closedHere = false;
  }

  /** method viewed() => WorkspaceEntry[] */
  viewed() { return this.list.filter((w) => w.id === this.current).slice(0, 1); }

  // ----------------------------------------------------------- the server's news

  /** method added(w: WorkspaceEntry) => Undefined */
  added(w) {
    if (!this.list.some((x) => x.id === w.id)) this.list.push(w);
  }
  /** method changed(w: WorkspaceEntry) => Undefined */
  changed(w) {
    const had = this.list.filter((x) => x.id === w.id);
    // A change carries no status: the one known stays.
    /** const next: WorkspaceEntry */
    const next = { ...w, status: w.status ?? had.flatMap((x) => listOf(x.status)).at(0) ?? null };
    this.list = had.length > 0 ? this.list.map((x) => (x.id === w.id ? next : x)) : [...this.list, next];
    if (w.id === this.current) this.renderTitle();
  }
  /** method removed(id: WindowId) => Undefined */
  removed(id) {
    this.list = this.list.filter((w) => w.id !== id);
    if (id !== this.current) return;
    this.current = null;
    this.closedHere = true;
    this.editor.closed();
    this.renderTitle();
  }
  /** method statusOf(id: WindowId, status: WorkspaceStatus) => Undefined */
  statusOf(id, status) {
    for (const w of this.list.filter((x) => x.id === id)) {
      w.status = status;
      if (w.id === this.current) {
        this.editor.terminals(status.terminals);
        this.renderTitle();
      }
    }
  }
  /** method foldersChanged(folders: String[]) => Undefined */
  foldersChanged(folders) { this.folders = folders; }

  // ----------------------------------------------------------- the title

  /** method renderTitle() => Undefined */
  renderTitle() {
    document.title = this.viewed().map((w) => `${displayName(w)} — Fresh`).at(0) ?? "Workspaces — Fresh";
    this.editor.retitle();
  }

  // What the top bar says of the workspace this page views: its name, its
  // host and whether it is trusted; that it was closed; or that there is
  // none.
  /** method title() => String */
  title() {
    for (const w of this.viewed()) {
      const trusted = listOf(w.status).some((s) => s.trusted);
      return `${displayName(w)} · ${hostText(w.host)}${trusted ? "" : " · restricted"}`;
    }
    return this.closedHere ? "Closed workspace" : "No workspace";
  }
}
