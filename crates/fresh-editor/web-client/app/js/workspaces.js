// The server's workspaces as this page knows them: the list `hello` gave,
// kept up to date from the server's news of them (`workspace.added`,
// `workspace.changed`, `workspace.removed`, `workspace.status`), the dock's
// folders, and the one this page shows. The editor's plugins see them as
// the editor's windows (editor_plugins.js `listWindows`); the orchestrator
// plugin draws them in the dock.
//
// What is the page's own: its title (the shown workspace's name, host and
// trust), each workspace's terminals' states for its window's tabs, and
// which workspace to show when none is asked for or the one shown is
// closed (`choose`). (A workspace's work is seen as the plugin sees it,
// when it comes in front.)

import { rpc } from "./rpc.js";
import { hostText } from "./hosts.js";
import { listOf } from "./maybe.js";

// What the workspaces tell the page: its title changed, a workspace's
// terminals' states, and that a workspace was closed.
/** type WorkspacesEditor = {
 *   retitle: () => Undefined,
 *   terminals: (WindowId, TermInfo[]) => Undefined,
 *   removed: (WindowId) => Undefined,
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
   * ) => Undefined */
  constructor(editor, list, folders) {
    /** this.editor: WorkspacesEditor */
    this.editor = editor;
    /** this.list: WorkspaceEntry[] */
    this.list = list;
    /** this.folders: String[] */
    this.folders = folders;
    // The workspace this page shows (none: none yet, or it was closed).
    /** this.current: WindowId | Null */
    this.current = null;
    this.closedHere = false;
  }

  /** method viewed() => WorkspaceEntry[] */
  viewed() { return this.list.filter((w) => w.id === this.current).slice(0, 1); }

  // The workspace to show: `asked` when the server has it, else its
  // first, else the user's home folder, opened as the editor opens the
  // folder it starts in (and listed now). As the page starts (`?ws=`), and
  // when the one shown was closed.
  /** method choose(asked: WindowId | Null) => Promise<WindowId> */
  async choose(asked) {
    for (const w of [...this.list.filter((x) => x.id === asked), ...this.list].slice(0, 1)) return w.id;
    // (Of no workspace: the one shown, if any, is gone.)
    const { home_dir } = await rpc("plugins.list", { file_launch: false, workspace: null });
    const { workspace } = await rpc("workspace.open", { root: home_dir, trusted: false, workspace: null });
    this.added(workspace);
    return workspace.id;
  }

  // Workspace `id` is the one shown now.
  /** method show(id: WindowId) => Undefined */
  show(id) {
    this.current = id;
    this.closedHere = false;
  }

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
    if (id === this.current) {
      this.closedHere = true;
      this.renderTitle();
    }
    this.editor.removed(id);
  }
  /** method statusOf(id: WindowId, status: WorkspaceStatus) => Undefined */
  statusOf(id, status) {
    for (const w of this.list.filter((x) => x.id === id)) {
      w.status = status;
      this.editor.terminals(id, status.terminals);
      if (w.id === this.current) this.renderTitle();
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

  // What the top bar says of the workspace this page shows: its name, its
  // host and whether it is trusted; that it was closed; or that there is
  // none.
  /** method title() => String */
  title() {
    if (this.closedHere) return "Closed workspace";
    for (const w of this.viewed()) {
      const trusted = listOf(w.status).some((s) => s.trusted);
      return `${displayName(w)} · ${hostText(w.host)}${trusted ? "" : " · restricted"}`;
    }
    return "No workspace";
  }
}
