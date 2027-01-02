# The workspace server

> **Status: built.** One server, inside `fresh-editor`, holds a workspace's
> documents, files, processes, terminals and language servers. The web client
> is a thick client of it, and the terminal editor is another. Where this
> disagrees with the source, the source is authoritative.

## Where it lives

Everything is in the `fresh-editor` crate; there is no separate server or
protocol crate.

| Path | What |
|---|---|
| `src/workspace_server/host/` | The server: the orchestrator (workspaces, machines, the registry), a workspace's session (documents, terminals, processes, language servers, file watches), the hub that pushes events to clients |
| `src/workspace_server/protocol/` | The protocol: typed messages (`msg.rs`), the OT primitives (`fresh_core::ot`, re-exported), and an async Rust client (`client.rs`) that reaches a server over HTTP or in the same process |
| `src/workspace_server/editor_client.rs` | The terminal editor as a client: `serve` makes a window's connection a client of the process's server, in process; `connect` makes the editor a client of a server in another process, over HTTP |
| `src/workspace_server/http.rs` | The server over HTTP (`web` feature): `POST /api`, `GET /events` (Server-Sent Events), the web client's files and highlighter |
| `src/app/shared_docs.rs` | The editor's side of a shared document: the buffer's edit journal sent to the server one edit at a time, other clients' edits applied to the buffer |
| `web-client/` | The thick web client (`app/`), its Playwright suite (`e2e/`), and the part of `build.rs` that embeds it and builds its highlighter (`fresh-highlight-wasm`) for `wasm32-unknown-unknown` |

## The ways it runs

| Command | What runs |
|---|---|
| `fresh --web [ADDR]` | The session daemon on a server in the same process, serving it over HTTP (Fresh Desktop runs this). Browsers and `fresh -a` terminals share the session's documents. The server runs the language servers the browsers use |
| `fresh --workspace-server URL` | The terminal editor (URL: the address the server printed, `http://host:port/?token=…`) as a client of a running server: files and processes through the server's agent pipe, terminals as server terminals, documents shared |
| `fresh` | The editor on a server in its own process, as a library (no port): its documents, saves, disk following, terminals and language servers are the server's. The session daemon serves that server over HTTP too with `--web` |

Every window of the terminal editor is a client of one server in its
process, on the user's registry. Whoever runs the editor owns that server:
`main` starts it (`editor_client::start_server`) before the editor, the
session daemon starts its own, the GUI its own, a test harness one per
program run it stands for. The owner passes it to the editor's
constructor (`Editor::with_working_dir_opts` and the others take it as an
argument; there is no process-wide registry of servers) and, once the
editor has saved its workspaces at exit, calls `Orchestrator::shutdown`,
which writes the registry and stops what the workspaces started. When a window gets its connection
(`Editor::adopt_connection`, and the boot windows as they are built), the
connection's backend, whatever it is (this machine, SSH, a container),
becomes the host of a workspace of that server at the window's folder
(`Orchestrator::adopt`), and the window reaches its files, processes,
terminals, documents and language servers through that workspace
(`workspace_server::editor_client::serve`). A folder already open on that host
— in a browser, in another window — is that workspace: the window joins it
and they share its documents, unless its own connection to that host is
lost. A window keeps the connection and the workspace it was opened with
until it closes (see [Connections](#connections)), and then lets its
workspace go itself (`editor_client::release`, which `Editor::close_window`
calls).
Letting go names the workspace the window was given, not an id
(`Orchestrator::release`): one that is no longer started is untouched.
When its last window lets it go, the workspace stops, unless a client of
the server asked for it (opened it from the dock, viewed it, started it
again): one the registry keeps goes back to sleep, listed still, and one
it does not goes. `Orchestrator::adopt` never puts a second workspace under
a started one's id: the window's has a new one, and the
registry keeps only a window's workspace under the window's own id
(`editor_client::window_saved`). A workspace a window holds is not closed
from the dock under it. A remote session not connected
yet holds a local placeholder, not on the server, until it connects.

One set of language servers runs per workspace, the server's. An editor in
the same process attaches its language-server manager to it
(`LspManager::attach`): it asks the server for a language's servers, and
the server tells them of its documents' opens, edits, saves and closes, so
the editor sends none of its own for a shared document
(`Window::lsp_synced_by_server`).

### Connections

What a window's paths name is settled when it is opened and never changes:

- **A window's connection is for good.** Its machine and files are those of
  the `Connection` it was built with; there is nothing to give it another.
  Connecting to another machine opens a window there
  (`Editor::open_remote_window`), and disconnecting closes it, so a path is
  never read or saved on a machine other than the one it was opened on.
- **A link that drops is repaired inside its connection.** The agent channel
  of an SSH or Kubernetes connection is given a new transport
  (`spawn_reconnect_task_with`); the filesystem, the workspace and the open
  documents are the same objects before and after.
- **Only where programs run can change.** An `Authority` has its files
  (`machine`, `filesystem`) apart from its `Programs` (processes, terminals,
  language servers), which are one shared cell. Attaching a container
  (`Editor::run_programs_in`) sets that cell, for the workspace and every
  window on it at once. The files stay this computer's, and so do the
  documents, unsaved text and history. A container is refused where the
  files are on another machine.

Another window on the same workspace (Extract Tab) or another folder of the
same machine (Switch Project) is given the connection the first one has
(`editor_client::beside`, `Connection::for_project`).

Which machine a connection is to is one type, `Machine`, made from what the
connection was asked for, and compared nowhere but by equality. Two ways to
ask for one host (`far`, `me@far`) are two machines. Workspaces, the files'
last known contents and the cursor positions kept per file go by it.

A container's window has its files at once, and its programs on this machine
until its plugin attaches it; the agents its workspace keeps wait until then
(`Workspace::resume_agents`), so they are not started outside the container.

## The registry

The workspaces a user has are one list, the server's
(`workspace_server::host::registry`): one file per workspace,
`<data_dir>/workspaces/<encoded root>.<stable id>.json`. The server owns
its folder, stable id, name, host (`authority_spec`) and a `registry`
object (trust, dock folder, pin, times, worktree, agents to resume); the
editor's layout of the workspace is in the same file, and every write goes
through `registry::update_file`, which keeps the other side's keys. The
dock's folders and machines are in `<data_dir>/workspace-server/dock.json`.
Server files from before (`workspace-server/orchestrator-*.json`) are
folded in once and kept as `.migrated.bak`.

The server reads the registry as it is asked for: the folders asked about
(a window's, a folder opened), and all of it when something lists every
workspace, so a plain launch reads no more than its folder's files. What
it reads it lists asleep: nothing is started and no remote host is
contacted. A workspace starts when a client asks for it (a hello naming
it, opening its folder on its host, a window adopting
it by its stable id); a serving daemon (`restore`) starts at once the ones
with agents to resume. A workspace on a host it cannot reach stays asleep
with the reason. One whose local folder is gone is dropped from the
registry. A workspace on the agent host (the remote agent run locally) is not kept.

The editor reads its windows through its process's server
(`Orchestrator::registered`): the launch folder's at start, the rest when
the dock first lists workspaces; it forgets a folder's workspaces through
it (`forget`), and tells it when a window saves its workspace
(`window_saved`), from when on the registry keeps it under the window's
name. The server writes its own part of a file (agents, folder, pin,
times) without the name, except when the name is what changed, so it does
not write over a name the editor gave. A workspace a browser opens that
the registry keeps becomes an editor window too.

The editor's plugins are clients of the server
(`editor.workspaceServer(op, args)`, and the `workspace_server_event`
hook for what it tells its clients). The orchestrator plugin's dock files
workspaces in the server's folders, on the workspaces themselves, so the
editor's dock and the web client's show the same ones; the folders it kept
in its own state before are brought over once.

## Documents

The server sequences each document's edits. A client sends an edit against
the version it has (`doc.edit {doc, base, ops}`); the server transforms it
over the edits made since and broadcasts the result (`doc.ops`), the sender's
included, which is how a client learns its edit landed. The terminal editor
keeps one edit in flight per document, and applies other clients' edits to
its buffer without recording them for undo, so undo stays the user's own.

Nothing but the server writes a file, so a file is open for editing only
while its window holds the server's document of it: every buffer is put in a
window with its `Backing` (`app/window/buffers.rs`), and a file without a
document is read-only.

### Unsaved text: hot exit and interrupted saves

The server keeps every document's unsaved text in the editor's recovery
store (`<data dir>/recovery`), with the editor's own code
(`services::recovery`: the same entries, the same writer and reader), for
whichever client edits it (`host/recovery.rs`). Each workspace holds a lease
in the store as a running editor does. It writes the documents whose text
changed every `auto_recovery_save_interval_secs`, or when an editor in its
process asks on its own clock, and deletes an entry once its document has
no unsaved text (saved, reloaded, undone back to its file, discarded). A
workspace that stops lets its entries go as unsaved work; one that dies
leaves them under a dead lease, which the next start takes as the same.

Each entry says whose it is: the workspace it was last edited or opened in,
and the machine its file is on. Editor windows on one folder share a server,
so a window names itself when it asks for its documents to be written
(`recovery.write`, `window`); a window on a server of another process names
none, as it shows that server's own workspace. A workspace is saved as soon
as it has unsaved text, and work whose workspace is not saved is the next
one's opened on the folder. A window that is no saved workspace (`fresh
FILE`) leaves a saved one's work to it, edited or not.

A document a client opens for a file takes the unsaved text kept for that
file that nobody holds, whoever's it was: it is that client's from then on.
When a client asks what is left to show (`doc.unshown`), the rest of its
workspace's comes back as documents no client shows yet, modified, with
what was last edited on the root and is no saved workspace's; another saved
workspace's is left to it. A window that restores nothing (`--no-restore`)
is shown every workspace's (`everyones`), which stays each one's until it is
edited. When a window closes, the unsaved text that is its own goes back to
the store, for wherever its workspace is opened next. An editor's unnamed
buffers come back the same way for a client with no store of its own (a
browser), as untitled documents; an editor restores its own itself. An
untitled document also comes back when a client joins it by number, and a new
one takes a number none kept has. `doc.unnamed` lists the unnamed text left
anywhere, and `doc.recover_unnamed` brings one back here. A file that is
another version than the one the document was read from or last saved as
comes back as an untitled copy beside it. The
terminal editor opens what came back as tabs at startup, and so does the
web client, after the tabs it remembers: modified, and a copy named as the
file's unsaved copy (the document's info says whose copy it is, `copy_of`).

A save records itself in the document's entry before it writes, and writes
a temporary file renamed over the old one (or in place, with a copy kept in
the store where the editor looks for interrupted writes): a crash or a
failed write leaves the file as it was and the unsaved text kept.

The editor writes entries itself only for its unnamed buffers, which are no
server's document until they are saved.

## Plugin panels: the browser's own (decided 2026-12-04)

The server holds data; it does not host or draw a browser's UI. It used
to for plugin widget panels: `host/widgets.rs` ran each browser panel
with the editor's `PanelHost` on a server thread, laid it out in character
cells and answered the `widget.*` ops with the cells to draw, so every key
and click went to the server and back and a plugin's dialog in the browser
looked like terminal text. That is gone.

The browser gets a widget runtime of its own. The plugin (already in the
page), its panels' state and their drawing all live in the page: the
browser reads the plugin's widget spec and draws real controls with `tree`,
laid out by CSS. `host/widgets.rs` and the `widget.*` ops are removed
(2026-12-04): panes, floating panels, sidebar sections and prompt
toolbars are all the page's.

| Option | What it is | Outcome |
|---|---|---|
| A | The editor's widget code (`fresh-ui`, which depends on no backend, and the panel host) compiled to wasm, its draw list turned into page elements | Rejected: one implementation, but laid out in character cells, so controls sit on a grid rather than in CSS layout |
| B | A browser-native widget runtime | Chosen: native look, layout and input (input methods, text selection, screen readers), no round trip |

Scope: what the orchestrator needs, nothing more. The runtime takes the
existing plugin API, so the orchestrator plugin runs on it with at most
minor changes, but only the part of that API the orchestrator calls is
built:

- Panels: `mountWidgetPanel` / `updateWidgetPanel` / `unmountWidgetPanel`,
  `mountFloatingWidget` / `updateFloatingWidget` / `unmountFloatingWidget`
  (through `plugins/lib/widgets.ts`'s `WidgetPanel` and
  `FloatingWidgetPanel`), `widgetMutate`, `widgetCommand`,
  `getPanelFocusKey`, and the widget events back to the plugin.
- `floatingPanelControl`: focus, blur, anchor, fullscreen.
- Widget kinds: row, col, text, label, button, toggle, radio, dropdown,
  list, tree, labeledSection, divider, spacer, hintBar, overlay, raw.
- The editor's behaviour is the reference for what each kind does with keys,
  focus and events; how it looks is the browser's. Sizes in character cells
  become hints to CSS layout; where a spec only makes sense on a cell grid
  (`raw`), the plugin changes a little.

Built (`web-client/app/js/widget_runtime.js`, the spec read by
`widget_spec.js`, floating panels placed by `floating.js`): the panels and
kinds above, in a pane and floating (a dialog, a popup at a cell, the left
column's dock). A pane's panel that is a page (`options.page`: the Welcome
screen) is the whole pane, scrolled by the keys none of its controls
takes. Keys go as the editor routes a panel's: a chord of the panel's mode
held key by key, its shortcuts, the focused control, the panel's own keys,
its mode's other keys, then the panel's place (a dialog keeps a key,
the dock gives a chord on to the editor, a pane keeps a character and
gives the editor another key). The plugins already running in the
browser with pane and floating panels (welcome_screen, git_log,
code-tour, audit_mode, search_replace) run on it too, and workboard,
whose Board lens is the runtime's board: the editor's selection by card
key, its keys (fresh-editor-core `widgets/kinds/board.rs`) and its drag
(src/app/board_motion.rs: the ring where the card was, the landing gap
opening and the gaps closing, the card drawn where it was dropped until
the plugin sends the board again), the gaps' motion a CSS animation.

Not built: the kinds dualList, number, popup, component, windowEmbed.

Sidebar sections (markdown_toc) and prompt toolbars (git_grep) run on the
runtime too (`sections.js`; the toolbar under the palette's prompt).

The cost accepted: widget behaviour (focus, keys, list and tree navigation,
toolbar wrapping, dragging) exists in the editor and in the browser, and
new widget features are written in both. What the server lays out for
browser panels today goes with it: sidebar sections, floating panels,
dragging in trees and boards, multi-row toolbars, the `pickFile` folder
browser (`browse.*`); page panels are to be weighed against this too.

## Known gaps

- Files whose text is not UTF-8, and huge files (read as they are viewed),
  are not shared: the editor reads and writes them itself.
- Saving through a server in another process (`--workspace-server`): the
  sudo prompt (in local mode on the server the editor's prompt takes the
  server's refusal as its own).
- No reconnection: a client whose server goes away keeps its buffers but no
  longer shares them.
- The agent behind `--workspace-server` needs `python3` on the server's host.
- A server in another process (`--workspace-server`) writes its documents'
  unsaved text on its own clock, so a crash there loses up to one interval
  of edits; an editor joining a large file's unsaved changes there is
  refused.
