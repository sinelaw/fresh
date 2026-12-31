# The workspace server and the web client

Fresh split in two: a Rust **data server** (`src/workspace_server/`) that
owns the workspaces of a machine, and thick clients that are the whole
editor experience — the **web client** here (`app/`), and the terminal
editor (`fresh --workspace-server URL`). The server is built on the
editor's own engine: the lazy piece-tree buffer, its filesystem
abstraction, its authorities and the remote agent.

## Running

```
cargo run -p fresh-editor --features web -- --web [ADDR] [FILES…]
```

`fresh --web` runs the session daemon for the current folder in the
foreground, with the workspace server in the same process, and serves the
web client from it. Open the printed URL (`http://127.0.0.1:8137/?token=…`
by default; `ADDR` is another `host:port`, and the server answers on
loopback or that host only). `fresh -a` in the same folder attaches a
terminal to the same session: browsers and terminals edit the same
documents. Ctrl+C (or `kill`) quits it as the daemon quits, keeping unsaved
text. A folder with a session already running is refused; `--session-name
NAME` serves a separate one.

The token is kept, for this user only, in the data folder
(`workspace-server/token-ADDR`), so a page left open across a restart on
the same address is still let in (Fresh Desktop chooses its own,
`FRESH_WEB_TOKEN`). The page keeps it as a cookie and drops it from the
address; a page without it is refused (`Fresh cannot start: the server
refused it`). A page whose event stream dropped picks up where it was when
it reconnects within 30 seconds; one the server can no longer take back (it
restarted, or the page was away longer) says so over the page, with a
Reload.

The folder is trusted, or not, as the editor decides it for that folder
(Workspace: Trust): an untrusted workspace has no processes, terminals or
language servers (and no probing for them) until it is trusted. Files and
documents work.

The first workspace is on the editor's host for the folder:

| Host | How |
|---|---|
| This machine | `fresh --web`: files, processes and terminals here. |
| SSH | `fresh --web user@host:path`, as `fresh -a user@host:path`. Files go through the editor's remote agent (a Python script bootstrapped over one `ssh` connection: ranged reads, line counting, walking and searching on the remote side), and it reconnects. Processes run through the agent; terminals and language servers through `ssh` with the same port, identity and options. Key-based login is required. Needs `python3` on the remote. |

The web client opens more workspaces, on this machine, an SSH machine, or a
running container (files on this machine; processes, terminals and language
servers through `docker exec`, with the folder bind-mounted at the same
path, checked at start), and moves between them (see Orchestrator).

`FRESH_WEB_CLIENT=crates/fresh-editor/web-client/app` serves the client from that folder
instead of the copy embedded at build time, so client changes need only a
reload.

## Architecture

**The server is the data authority.** It holds workspaces
(`src/workspace_server/host/orchestrator.rs`), each a root on a host reached through its own
`Authority` (`src/workspace_server/host/authority.rs`), which is the editor's own authority
(`fresh::services::authority::Authority`) for that host: this machine, SSH,
a container, or the remote agent run locally.
Each workspace (`src/workspace_server/host/workspace.rs`) owns its trust, documents, terminals,
processes, watches and language servers; nothing is shared between two. The authority supplies the host's filesystem (the
editor's `FileSystem` trait: `StdFileSystem` or the agent's
`RemoteFileSystem`) and runs every process, through the editor's spawners:
a client's `proc.run`, git and the language-server probe through its
one-shot spawner, language servers through its long-running spawner, and a
terminal's shell (or agent command) through its terminal wrapper.
Nothing in the server touches the disk or spawns a program except through it;
the one exception is reading the client's own files under `FRESH_WEB_CLIENT`.

Processes are run and stopped as the editor runs and stops them: a
killed process is stopped with its process group on its host — here, through
the remote agent on an SSH host, or in the container (the editor's spawners,
`services/remote/process_group.rs`) — and so is a language server when it
is stopped. Closing a terminal kills its local end, which hangs up a shell
reached through `ssh -t`. A remote agent command runs in the user's login
shell there; other programs take the host's environment as the editor's
spawner gives it. A disconnected client's processes, and on
`SIGINT`/`SIGTERM` everything the server started, are stopped this way.

**Documents** (`src/workspace_server/host/docs.rs`) are the editor's lazy piece-tree `Buffer`
behind a windowed API: a client asks for runs of lines around a byte offset
and never receives a whole file, so a multi-gigabyte file costs what its
window costs. A file over 10 MB opens without a line index; the index is
built in the background, counting newlines through the filesystem (on the
remote side over SSH). Each document has one ordered edit log: clients edit
optimistically against a log version, the server transforms late edits past
what was sequenced since (fresh-core `ot`, which the page runs through its WebAssembly module: `app/js/wasm.js` `rebase`) and
broadcasts each batch with the newlines it changed. A document is shared by
every client that opens it; it is dropped when the last one closes it,
unless it has unsaved edits, which wait for the next client. Closing with
`discard` gives them up instead: when no other client holds the document it
is dropped, and the file opens again as it is on disk; while others hold it,
the edits are theirs too and stay (the reply says how many others there
are). The client asks Save / Discard / Cancel when the last tab of a
modified file (or a split holding it) closes. Saving refuses
if the file changed on disk since it was loaded or last saved, unless forced.

A document need not have a file. `doc.new` makes an **untitled** one
(File ▸ New File, Ctrl+N): empty, named `Untitled-N` with the smallest
number no open untitled document has, its language server URI
`untitled:Untitled-N`. It is a document like any other — edited through
the log, shared, kept by the server while it has unsaved text after its
last client went — except that it cannot be saved in place: Save asks for
a name and sends `doc.save_as`, which writes the text through the
document's filesystem and binds the document to that file (path, language
detected from the name, disk signature; the language server sees the
untitled URI closed and the file's opened). Save As on a file's document is
the same operation: the document moves to the new file, and the old one
stays as it was last saved. An empty untitled document closes without a
question and is gone; one with text asks Save / Discard / Cancel. A
browser remembers an untitled tab in its layout by its number and gets it
back on reload (`doc.open {untitled}`) while the server still keeps it —
it is unsaved text, so it does not outlive the server.

Documents follow the workspace's own file operations. `fs.rename` of an
open file, or of a folder holding open files, moves their documents with
them: the path changes, the language is detected again from the new name,
the language server gets `didClose` for the old URI and `didOpen` for the
new, and every client holding one gets `doc.renamed` and relabels its
buffer; a later save writes the new path. `fs.delete` of an open file keeps
its document with its text, marked unsaved, and its clients get
`doc.deleted`: closing it asks to save or discard like any unsaved buffer,
and saving writes the file again (with its folder). A huge file open as a
document is read from disk as it is viewed, so renaming or deleting it
while open is refused (`in_use`). Renaming onto the name of an unsaved
document is refused (`exists`).

Documents also follow changes made outside the editor (a terminal, `git
checkout`, another tool). The server polls each open document's file
signature (size, mtime) through the filesystem every half second; its own
saves record the signature they leave, so they are never taken for a
change. When the file changed:
- with no unsaved edits, the new text is applied as an edit from the server
  (client `0`): a line diff trimmed to the characters that differ, sent as
  ordinary `doc.ops`, so every client's text, cursors, decorations and undo
  carry through it as through anyone's edit;
- with unsaved edits, the clients get `doc.changed_on_disk` once per change
  and offer Reload (`doc.reload`: the disk's text replaces every client's
  unsaved edits, as edits) or Keep mine (the next save is forced);
- a huge document reads its unedited text from the file, so it cannot keep
  anything over a change: it is loaded again with a new log, and clients get
  `doc.reloaded` (`lost` when it had unsaved edits) and fetch their windows
  again; edits based on the old log are refused (`resync`);
- a deleted file is handled as `fs.delete` is (`doc.deleted`).

**Terminals** (`src/workspace_server/host/terminal.rs`) are PTYs running the authority's shell
(or a command in it: an agent session); the server streams raw bytes with
stream offsets and keeps a replay buffer, and each client runs its own
emulator (xterm.js). Terminals belong to the workspace and outlive clients.
In the client a terminal is a tab, in any split, as a file is (Terminal:
Toggle, Ctrl+`, opens one in a split under the editor; closing a
terminal's last tab closes the terminal); an agent's terminal that no tab
shows opens in one when the workspace's page loads, so a new agent
workspace opens on its agent.
The server also reads each terminal's stream for the orchestrator: the title
a program sets, the bell, and its state as the editor's orchestrator reads
it — `working` (output in the last five seconds, or shell integration, OSC
133 and OSC 9;4, says a command runs), `waiting` (quiet, and one of its last
lines matches the editor's detection rules: `[y/n]`, "Do you want to…",
"Esc to cancel", …), `done` (quiet after at least 1.5 s of output nobody
has looked at), `idle`, `unknown` (no output yet), `exited`. **Language servers** (`src/workspace_server/host/lsp.rs`): one per
language, reached through the editor's own client (`src/services/lsp/`,
one `LspManager` per workspace) and configured as the editor configures
them (the `lsp` section of its config, read for the workspace's folder: a
server starts with the language's first document when it is set to
`auto_start`, else on `lsp.restart`), kept in sync from the edit log; requests are routed in, and
diagnostics go out as data tagged with the version they describe. What a
server asks of the workspace is answered there: an edit it applies
(`workspace/applyEdit`, `src/workspace_server/host/lsp_edit.rs`) is made to the documents whole
or not at all — an open one through its log, as an edit from the server; a
file not open is opened for it and left unsaved. What a server registers
(`client/registerCapability`) adds to what it offers. A server that is
asked for diagnostics (`textDocument/diagnostic`) is asked for each open
document when it opens, once its edits rest, and when the server asks
(`workspace/diagnostic/refresh`); a full report is handled as a published
one. A server asking for its inlay hints again
(`workspace/inlayHint/refresh`, and the same for semantic tokens and code
lenses) has
every client ask (`lsp.refresh`). Semantic tokens are answered decoded
with the server's legend (`{line, character, length, type, modifiers}`).
A server that registered file watchers (`workspace/didChangeWatchedFiles`)
is told of the files they match that the workspace creates, writes,
renames or deletes (`fs.*`, saves), and of the changes it sees on disk to
open documents' files; other changes made outside the editor are not seen
(the host's tree is not watched).
**Ignore rules** are git's, through the editor's `GitIgnores`
(`fresh::services::gitignore`; the editor's file explorer matches the same way):
`.git/info/exclude`, the root's `.gitignore` and every nested `.gitignore`,
a deeper file deciding over a shallower one, and nothing inside an ignored
folder is ever included again. They are read through the filesystem; file
finding and project search leave ignored files out, and `fs.list` marks each
entry `ignored` (the explorer dims them). **Watches** poll a path's size and modification time through the filesystem,
so they work on any host.

**The client is the editor** (`app/`): layout, views, cursors, undo,
search, the palette and every decoration and marker live there, and
features are client plugins (`app/plugins/`) on a browser-native panel
API, and the editor's own plugins (`crates/fresh-editor/plugins/*.ts`)
run here on the editor's plugin API (`app/js/editor_plugins.js`, from
`plugins.list`): the editor's `getEditor()` / `registerHandler` globals,
a scope of their own each, and `editor.*` over this client. That API comes
over in stages; `RUNS` names the plugins whose every call it answers
(`git_statusbar`, `goto_with_selection`, `git_gutter`, `diff_nav`,
`git_find_file`, `find_references`: the language server's references and
implementations are listed by it, as in the editor; `git_blame`;
`git_grep`, whose prompt toolbar is a widget panel;
`diagnostics_panel`, in the utility dock, which replaced `lsp.js`'s own
diagnostics panel; `git_log`, a buffer group — its toolbar, log and the
selected commit's diff as panels of one tab — which replaced the
client's own git log (its own "Diff Current File" and Myers diff went
too: `audit_mode`'s Compare with Last Commit is the editor's); `compare_files`, two files side by side in a buffer group whose
panels show the files' own buffers, diffed by the server with the
editor's own diff (`doc.compare`) and scrolled together by the editor's
own line mapping (the WebAssembly module's `sync_map`), which replaced
`compare.js`; `markdown_compose`, a Markdown file composed in place, the
lines offered to it as drawn (`lines_changed`) as the editor offers them,
which replaced `markdown.js`'s compose view; `markdown_toc`, a Markdown
file's headings in a section of the sidebar (`mountSidebarSection`: its
body laid out by the server as the editor lays out a section's, placed
by `sections.js` under the client's own sidebar panels, shown while its
buffer is the active one), which replaced `markdown_contents.js`;
`image_viewer`, an image file opened as its picture, below;
`welcome_screen`, the Welcome page, a page panel (`options.page`: the
whole pane, scrolled by the keys none of its controls takes) opened on a
start that names no file (`?open=`
is this client's file launch), its toggles saved to the user's config as
the editor saves a setting (`config.save`; its Settings entry opens the
Settings page, `open_settings`), which replaced `welcome.js`; and a client plugin that does
what one of those does is removed.

`code-tour` is off in the browser for now (left out of `RUNS`, its menu
and its browser test with it): it runs on the page's widget runtime, its
step's prose (a `text` widget with `markdown: true`) read by the page's
own markdown reader (`app/js/prose.js`) and drawn as page elements, but
its look is not ready.

`markdown_compose` is the one Markdown parser for documents, and draws for
both clients from one parse (a plugin panel's markdown text is read by
`prose.js`, above). For the terminal it conceals the markup, reflows
paragraphs by soft breaks at the compose width, frames tables and draws
code blocks with box-drawing virtual lines, all `composeOnly`. For a
document it also declares what each line is (`addDocumentLine`: a
heading and its level, a paragraph, a list item with its indent as
written (the column its text starts at, where a nested item puts its
marker) and marker, a quote and its depth, a code line, a table row with
its cells and the delimiter row's alignment, a rule; whether the line
continues the block above; an underline (`===`, `---`) that makes the
paragraph above it a heading; its markup). A compose view of a buffer
with document lines is drawn by `app/js/doc.js` as a web document, in a
proportional font: sized headings (setext ones too, their underline
hidden), paragraphs the browser wraps, lists laid out at their source
columns, quotes, code blocks in the editor's font with their language,
HTML tables, folding by section. An image on a line of its own (`kind:
"image"`, its file in `src`) is its picture, read through the server
(`fs.read_bytes`, `app/js/pictures.js`) and drawn at its natural size, no
wider than the document; a URL is not fetched (its line names it, as the
terminal editor's does), and while the picture is read, when it cannot
be, or while a cursor is on the line, the line's text is drawn. A code
block a program drew (a mermaid diagram, math: its `drawing`) is the rows
the program drew, as the terminal editor draws them, unless it is folded
or a cursor is in it; with the renderer missing, those rows are the
editor's message saying so. There the blocks take the place of the
compose-only conceals, soft breaks, virtual lines and virtual text (any
plugin's, by that rule, not by plugin); overlays still style the text,
and a line's markup shows as written, dim, while a cursor is on it. No
line is drawn before the buffer's plugins have had it: a frame that would
draw a line not yet offered (or offered in a batch its handlers have not
run) offers it and leaves the last frame as it was, and the frame after
draws it as declared. Home and End go to the start and end of the line as
drawn (a wrapped paragraph's visual line); Alt+drag selects the block
between the bytes drawn under its corners (their source lines and
columns). The scrollbar is the document's: each block's height is kept
line by line with the text (`docindex.js`, chunked sums), and only a block
whose drawing changed is laid out unseen and measured again (its lines
edited or redeclared, their decorations, a fold over it, a cursor entering
or leaving it; every block once when the width changes), so the thumb's
place and size, and a click or drag on it, are by the document's real
height. An edit moves the lines the plugins have seen as the editor moves
them (`adjust_seen_byte_ranges_for_edit`): only the lines it touched are
offered again; a document opened is offered all its lines once. The terminal editor checks a
declaration (an invalid one throws) and keeps nothing of it: it draws its
compose views in cells. A buffer
group (`createBufferGroup`) is a tab of the split it was made in: shown,
its panels (splits without tabs of their own) take the split's place
under its tab bar; another of the split's tabs shown puts the split back,
and closing the group's tab closes its panels' buffers. Made `inTabOf`
the buffer whose tab the split shows, it is shown in that tab instead,
as the editor shows it: the tab stays the buffer's (its name, its place,
closing it closes the group too), and the group closes when that tab
leaves the split. `markdown_compose`'s dual mode is such a group: the
file's source beside its document, kept at the same line by a scroll-sync
group (`createScrollSyncGroup`, whichever side scrolls). A plugin's own
panels — a pane's (`mountWidgetPanel`) and a floating one
(`mountFloatingWidget`: a dialog, a popup anchored at a cell, or the left
column's dock, placed by `app/js/floating.js` as the editor places them)
— are the page's: its widget runtime (`app/js/widget_runtime.js`, the
spec read by `widget_spec.js`) holds each panel's state and draws its
controls on the tree library as real controls (buttons, fields, lists,
trees), with the editor's widget behaviour: the keys routed as the
editor routes a panel's (a chord of its mode held key by key, its
shortcuts, the focused control, the panel's own keys, its mode's other
keys, then the editor), the events its plugin hears, its mutations and
commands. It draws the kinds the orchestrator and workboard plugins use
(row, col, hint bar, label, raw rows, toggle, dropdown, radio, button,
spacer, divider, list, tree, text, labelled section, overlay, board),
and the rest of the editor's but `windowEmbed`, which is refused
(`widget_spec.js` `REFUSED_KINDS`). A board is the editor's: its columns side by side, each
scrolling its cards; one selection across them that stays on its card
wherever the plugin moves it (↑/↓, Home/End, PgUp/PgDn in a column,
←/→ to the nearest card of the next column with cards and back to the
one left, Enter or a double click to open); Shift+arrows and a drag ask
the plugin to `move` a draggable card, the drag drawn as the editor
draws it (a ring where the card was, a gap opening where it would land
with its lines dimmed in it, the gaps it leaves closing). Every plugin
panel is drawn this way: in a pane, floating, as a sidebar section's body
(`mountSidebarSection`, `app/js/sections.js`) and as a prompt's toolbar
(`setPromptToolbar`); the server lays out none. The events go to the
owning plugin's `widget_event` hook. A program's picture (`captureProgramImage`) is
captured on the server as the editor captures it (`image.capture`), at
this client's cell size in device pixels, and placed
(`placeProgramImage`) over the blank virtual lines the editor adds for
it: `app/js/view.js` draws it over the rows where the editor places it.
`getConfig` is the editor's configuration for the
workspace with this client's session over it (`config.get`; `setSetting`
is `config.set`, a declared settings field `config.declare`, and
`getPluginConfig` reads the plugin's settings from the same), and `getKeybindingLabel` the editor's labels
(`keymap.get`'s `labels`, and a mode's from `keys.parse`). The editor's
own marks of unsaved changes (a gutter bar and a scrollbar mark on each
line that differs from the saved file) are drawn here too
(`app/js/unsaved.js`, from the server's `doc.unsaved`). Its keys and settings are the editor's: the keymap as the editor
resolves it (`keymap.get`), each action run as the client's command
(`app/js/keymap.js` maps them; an action that is not one of the editor's
own is a plugin's, as the editor reads it, and runs the command of the
plugin that registered a handler of that name with `registerCommand`; a
key whose action the client has no
command for does nothing, and the client's own commands keep their keys
only where the editor binds none), and the settings in the editor's config
(`settings.get`, written by `config.save`, `app/js/settings.js`), the browser keeping
only what the editor has no equivalent of. See `docs/internal/web-client-plan.md` for how each editor feature is ported.

## The terminal editor as a client

`fresh --workspace-server 'http://127.0.0.1:8137/?token=…' [DIR]` (the address the server printed) runs the terminal editor
as another thick client of this server, next to any browsers: it opens DIR
(default: the current directory, a path on the server's machine) as a
workspace and keeps everything of its own — buffers, undo, layout, keymaps,
plugins, its language-server client — while the workspace is the server's
(`crates/fresh-editor/src/workspace_server/editor_client.rs`):

- files through the workspace's own filesystem on the server: each call
  of the editor's `FileSystem` is an `fs.call`
  (`workspace_server/editor_fs.rs`), so a restricted workspace still gives
  it its files;
- one-shot processes run by the server on the workspace's host
  (`proc.run`; `proc.pipe` for output as bytes), refused while the
  workspace is restricted;
- language servers as processes the server pipes to it (`proc.pipe`);
- terminals as the server's (`term.*`), drawn by the editor's emulator;
- every file buffer a replica of the server's document
  (`crates/fresh-editor/src/app/shared_docs.rs`): the buffer records its
  changes, sends them as `doc.edit`, applies other clients' `doc.ops` as
  edits (cursors, markers and undo follow them), and saves, reverts and
  closes through the server. Huge files are not shared.

`fresh` itself is the same client of the server it runs in its own
process: its documents, terminals, disk checks and recovery writes are
the same requests, sent through the same `protocol::Client` (in process,
not over HTTP), so a window of `fresh` and an editor attached from
elsewhere behave alike. The two differ only where a process boundary
does not let one thing be shared: the editor in `fresh`'s process uses
the server's language servers, and one attached over HTTP gets its files
from the agent and runs its own (see `docs/internal/web-client-plan.md`,
"Review: open findings").

The message types and the client are `crates/fresh-editor/src/workspace_server/protocol`.

## Protocol

Every request carries the server's token: a page as its cookie
(`fresh_token`, set when the printed address is opened), a program as
`Authorization: Bearer TOKEN`. One without it is answered 403, as is one
the page's own origin did not send. `POST /api` with a JSON object `{op, client, ...}` answers `{"ok": ...}` or
`{"error": {"code", "message"}}`: `code` is stable and meant for programs,
`message` is for people. The client sends its operations that change
documents, files or the configuration one at a time, each after the
previous one is answered, so the server applies them in the order they were
made; reads, searches and language-server requests are not held back. Which
they are is declared with each operation (`ordered` in `msg.rs`'s `requests!` table), and `hello` gives the list
(`ordered`). `hello` registers a client and returns its id; the
client then opens `GET /events?client=ID`, a Server-Sent Events stream of
JSON events, each numbered (its SSE `id`). A client that opens it with
`resume=true` (the web client, whose `EventSource` reconnects) can open it
again for 30 seconds after it drops (a network blip, a laptop's sleep):
the browser reconnects with the last event it got (`Last-Event-ID`), and
the stream goes on from there, what the page missed sent first (of the
last events, up to 1024 of them and 1 MiB). A reconnection that finds the
stream before still held (the server has not yet seen its connection go)
ends that one and takes its place. A client whose stream stays closed past
that, that missed more, or that did not ask to resume is forgotten: its
documents are closed, its watches removed and its processes killed. A page
that is going (closed, reloaded) says so (`POST /bye?client=ID`), and is
forgotten at once.

A workspace's id is its durable identity (`ws-<nanos hex>-<seq hex>`, the
editor's `WindowId`): the same id names the editor's window on it. The
server keeps no record of which workspace a client looks at. `hello`
registers a client and answers `{client, ordered, workspaces, folders}`:
`workspaces` is every workspace (`{id, name, root, host, status}`). Every
operation about a workspace names it (`workspace`, its id); one naming
none is refused with `bad_request`, one naming a workspace the server does
not have with `not_found`, and an asleep one is started. A client works in
every workspace its requests name: it hears their events, each tagged with
its workspace's id (`workspace`), and holds the workspace started until
the client goes (its event stream ends) or the workspace is closed. One an
editor window took up goes back to sleep when its last window goes, unless
a client works in it or it was opened (`workspace.open`) or started for its
agents. `workspace.hello` is what a client
working in the named workspace starts from (`{id, name, root, host,
trusted, terminals, lsp, servers, published}`).

The page names the workspace in each request about one (`rpcIn`,
`attemptIn` in `app/js/rpc.js`), from what the request is about, taken as
the operation starts: a document's, a terminal's or a split's own window,
the explorer tree's, the window a plugin's call or a command was made in
(a plugin's file, process and language-server calls, its baselines and
composites, its explorer decorations). It never takes the window shown
once an answer came: that may be another by then, and the request is
still the first's (its edit, its save, its terminal), and a step of the
page's own that comes after (a prompt, a status message, a tab opened,
focus) is skipped once its window is no longer shown. A request about no
workspace names none (`rpc`, `attempt`: `hello`, `workspace.list`,
`workspace.open`, `window.mint`, the global and plugin state, …; the
operations whose `workspace` is their target, `workspace.close` and
`workspace.signal`, name it as an argument). Nothing stamps the
workspace shown on a request: one that should have named a workspace and
did not is refused (`bad_request`), not done in whichever is shown. The
configuration's operations (`settings.*`, `keymap.*`, `config.*`,
`theme.*`, `skin.list`, `plugins.list`) name the window they are for, as
the editor's configuration is its active window's: its folder's project
layer, and the user's own on its host; without one they read the
server's own folder's, which only the page's first `plugins.list` (for
the home folder, before any workspace is open) asks for.

Operations:

- `hello`, `workspace.hello`, `workspace.trust`, `workspace.seen` (the
  user has seen what needed attention, and the work its terminals did)
- `detection.load` (`{url}`, optional): read the rules that tell a
  terminal waits on the user again — the data folder's
  `orchestrator/detection-rules.json` (`{version, blocked: [regex…],
  idleAfterMs, workMinMs, recentLines}`), else the built-ins — and, with
  `url`, download the published set and take it (and keep it in the file)
  when its version is newer. Answers `{version, source, rules,
  idle_after_ms, work_min_ms, recent_lines, problem, messages: [{level,
  text}]}`; a download's answer comes later, to every client, as the
  `detection.rules` event. One set for the process: every client shows the
  server's reading.
- `window.mint` (`{}`): a new window's id (`{id}`), minted as the editor
  mints one (`WindowId::generate`), for a window prepared before its
  workspace is opened; `workspace.open` naming it (`id`) opens the
  workspace under it.
- `workspace.open` (`{root, host, trusted, agent, worktree, name, folder, id}`; `host`
  is `{kind: "local"}`, `{kind: "ssh", target, identity, options}` (an
  identity file and more `ssh` arguments, both optional), `{kind: "container", id}`
  or `{kind: "agent"}`; `~` is the home folder on that host; a folder
  already open on the same host answers that workspace as it is; `agent`, a
  command, starts an agent session in it, which needs `trusted`;
  `agent_resume` takes it up again after a restart;
  `worktree: {branch, base}` makes a new git worktree of the folder's
  repository and opens that, also `trusted` only; `name` and `folder` place
  it in the dock; `id`, from `window.mint`, is the id a newly opened
  workspace takes (refused when another workspace has it); answers
  `{workspace, agent}`), `workspace.close`
  (`{workspace, discard, remove_worktree}`: stops its terminals, processes
  and language servers; refused with `unsaved` while it holds unsaved
  documents, unless `discard`; `remove_worktree` deletes its worktree, the
  branch stays; a workspace that could not be opened again is dismissed),
  `workspace.list` (`{workspaces, folders}`, as `hello` answers them),
  `workspace.signal` (`{workspace, signal}`: a POSIX signal, `INT`,
  `TERM`, … to every terminal's process group in it, as the editor's
  `signalWindow`; answers `{signalled}`), `workspace.forget` (`{root}`:
  the registry's entry for a folder, as the editor's `deleteWorkspace`),
  `workspace.set`
  (`{workspace, name, folder, pinned}`), `folder.create` / `folder.rename`
  / `folder.delete` (the dock's folders, `A/B` nested; a renamed folder's
  subfolders and workspaces follow, a deleted one's move up). Machines
  are the orchestrator plugin's own (`orchestrator/machines.ts`), as in
  the terminal editor
- `fs.list`, `fs.stat`, `fs.read`, `fs.read_bytes` (`{path}`: the
  file's bytes as they are, base64, `{data64}`; up to 16 MiB), `fs.write`, `fs.find` (`{query}`:
  the editor's project listing, matched by its fuzzy matcher), `fs.sub_repos`
  (`{root, max_depth}`: the git repositories under `root`, found as the
  editor finds them), `fs.create`,
  `fs.rename` (never over an existing name; with `ignore_existing`, as a
  language server's edit may ask, nothing is done then: both answer
  `{made}`), `fs.delete`, `fs.copy`, `fs.watch` (a path's size and
  mtime, looked at every half second: `fs.changed` when they move; the
  terminal editor's file explorer follows its open folders, their
  `.gitignore`s and the repositories' `.git/index` this way), `fs.unwatch`
- `fs.call` (`{call: {method, …}}`): a call of the editor's `FileSystem`
  (`protocol/fs.rs`: `read_file`, `read_range`, `write_patched`,
  `metadata`, `read_dir`, `walk`, `search_file`, `sudo_write`, …, each
  with its arguments), made by the workspace's own filesystem; answers
  `{"Ok": {kind, value}}` or `{"Err": {io: {kind, message}}}` (the
  `io::ErrorKind` kept). Files opened for reading or writing and walks
  stay open on the server as a handle (`write`, `sync_all`, `read`,
  `seek`, `walk_next`, `close`), let go when the client goes. Every call
  is served in a restricted workspace but `sudo_write`, which runs `sudo`
  (`untrusted`, as `proc.*`)
- `doc.new` (an untitled document), `doc.open` (`{path}`, or `{untitled:
  N}` to join an untitled document the server keeps), `doc.close`
  (`discard` to give up unsaved edits; answers `{dropped, others}`), `doc.info`,
  `doc.window` (`{around, before, after, bytes}`: lines around a byte, at
  most `bytes` on either side; a window of a huge line starts or ends inside
  it, on a character boundary, and says so with `head_cut` / `tail_cut`),
  `doc.text`, `doc.line_start`, `doc.edit`, `doc.unsaved`. A document's
  text travels as its bytes exactly (`Text`, in a window, in `doc.text`
  and in an insertion, sent or logged): an array of its UTF-8 runs
  (strings) and of the bytes that are part of no character (numbers),
  which the page holds as the lone surrogates U+DC80..U+DCFF, counts as
  one byte each and draws `<XX>`, as the terminal editor does (a binary
  file's window is a byte at a time past ASCII). Then
  `doc.unsaved`
  (`{version, ranges}`: where the document differs from its saved text,
  the editor's own diff, at that log version),
  `doc.save` (`force` to overwrite an external change; an untitled
  document has no file to save to: `bad_request`), `doc.save_as` (`{doc,
  path, overwrite}`: write it to `path` and bind it there; `exists` when a
  file is there and `overwrite` is not set, or another document is open on
  it), `doc.reload`
  (`encoding` to read the file in that one), `doc.formats` (the languages,
  encodings and line endings a document can be set to), `doc.set` (a
  document's `language`, or the `line_ending` and `encoding` its next save
  writes)
- `term.open` (`{cols, rows, name, command, resume, workspace}`: the login
  shell, or `command` in it — an agent session — and `resume`, the command
  that takes it up again when the server restarts; in the named
  workspace, which need not be the one in front (the orchestrator starts
  one in a window not in front); or `argv`, run as it
  is rather than in the shell, in `cwd` (default: the workspace's root)
  with `env` (`[[name, value]]`) set after `env_remove` is unset, as the
  terminal editor opens one; answers `{term, colors}`, the colours it is
  drawn in), `term.input` (`{term, data}` as text, or `data64` as base64
  bytes; the client typing is the one in use), `term.resize` (`{term, cols,
  rows, px_width, px_height}`: in pixels where the client knows them, which
  a program laying out images is told), `term.attach` (the replay, and
  `{name, command, agent, title, state, colors}`), `term.colors`
  (`{foreground, background, ansi}`: the client's theme's colours for
  terminals, `ansi` its 16 ANSI ones — left out, the standard ones — which
  are the workspace's while it is the client in use), `term.focus`
  (this client is the one in use: its page or window took the focus).
  Each terminal is drawn in the workspace's colours, with any its program
  set itself (OSC 4/10/11) over them; when they change, its clients get a
  `term.colors` event with `{term, colors: {foreground, background,
  palette}}` (the 256 indexed colours) and every client draws those. The
  server's own screen of each terminal answers the program's queries —
  cursor position, device attributes, OSC 4/10/11/12 colours, mode 2031
  colour-scheme changes — so clients send no answers of their own),
  `term.close`, `term.processes` (`{term}`: `{process, pid, foreground,
  tty, master_fd}`, the server's own process id and the terminal's child,
  foreground process group, tty and PTY descriptor, which only a client
  in the server's process can use)
- what the terminal editor asks of its documents beyond the above:
  `doc.changes` (`{doc}`: `{version, chunks}`, a large document's unsaved
  changes as `{offset, original_len, content}` over its file, for a client
  that reads the file itself), `doc.begin_external_save` (`{doc, path,
  size}`: a save the client writes itself, with sudo, is about to start;
  answers `{journaled}`), `doc.abandon_external_save` (`{doc, journaled}`:
  it failed), `doc.torn_write`; `disk.pace` (from now on, while the
  client is connected, the server looks at the documents' files for
  changes only when asked) and `disk.check` (look now); `recovery.write`
  (`{window}`: write the documents' unsaved text to recovery now, that of
  those the client holds as editor window `window`'s work, or without it
  the server's workspace's; the server's own clock stops while the client
  is connected)
- `proc.run` (`{program, args, cwd, stdout_to, host}`: answers `{proc}`;
  `proc.exit` says how it ended; with `host`, it runs on the server's own
  computer whatever host the workspace is on, as the editor's
  `spawnHostProcess` does, under the host's Workspace Trust), `proc.kill` (`{proc}`: the process and its process
  group are stopped on the host; answers `{killed}`, whether it was
  running; a piped process too), `proc.pipe` (`{program, args, cwd,
  env}`: a process whose standard streams are piped to the client —
  `proc.data` events `{proc, stream: "out"|"err", data}` (base64), then
  `proc.exit` `{proc, code}`; answers `{proc}`), `proc.write` (`{proc,
  data}`, base64, to its input) and `proc.close_stdin` (`{proc}`)
- `image.capture` (`{program, args, cwd, cols, rows, cell: [w, h]}`: a
  plugin's `captureProgramImage`; the program runs on the server's own
  computer, as `proc.run` with `host`, in a terminal of `cols` × `rows`
  no pane shows, under `editor.external_image_programs`,
  `terminal.graphics` and the host's Workspace Trust; what it drew with
  the kitty graphics protocol answers `{cols, rows, width, height,
  png64}`, one PNG of the cells it took at `cell` pixels each)
- `image.load` (`{path, cols, rows, cell: [w, h]}`: a plugin's
  `loadImageFile`; a PNG file on the server's own computer, at most
  `cols` × `rows` cells of `cell` pixels, under `terminal.graphics`;
  answers as `image.capture` does)
- `lsp.call` (any request about a document: `{doc, method, params,
  pos}`; or about the workspace, such as `workspace/symbol`: `{language,
  method, params}`, to that language's running server), `lsp.status` (`{language:
  state}`, each an `LspState`: `{kind: "running", offers}` — `offers`, the
  methods its capabilities say it answers —, `{kind: "stopped"}` or
  `{kind: "failed", why}`), `lsp.restart` (`{language}`: the server starts again and is
  handed the language's open documents), `lsp.stop` (`{language}`: it
  stays stopped — no file starts it — until restarted; its documents'
  diagnostics are cleared)
- `theme.list`, `theme.get` (the editor's built-in themes and the skins'
  themes, resolved)
- `keymap.get`: the editor's keymap as its configuration for the named
  workspace resolves it — the active keymap (`default`, `emacs`, …) with
  the user's own keybindings over it — as `{keymap, bindings: [{keys,
  action, args}]}`: every key or chord that does something in a buffer, in
  the editor's compact syntax (`C-x C-s`, `M-S-<`, `f12`), single keys
  first and fewer modifiers first (`src/workspace_server/host/settings.rs`)
- `settings.get`: the editor settings a client has an equivalent of, by
  name (`keymap`, `theme`, `auto_save`, `rulers`, …), and the keymaps
  with each one's dot path in the configuration (`{settings, paths,
  keymaps}`); a client writes one with `config.save` (`{path, value}`, the
  editor's `saveSetting`); every client then hears `settings.changed`
- `settings.pages` (`{layer}`: `"user"`, the default, or `"project"`): the
  editor's Settings as its settings screen builds them
  (`src/view/settings`, driven by `host/settings_ui.rs`): pages of items,
  each with its control as the screen holds it (`{kind: "toggle" |
  "number" | "dropdown" | "text" | "text_list" | "dual_list" | "map" |
  "object_array" | "json" | "complex", …}`), where its value comes from
  and whether the layer sets it. A map whose values are plain (a toggle,
  a number, a choice, text) carries them as controls (`inline: {values,
  blank}`), edited in its rows and handed back with its keys; the server
  reads the values from them. `settings.entry` (`{path, control,
  levels}`): a map's entry or an array's item as the screen's entry editor
  builds it (its fields as items), `levels` being the entry editors open
  one over another (`{field, entry, items}`: the field of the one below
  holding the entry, `""` for the setting's own; its index, none: a new
  one; the fields as edited), so a map or array inside an entry opens its
  own; `settings.entry_save` (`{path, control, levels, delete}`): the top
  one saved or removed as that editor does, answering the setting's control
  and the changes it makes, or, over another, its field's control there.
  `settings.save` (`{layer, edits, changes, deletions}`): the edits
  written to the layer as the screen's save writes them; every client
  hears `settings.changed`. The browser's Settings page
  (`app/plugins/settings.js`) draws these
- `i18n.strings` (`{prefix}`): the editor's own words under `prefix`
  (`"lsp."`) in its locale, each it lacks in English, as its `t!` finds
  them: `{strings: {key: text}}`
- `language.of_name` (`{name}`): the language of a virtual buffer named
  `name`, as the editor detects it when it makes one: the language of the
  file the name stands for (`*abc1234:src/a.rs*`, a file at a commit:
  Rust), `{language, syntax}` (null: none)
- `keys.parse` (`{keys}`): keys in any spelling the editor reads
  (`Return`, `asterisk`: a plugin's mode bindings), each as `keymap.get`
  writes keys (`{keys}`, null for one it cannot read)
- `plugins.list` (`{file_launch}`: the page opened naming a file): the
  editor's plugins, for a client that runs them itself (`{plugins: [{name,
  js, strings}], errors, data_dir, home_dir, dock_open}`; `dock_open`:
  whether the dock opens at this launch, as the editor decides it from
  the plugins' manifests and the dock's state it remembers,
  `src/app/chrome/dock.rs`): every one the editor loads
  (the bundled ones, the user's, the packages'), enabled and ordered as its
  configuration for the named workspace has them, compiled to one script
  by the editor's own compiler, with its strings (`editor.t`'s templates)
  in the editor's locale (`src/workspace_server/host/plugins.rs`)
- `plugin.read_dir` (`{path}`): a folder's entries as the editor's plugin
  API reads them (`editor.readDir`, through the editor's own
  `PluginFilesystem`): `{entries: [{name, is_file, is_dir}]}`, none when
  it cannot be read
- `window_state.get`: the plugins' window state for the named workspace
  (`editor.getWindowState`), `{state: {plugin: {key: value}}}`, and
  `window_state.set` (`{plugin, key, value}`; null deletes; for the named
  workspace, the editor's window on it): kept in the workspace's file as
  `session_plugin_state`, where
  the editor's windows
  keep theirs, set by the editor's own setter
  (`registry::set_plugin_state`); a server that keeps no workspaces, or a
  workspace not kept, refuses them
- `view_state.get` (`{doc}`): the view state kept for a document — its
  cursors, scroll and folds, the editor's `SerializedFileState` — as the
  editor keeps it: a file's per file (`file_states/` in its data folder,
  its `PersistedFileWorkspace`, which the terminal editor reads when it
  opens the file); an untitled document's as the editor keeps an unnamed
  buffer's for hot exit, by its unsaved text's recovery entry
  (`__unnamed__<id>`, in the same store), so it comes back with the text
  after a restart and goes with the entry. `{state}` (null: none kept):
  its positions within the text, and each fold resolved against the text
  as the editor resolves a restored fold (moved with its header line's
  text, or dropped); `view_state.set` (`{doc, state}`): kept there, each
  fold's header text taken from the document
  (`src/workspace_server/host/view_state.rs`). The client reads a
  document's as it opens and puts it on its first view (a second view of
  it starts at the top, as a new split's does in the terminal editor), and
  writes a view's a moment after it changes (`app/js/view_state.js`)
- `global_state.get`: the plugins' global state (`editor.getGlobalState`),
  `{state: {plugin: {key: value}}}`, read from the editor's data folder as
  it is now, and `global_state.set` (`{plugin, key, value}`; null
  deletes): written there by the editor's own writer
  (`plugin_global_state::write_plugin_state_keys`), one file a plugin,
  shared with every editor on the machine
- `plugin_state.get`: the plugins' namespaced state (`editor.stateGet`,
  `stateKeys`), `{state: {namespace: {key: value}}}`, read from the
  editor's data folder by its own store (`OwnedStore`), and
  `plugin_state.set` (`{namespace, key, value}`; null clears): written
  by that store (`stateSet`, `stateDelete`), answering `{ok}` (the
  editor's `false`: a name it refuses, or a failed write). The page reads
  it as its plugins load and answers them at once, writing through
- `chrome.dock_open` (`{open}`): the dock's state the editor remembers
  for its next launch (open or closed), sent as the dock opens or closes.
- `env.get` (`{name}`): an environment variable of the server's, where
  its programs run (`editor.getEnv`), `{value}` (null: unset).
  `plugins.list` also gives the home folder (`home_dir`,
  `editor.getHomeDir`), and `workspace.hello` its host as the editor's
  window names it (`authority_label`, `editor.getAuthorityLabel`)
- `plugin.create_dir` (`{path}`) and `plugin.replace_file` (`{path,
  text}`): the editor's `createDir` (the folder and those above it) and
  `replaceFile` (written atomically, replacing the file), through the
  editor's own `PluginFilesystem` on the workspace's filesystem:
  `{ok}`; a replaced file is announced as changed
- `config.get`: the editor's whole configuration as it resolves it for the
  named workspace, with the client's session laid over it as the editor
  lays its own (`lay_session_settings`: its plugins' `setSetting`s, then
  the defaults of the settings fields they declared): `{config}`, the
  plugin API's `getConfig()`, its `plugins.<name>.settings` the plugin's
  `getPluginConfig()`. `keymap.get`, `settings.get` and
  `config.indentation` read the same
- `config.set` (`{path, value}`): a plugin's `setSetting`, for the
  client's session, checked as the editor checks it (refused when it makes
  no configuration); `config.declare` (`{plugin, method,
  field, options, order}`): a settings field a plugin declared
  (`defineConfigX`), read as the editor reads it (fresh-core
  `plugin_schemas::config_field`, which the page also runs through its
  wasm module to answer the call at once), its default laid under the
  plugin's settings when the configuration sets none, and the field on
  the plugin's Settings page. Each
  answers `{config}` as `config.get` now would; the client's plugins read
  that from then on (`src/workspace_server/host/session_config.rs`). A
  client's session goes with it
- `config.indentation` (`{path, language}`, each optional): a buffer's
  indentation as the editor resolves it when it opens one (the file's
  `.editorconfig`, else the language's settings, else the editor's):
  `{tab_size, use_tabs}`, as `listBuffers` reports them
- `config.save` (`{path, value}`): a plugin's `saveSetting`, a setting by
  its dotted path (`plugins.welcome_screen.settings.show_on_startup`) written to the user's config
  file as the editor writes it (`Editor::persist_config_pointer`); a path
  that names no setting is refused. A session's value there (`config.set`)
  is superseded, every client's, as a save supersedes the editor's. Every
  client hears `settings.changed`
- `release.notes` (`{}`): the latest release's notes, as the editor's
  `releaseNotes()` gives them (`{notes}`: `{version, markdown}`, or null)
- `help.manual` (`{}`): the editor's manual as its Help shows it
  (`{name, text, styles}`: the buffer's name, `*Fresh Manual*`; the text
  with its ANSI escape codes hidden, as the editor's renderer hides them;
  and the styles they give byte ranges of it, `{start, end, fg, bg, bold,
  italic, underline, reverse, strike}`, colours as a plugin's overlay
  writes them)
- `baseline.register` (`{path, kind, git_ref}`: the file at a git ref,
  `kind` `gitRef`, in the git index, `gitIndex`, or on disk, `disk`; a
  trusted workspace's; answers `{baseline}`), `baseline.refresh`,
  `baseline.release` (`{baseline}`), `baseline.pair` (`{old, new}`: the
  editor's line diff of two, `DiffBaselineResult`): diff baselines a
  client holds on the server, as the editor's plugins ask for them
  (`registerDiffBaseline` …); loading and diffing are the editor's own
  (`src/services/diff_baseline.rs`), and go when the client does;
  `baseline.diff` (`{baseline, doc}`: the document's text as it is now
  diffed against the baseline, `revision` its version:
  `diffAgainstBaseline`) and `baseline.lines` (`{baseline, ranges}`, each
  range `[start, count]`: answers `{lines}`, `getBaselineLines`)
- `composite.create` (`{options, sources}`: `createCompositeBuffer`'s
  options, and each source in order, `{doc}` a document of the workspace
  or `{text}` a buffer of the client's own; answers `{composite}`),
  `composite.view` (`{composite, split, width, height, act}`: the
  composite as the client's split `split` shows it, at that size, its
  header row included, after `act`, none or one of `{kind: "key", key}`,
  `{kind: "action", action}`, `{kind: "click", x, row}`, `{kind:
  "scroll", delta}`, `{kind: "line", pane, line}`), `composite.source`
  (`{composite, pane, text}`: a pane's buffer of the client's own
  changed), `composite.align` (`{composite, hunks}`:
  `updateCompositeAlignment`), `composite.close` (`{composite}`): a
  composite buffer laid out by the editor's own composite code
  (`src/app/composite_nav.rs`: the alignment, the cursor and every move
  of it), a key resolved by its pane and scroll keys and then the
  keymap's composite context. Its panes read their sources whenever a
  frame is made, as the editor's composite reads its source buffers: a
  document as it is then, edits and all. Each split has a view of its
  own (scroll, cursor, focused pane), as the editor keeps one per split.
  A view answers the frame (`rows`, `scroll_row`, the cursor, `panes`
  with their labels and widths, `visible`: each row's kind, each pane's
  line, and its cells as the editor's composite renderer lays them out,
  `view/composite_view.rs` `pane_row`: tabs expanded, each character its
  display width, its changed, selected and cursor cells, and the
  selection) and what the act did (`consumed`, `copied`, `action`: a key
  bound to an action a composite does not do, for the client to run;
  `no_hunk`). A client's composites go when it does
- `diff.gutter` (`{text}`): a diff stream's line numbers from its hunk
  headers, drawn as the editor draws them (`setBufferDiffGutter`):
  `{numbers, width}`
- `scratch.create` (`{label}`: answers `{token, path}`),
  `scratch.discard` (`{token}`: answers `{discarded}`): a plugin's
  staging directories (`scratchCreate` …), made and removed by the
  editor's own store in its configuration folder; a token is its
  client's, and its directories go when it does
- `skin.list` (every skin's header), `host.stats` (the host's load, for skin
  readouts); `GET /skins/<id>/<path>` serves a built-in skin's files,
  `GET /workspaces/<ws>/skins/<id>/<path>` any skin's as that workspace
  sees it (a user skin is read from its host)

Error codes (`src/workspace_server/host/error.rs`):

| Code | Meaning |
|---|---|
| `bad_request` | A missing or mistyped argument, or one out of range |
| `unknown_op` | No such operation |
| `unknown_client` | The client has no live event stream (no `hello`, or the stream ended) |
| `untrusted` | The workspace is restricted; trust it to run processes, terminals and language servers |
| `not_found` | No such file, folder, document or terminal |
| `exists` | The target name is taken, by a file or by an open document |
| `changed_on_disk` | `doc.save`: the file changed since it was loaded or last saved; `force` overwrites it |
| `in_use` | `fs.rename`/`fs.delete` of a huge file open as a document (it is read from disk as it is viewed) |
| `resync` | `doc.edit`: the base version is older than the kept log; reopen the document |
| `unsaved` | `workspace.close`: the workspace holds unsaved documents and keeps no recovery to leave them in (with recovery they stay there, as the editor keeps a closed window's); `discard` closes it anyway |
| `binary` | `doc.open`: a binary file |
| `too_large` | A whole read over the cap (`fs.read`, `doc.text`) |
| `no_language_server` | No running language server for the document's language |
| `language_server` | The language server answered with an error, or not in time |
| `permission_denied` | The host refused the file operation |
| `io` | Any other I/O error on the host |
| `failed` | Anything else |

A document's info (`doc.open`, `doc.new`, events) is `{doc, path,
untitled, len, version, lines, large, modified, language, encoding,
line_ending, readonly, binary, copy_of}`; `path` is null and `untitled` the
number for an untitled document, and `copy_of` names the file an untitled
document is an unsaved copy of (restored after that file changed on disk).
`doc.unshown` (`{window, everyones}`) lists the documents holding unsaved
text no client shows (`{docs: [{doc, path, untitled, copy_of}]}`): editor
window `window`'s, or without it the server's workspace's; `everyones`:
other saved workspaces' on the folder too, which stay theirs until they are
edited. The client opens them in tabs when
it starts. `doc.recover` (`{docs}`, documents clients hold) brings
back the unsaved text kept for their files that nobody held when they were
opened (another editor had the file open, and let it go): into each as an
edit from the server (`doc.ops`, client 0), or beside it as an untitled
copy when it holds unsaved text of its own or its file changed on disk
since; it answers the documents the text went to, and any other unsaved
copy of those files no client shows, as `doc.unshown` lists them. The client
asks it of each file it opens, and shows the copies in tabs beside it.
`doc.unnamed` lists the unsaved text of unnamed buffers and untitled
documents that nobody holds, any workspace's (`{kept: [{id, text, place}]}`:
`text` its start, null when it can't be read; `place` the file it is a copy
of, or the folder it was edited in), and `doc.recover_unnamed` (`{id}`)
brings one back as an untitled document of this workspace, answered as
`doc.unshown` lists it: the command Recover Unsaved Buffer.

Events: `doc.ops`, `doc.saved`, `doc.renamed` (`{doc, from, info}`; `from`
is null for an untitled document saved as a file),
`doc.deleted` (`{doc, info}`), `doc.changed_on_disk` (`{doc, info}`),
`doc.reloaded` (`{doc, lost, info}`), `doc.info` (`{doc, info}`, after `doc.set`), `doc.indexing`, `doc.indexed`,
`lsp.diagnostics` (`{doc, uri, version, items}`: `uri` is the one the
language server names the document by), `lsp.published` (`{uri, items}`:
every server's diagnostics of a file now, open or not, in the servers'
terms; `workspace.hello` carries them all, as `published`), `term.data`, `term.size`, `term.exit`, `proc.exit`,
`fs.changed`, `workspace.trusted` (with the available language servers),
`lsp.status` (`{status}`, after a server was restarted or stopped, or said
what it offers; `workspace.hello` carries it too, as `servers`),
`lsp.edited` (`{label, changes, opened}`: a language server edited files;
`opened`, those opened for it, which the client shows in tabs),
`lsp.refresh` (`{language, what}`: ask that language's server for `what`,
`inlayHint`, `semanticTokens` or `codeLens`, of its documents again) —
to the clients working in the workspace they concern, tagged with its id
(`workspace`); and to every client,
`workspace.added` (`{workspace}`), `workspace.removed` (`{workspace: id}`),
`workspace.changed` (`{workspace}`: its name, folder, pin, or a retry),
`orchestrator.folders` (`{folders}`), `workspace.status` (`{workspace:
id, status}`, when it changes) and `detection.rules` (what
`detection.load` answers, once its download is over). A workspace entry: `{id, name, label,
root, host, remote, folder, pinned, created, worktree, status, error}` —
`label` the user's name, `remote` (`{kind, detail, connected}`, null on
this machine) as the editor's `listWindows` names one on another machine, `error` (and no `status`) for one that could not be
opened again.

A workspace's `status`: `trusted`; `docs` and `modified` (open and unsaved
documents); `terminals` (each `{id, name, command, agent, title, state,
bells, question, lines, output_at, osc, worked}`; `title` the program in
the foreground and the title it set, as a terminal tab reads; `state` is
`working`, `waiting`, `done`, `idle`, `unknown` or `exited`, read by the
server's rules (`detection.load`) from when output came, shell
integration's marks (`osc`: a command runs, or ended) and the screen the
server keeps of it: `question` (`{line, rule, index}`) the line on it that
asks the user, `lines` its last lines once quiet, `output_at` when it last
printed (epoch ms), `worked` work nobody has seen); `agent` (`{state,
terminal}`: the state its agent terminals, or all of them when none runs
an agent, decide — the first of waiting, working, done, idle, unknown,
exited that one is in — and that terminal's id; `idle` and none with no
terminal); `procs`; `errors` and `warnings` (from the language servers'
latest reports for its open documents); `branch` (read from `.git/HEAD`
through its filesystem); `viewers` (clients working in it); `worked` (when
the user last typed into its files or terminals); and `attention`, why it
needs the user — a terminal rang the bell, or an agent session turned
waiting, done or exited — until a client working in it sends
`workspace.seen` (which also sees its terminals' finished work).

## Orchestrator

One server, many workspaces — the editor's Orchestrator. Each workspace is
a folder on a host (this machine, an SSH host, a container, the local
agent) with its own trust, files, terminals, agents and language servers.
A browser tab shows one at a time, named by its id in the address
(`?ws=<id>`, kept on the one shown with `history.replaceState`; the
server's first when it names none the server has). Switching is in place:
the page is not loaded again. Each workspace the page has shown is a
window of its own (`app/js/editor_window.js`, held by its id), made the
first time it is shown and kept until its workspace closes or the page
goes: its buffers, documents, splits, terminals, Go Back history, layout
memory, its sidebar shown or hidden (remembered with its layout) and its
explorer tree, open or closed in it, as each of the editor's windows has
its own file explorer. The editor's settings, keymap,
configuration, module and plugins are the page's, shared by every window.
A window not shown still hears its workspace's events (a terminal another
client opens there, a file a language server edits) and keeps them; only
the one shown draws, and the plugins hear only its buffers' events. A
switch saves nothing: an unsaved edit stays unsaved in its window. Two
tabs can show two workspaces side by side. A window goes when its
workspace closes (the one shown once the page has switched away from it):
the plugins hear each of its buffers closed (`buffer_closed`, with the
window's id), then the window (`window_closed`), as the editor tells of
a window it closes; what the server held for it (its documents, diff
baselines) went with the workspace.

The dock, New Workspace, Run Agent, Import Sessions, the machines and
repositories, attention and Jump to Attention are the editor's own
orchestrator plugin (`plugins/orchestrator.ts`), run in the page as the
editor runs it (`app/js/editor_plugins.js`); the page draws its panels
with the widget runtime (`app/js/widget_runtime.js`). What the plugin sees as the
editor's windows are the server's workspaces:

- `listWindows` lists them (a workspace's agent state is the server's,
  `workspace.status`; the plugin reads it from `workspace_server_event`),
  and `window_created` fires as the server adds one, `window_closed`
  once the page lets one go (after its buffers' `buffer_closed`).
- `setActiveWindow` puts one in front: the page shows it once the
  plugins' work in flight is done (awaited calls and `delay`; a timer is
  not work), and the plugins hear `active_window_changed`
  (`{previous_id, active_id}`); `activeWindow` and `listWindows` say so
  from then.
- `createWindowWithTerminal` and `attachRemoteAgent` (SSH) open a
  workspace with its agent (`workspace.open`), in front;
  `createPreparingWindow` is a placeholder the page keeps until one of
  them adopts it: its id is minted by the server (`window.mint`, the
  editor's `WindowId::generate`), and the workspace opened for it takes
  that id (`workspace.open`'s `id`). `createTerminal` opens a terminal in
  the workspace shown (in a tab) or another (`term.open` naming it).
- `closeWindow` closes one (the one shown as any other),
  `signalWindow` signals its terminals (`workspace.signal`),
  `deleteWorkspace` forgets a folder (`workspace.forget`).
- The dock opens at launch as the editor's does (`plugins.list`'s
  `dock_open`), and its state is remembered for the next whenever it
  opens or closes (`chrome.dock_open`). It is the page's, not a
  window's: it stays as it is across a switch. Alt+O (`toggle_dock_focus`) moves the keyboard to
  it and back, or opens it; the workspace's name in the top bar opens it.

**The workspace gallery** (`app/js/gallery.js`) is the page's own view of
every workspace at a glance: a grid of cards, each a miniature of what that
workspace's editor shows, its name, its agent's state (the server's
`workspace.status`, as the dock shows it), its host, branch and unsaved
files. The dock's **Gallery** button opens it (the page offers it to the
plugins as `getPluginApi("workspace-gallery")`; the terminal editor offers
none, so its dock has no such button), and so does **Workspaces: Gallery**
in the palette. A click on a card, or Enter, switches to its workspace as
the dock does (`setActiveWindow`); the arrows move between cards (up and
down to the nearest card in the row above or below, as the grid laid them
out), Escape closes it.

**Alt+Q** (Option+Q on macOS) is a window switcher over it: with Alt held,
the first Q opens the gallery on the workspace after the one shown, each
Q after moves on (Alt+Shift+Q back), round the list, and letting Alt go
switches to the one selected (**Workspaces: Switch to Next** / **to
Previous**; the client's own keys, used where the editor's keymap binds
none). The page hears Alt's release itself (`keyup`, kept from the browser,
which would move to its menu bar); if the page loses the keyboard while Alt
is held (the release goes to another window) the gallery stays open as one
opened by hand. A focused terminal leaves Alt+Q to the switcher, as it
leaves the dock's Alt+O. macOS's Option+Q types "œ": an Alt+letter that
types a character no binding names is that letter's key only where the
client's own keys bind it (`keyBound`), so Option still types its
characters (Option+L's "@" on a German Mac), its dead keys still accent, and
AltGr (Ctrl with Alt) still types. Cmd+Q cannot be had: the browser quits
on it before the page sees it.

A miniature is the window's own drawing, not a picture of the page: its
splits laid out as the editor area lays them out, each the rows its pane
last drew (`Pane.picture`: the row painter's HTML, in the theme's
colours, with its gutter) or its terminal's screen as the emulator holds it
(`Terminals.screen`: each cell's palette or true colour, inverse, bold,
dim, italic and underline, on the terminal's own ground and ink; read again
only once the terminal was written), at the size the splits were laid out
at, scaled down to the card by CSS (`--gallery-scale`). A window showing one
split alone (maximized, or a narrow window's one at a time) is that split
alone. Nothing is laid out or highlighted again for it: a
split's miniature is the strings it already made, written into an element
of the gallery's own only when they change (while it is open: a pane that
draws, or a terminal written, marks it). A window not shown keeps the rows
it was drawn at (a pane taken off the page keeps its size): its terminals
stay live, as they take their output shown or not, while its files show
what they showed when it was left, since only the window shown draws. A
workspace this page has not shown has no window, so nothing drawn: its card
says so.

The page's own part (`app/js/workspaces.js`): the list `hello` gave, kept
up to date from the server's news, the page's title and each workspace's
terminals' states for its window's tabs. (A workspace's work is seen,
`workspace.seen`, as the plugin sees it: when it comes in front.) When the
workspace shown is closed, the page switches in place to the first one
left; with none open, the user's home folder is opened, as at start
(`Workspaces.choose`). Another closed workspace's window goes.

The registry — workspaces with their names, folders, pins, trust,
worktrees, and the dock's folders — is the editor's
(`~/.local/share/fresh/workspace-server/`) and opened again at start, with
the same ids, and the agents that were running in them take up where they
left off (`claude --continue`, `codex resume --last`, …; an imported
session by its id); one that cannot be opened again is listed with why, to
retry or dismiss.

## Themes and colours

Every colour the client draws is a CSS variable; `web/style.css` names no
colour except in `:root`, which holds the dark theme's values. Theme keys
that plugins pass as `fg`/`bg` (`"syntax.keyword"`, `"editor.selection_bg"`,
`"search.match_bg"`, ...) resolve to these variables (`THEME` in
`app/js/highlight.js`), so whatever is drawn follows a theme change without
being drawn again; the terminal (a canvas) copies them when they change.

The themes are the editor's own (`crates/fresh-editor-core/themes`, embedded
in the binary by the core crate): `theme.list` names them and `theme.get`
returns one fully resolved by the editor's loader. `app/plugins/themes.js`
maps a theme's keys onto every variable (`themeVars`), so each theme styles
the whole UI. Which theme paints the page is the skin's (see Skins): the
skin is the web client's one choice of look, so it has no Select Theme…, and
the editor's `theme` setting stays the terminal's (only Classic paints in
it; the client never writes it). `<html>` carries `ground-light` or
`ground-dark` by the theme's background. A plugin sets the variables with
`fresh.setTheme(app, {"--bg": ...})`; a skin overrides them in its
stylesheet.

| Variable | What it colours |
|---|---|
| `--bg`, `--fg` | the page and the editor text |
| `--muted`, `--faint` | secondary text; line numbers |
| `--border`, `--panel` | separators; sidebars, docks, tab and top bars |
| `--accent`, `--on-accent` | focus marks, primary buttons, toggles; text on them |
| `--emphasis`, `--link` | highlighted names (keys, hashes, the brand); links |
| `--status-bg`, `--status-fg` | the status bar |
| `--control-bg`, `--control-fg` | inputs, buttons, selects, badges |
| `--hover-bg` | a row under the pointer |
| `--sel-bg`, `--sel-fg`, `--sel-inactive-bg` | the selected row (focused list, palette, menu); in an unfocused list |
| `--popup-bg`, `--popup-fg`, `--popup-border` | palette, popups, context menus, dialogs |
| `--shadow` | shadows and the dialog backdrop |
| `--terminal-bg`, `--terminal-fg` | the terminal |
| `--terminal-ansi-black` … `-white`, `--terminal-ansi-bright-black` … `-bright-white` | the 16 ANSI colours its programs print; a theme that does not set one leaves the stylesheet's |
| `--caret`, `--selection`, `--current-line`, `--occurrence` | the editor's cursor, selection, current line, occurrences |
| `--selection-fg` | selected text in a buffer; no theme sets it (the text keeps its own colours), a skin may (inverse video) |
| `--whitespace`, `--ruler` | whitespace indicators; rulers (indentation guides are `--fg`, faint) |
| `--bracket-match` | the bracket at the cursor and its match |
| `--bracket-rainbow-1` … `-6` | brackets by nesting depth (rainbow brackets) |
| `--match-bg`, `--match-fg`, `--match-current-bg`, `--match-current-fg` | search matches |
| `--search-scope-bg` | the range a find in selection searches |
| `--code-bg` | inline code |
| `--tour-step-bg`, `--diff-add-bg`, `--diff-remove-bg` | a tour's step line; added and removed lines |
| `--git-added`, `--git-modified`, `--git-deleted` | git marks |
| `--syntax-keyword`, `-string`, `-comment`, `-function`, `-type`, `-variable`, `-constant`, `-number`, `-operator`, `-punctuation` | syntax |
| `--error`, `--warning`, `--info`, `--hint` | diagnostics |

## Skins

A **skin** is the web client's whole look: the frame around the editor,
where the chrome goes and how it looks, its type and density, and the editor
theme that paints the page — designed together. Built in: **Default**
(the page's own layout with hairlines, rounded sheets and soft shadows, in
its own light and dark themes, as the system prefers), **Classic** (the
plain page in the editor theme the config names: the way to use nord,
gruvbox or your own theme in a browser), **Compact** (a dense frame in
Default's colours),
**Winamp Classic** (a brushed-metal player window with LCD content and
green-on-black buffers),
**Bridge** (a starship console, with its own editor theme and font), and
**Slate** (calm neutrals, Inter and one indigo accent, the work in an inset
card, with its own light and dark themes), and **System Manual**
(a 1984 system guide in 1-bit: pinstriped windows, push buttons, stippled
fields and a bitmap font, Unifont). Pick one
with **Select Skin…** in the palette or the skin button at the end of the top
bar (moving through the list tries each on; Escape puts the last one back),
the editor's Select Theme key, Settings' **Web → Skin**, or cycle with
**Ctrl+Alt+T**. The choice is the editor config's `web.skin`,
so it follows you to every browser and to Fresh Desktop (unset: Default); `?skin=default` in the URL
overrides it for the page, to get back from a skin that hides the way.

A skin is a folder of plain web files and runs no code:

```
my-skin/
  skin.css         the skin (required), starting with its header
  furniture.html   decorative markup for a bezel frame (optional)
  theme.json       an editor theme that comes with the skin (optional)
  img/, fonts/     anything the CSS refers to (optional)
```

Built-in skins are `web/skins/NN-<id>/` (embedded with the client; the number
orders the list). Your own go in `~/.config/fresh/web-skins/<id>/` on the
workspace's host — read through the workspace's authority, like any other
file, so over SSH that is the remote home — and appear in the picker on its
next opening. A user skin cannot reuse a built-in id. The server serves a
skin's files at `skins/<id>/`, so the stylesheet's relative `url()`s work.

### The header

```css
/* ==FreshSkin==
@id           neon-night
@name         Neon Night
@description  Dark glass with a magenta accent
@extends      compact
@frame        bezel
@scale        1
@furniture    furniture.html
@editor-theme theme.json
==/FreshSkin== */
```

A theme of your own in the browser is a two-line skin:

```css
/* ==FreshSkin==
@extends      default
@editor-theme nord
==/FreshSkin== */
```

| Key | Meaning |
|---|---|
| `@name` | Shown in the picker (default: the id) |
| `@id` | `a-z`, `0-9`, `-`, up to 48 characters; default: the folder's name without its `NN-` |
| `@description`, `@author` | Shown in the picker |
| `@extends` | Another skin's id: its stylesheet, frame, scale, furniture and theme come first, and this one layers on top |
| `@frame` | `full` (the client fills the window, the default) or `bezel` (the client sits inset in `#device`, with the page's background around it) |
| `@scale` | Density, `0.5`–`1.5`: the chrome's text and the editor's font (the editor's cell is measured again, terminals refit) |
| `@furniture` | An HTML file built inside `#device` |
| `@editor-theme` | A `.json` theme file in the folder (a `theme.json` is found without this line), or an editor theme's key (`nord`, `builtin://nord`) |
| `@editor-theme-light`, `@editor-theme-dark` | A light and a dark theme, as `@editor-theme` names one: the page follows the system's `prefers-color-scheme` between them |

The skin's theme paints the page whenever the skin is on; a skin whose chain
names none (Classic) is painted in the config's `theme`. A skin's own theme
is a theme like the editor's: `skin/<id>` (a pair: `skin/<id>/light`,
`skin/<id>/dark`) in `theme.list`, resolved by the editor's loader (so
`"extends": "builtin://dark"` works). A stylesheet tells the two grounds
apart by `.ground-light` / `.ground-dark` on `<html>`.

### The skinning surface

A skin is CSS against the client's stable structure. `<html>` carries
`skin-<id>` for the skin and every skin it extends, and `frame-full` or
`frame-bezel`: the frame on screen, which is `full` in a window too narrow
for a bezel (720px or less) whatever the skin asks, so a skin's
`.frame-bezel` rules (moving parts into its frame) hold only while the
frame shows. The parts:

| Selector | What it is |
|---|---|
| `#device` | the frame a bezel skin's furniture is built in; `#app` is inset in it by `--shell-pad` and `--bezel-top`/`-side`/`-bot` (set them on `:root.skin-<id>`); `.dv-screen` is a dark well around the client |
| `#app` | the window: `#topbar`, `#main`, `#status`, top to bottom |
| `#topbar` | `.brand`, `#menubar` (the menu bar: `.mtop` titles, `.mtop.open`; a column when a skin lays it out as one, and its menus open beside it), `#ws-name` (the workspace), `.hint`, `#skin-btn` |
| `#main` | `#left-dock` (the orchestrator's dock), `#sidebar` (`#side-panels`: plugin panels, the explorer first), its `.sash`, and `#work` |
| `#work` | `#bar` (a plugin bar), `#center` (`#editor-area`, `.sash`, `#right-dock`), `.sash`, `#dock` (`.dock-tabs`, `.dock-body`) |
| `.sash` | a drag handle between two parts (`.sash.x` moves sideways, `.sash.y` up and down; `.dragging` while dragged): no size in the layout, its grip reaches 3px either side; a split's sash is its dividing line (its border) |
| `#editor-area` | `.split.h` / `.split.v` of `.pane`s with a `.sash` between them; a pane is `.tabs` (`.tab`, `.tab.active`, `.x`) over `.surface`, or over `.term-box` (the terminal's screen) for a terminal's tab (`.pane.terminal`); the focused pane is `.pane.active`; while a tab is dragged, `<html>` has `.tab-dragging` and its landing place is `.tab.drop-before` / `.tab.drop-after` or `.pane.drop-into` |
| `.surface` | a buffer: `.gutter`, `.text` (`.row`, `.row.current`), `.carets`, `.scrollbar` / `.thumb` and `.marks` (`.mark.lane0` the scrollbar markers and gutter marks: git's, unsaved changes, `.lane1` search, `.lane2` diagnostics, `.mark.cursor`) |
| `#status` | `#status-left` (the message), `#status-right > span` (the facts; `.click` when clickable) |
| `#prompt` | the palette and prompts: `.bar` (`.label`, `input`), `.list` (`.item`, `.item.sel`, `.d` its detail), `.hint`; `#prompt.stacked` for a list whose details are sentences (the skin picker): each `.d` under its `.t`, both at the start |
| `#popup`, `.ctxmenu` | hover and other pop-ups; every menu — the menu bar's, their submenus and the context menus: `.menu-item` rows (`.check`, `.label`, `.keys`; `.hi` highlighted, `.sub`, `.disabled`), `hr` separators, `.checks` on a menu with a check column |
| `.panel` | a plugin panel: `.panel-head` (`.t`, `.panel-actions` > `.panel-action` buttons, `.x`), `.panel-body`; placed as `.panel-sidebar`, `.panel-right`, `.panel-bar`, `.panel-dialog` (over a `.backdrop`) |
| `.ui-*` | the client's own controls (the explorer, its dialogs): `.ui-list` / `.ui-list-row` (`.sel`, `.header`; a tree's pinned ancestor rows `.sticky`, the innermost `.last`; while a row is dragged the list is `.dragging` and its landing row (or the list) `.drop-target`), `.ui-tree-row`, `.ui-input`, `.ui-button` (`.primary`), `.ui-toggle` (`.on`), `.ui-select`, `.ui-markdown` |
| `.lost-server` | over the page when its event stream is lost: `.lost-server-box` (its words, a Reload `.ui-button`) |
| `.gallery` | the workspace gallery, a `.float-box` in a `.float-layer`, its `.float-head` a dialog's (its `.float-title` names the count): `.gallery-grid` of `.wboard-card.gallery-card` (`.sel`, `.current`), each a `.gallery-shot` (`.gallery-screen` > `.gallery-split.h` / `.v` > `.gallery-pane` holding the editor's own `.surface` rows or a `.gallery-term`; `.gallery-unseen` for a workspace not opened here) over `.gallery-meta`: `.gallery-line.gallery-title` (`.gallery-name`, `.gallery-state.state-<state>`) and `.gallery-line.gallery-sub` (`.gallery-detail`, `.gallery-here`), each line one size of the chrome's face (`--ui-font-sm`, `--ui-font-xs`); then `.gallery-hint`, what the keys do (hidden in a narrow window) |
| `.float-layer`, `.float-box` | a plugin's floating panel: the layer over the client (`.scrim` behind a dialog), its box (`.modal`, `.popup`; `.frameless` for a full page such as the Workboard) with `.float-head` (`.float-title`, `.float-close`) over `.float-body`; docked in the left column it is `.panel.float-dock` |
| `.w*` | a plugin's panel as the widget runtime draws it, in a floating box, a docked panel or a buffer: `.wpanel` holds `.wrow` / `.wcol`, `.wlabel` (its role: `.title`, `.heading`, `.note`, `.count`, `.key`, `.warning`, `.error`), `.wline`, `.wraw` (rows a plugin lays out in cells), `.wsection` (`legend`), `.wdivider`, `.whints` > `.whint` (`kbd` the key), `.wbutton` (`.primary`, `.danger`, `.bare`), `.wtoggle`, `.wradio` (`.wradio-option.on`), `.wdropdown` (`.wdropdown-value`, `.wdropdown-options` > `.wdropdown-option.sel`), `.wtext` > `.wfield` (`.wcombo`, `.wcompletions` > `.wcompletion.sel`), `.wprose` (markdown: `h1`–`h6`, `.md-code`, `.md-table`, `.md-item` with `.md-mark`), `.wlist` > `.wlist-row` and `.wtree` > `.wtree-row` (`.sel`; `.wtree.cards`; `.wtree-head`, `.wtree-check`, `.wtree-disclosure`, `.wtree-action`), `.wboard` > `.wboard-col` (`.wboard-head`, `.wboard-rule`, `.wboard-body` > `.wboard-card.sel`, `.wboard-empty`; `.wboard.focused`) |

**Colours.** The theme sets its variables (the table above) on `<html>`. A
skin overrides any of them on `body` or on a part — the parts below inherit
from there — and leaves the buffers' ink to the theme by scoping the chrome's:

```css
.skin-neon-night :is(#topbar, #sidebar, #status, .tabs, #prompt, #popup, .ctxmenu, .float-box) {
  --fg: #e6e1f0; --muted: #9a93ad; --panel: #16131f; --accent: #ff2fa0;
}
```

To follow any editor theme, mix from its ground and ink, as Compact does:
`--shell: color-mix(in srgb, var(--bg), var(--fg) 4%)`.

**Type.** On `body`: `--ui-font` (the chrome's face), `--ui-font-size` (and
`--ui-font-sm`, `--ui-font-xs`, derived from it), `--editor-font-size` (the
buffers and terminals; keep `--mono` monospace). A skin's `--ui-font` or
`--mono` starts with `var(--symbols)`, the bundled icon font, which draws
only the Nerd Font glyphs (private-use code points) and leaves every other
character to the faces after it. All follow `@scale` unless
the skin sets them. A plugin's panel (`.wpanel`) sets its own from them:
`--w-font` and `--w-font-size` for its controls, labels and cards (the UI
font), `--w-mono` and `--w-mono-size` for what it lays out in cells or what
is typed (raw rows, lists, trees, fields); a skin can set either pair on
`.wpanel`. A font can come with the skin: an `@font-face` whose
`src` is a file in its folder, as Bridge bundles Antonio. Inline code's size in a
document's drawn text is the skin's too: `--code-size` (default `.88em`).

**Rows.** The client's own lists and trees (`.ui-list`: the explorer,
Settings' pages, the key bindings) are laid out by the page at a fixed
step, `--ui-row-h` (22px): a skin with taller or shorter rows sets it on
`<html>` (`.skin-<id> { --ui-row-h: 28px; }`), not a height on
`.ui-list-row`, so the rows step by what they are drawn at.

**Layout** is plain CSS too: Bridge takes the top bar and the status bar out
of the window's flow (`position: fixed`) into its frame's bars, and Winamp
draws its title bar and foot around the client.

### Furniture and live values

`furniture.html` is decoration built inside `#device`: the client rebuilds it
from `div`, `span`, `i`, `b`, `em`, `strong`, `small` and `p` elements,
keeping only their `class`, `data-bind` / `data-bind-var` and text; anything
else is dropped, and it takes no pointer events. Furniture can show live
values: `<b data-bind="cpu">–</b>` shows one as text,
`<p data-bind-var="--v:mem">` sets it as a custom property for CSS
(`width: calc(var(--v) * 1%)`). The values: `cpu`, `mem` (percent), `memText`,
`load`, `uptime` — the workspace host's, read from its `/proc` through the
authority (`host.stats`; absent on a host without one) — and `buffers`,
`errors`, `warnings`, `time` from the client. They refresh every few
seconds while some furniture shows them.

### Writing one

Copy a built-in skin into `~/.config/fresh/web-skins/`, change `@id` and
`@name`, and pick it. While developing the built-in ones,
`FRESH_WEB_CLIENT=crates/fresh-editor/web-client/app` serves them from the source tree:
re-picking the skin (or reloading) shows a change. Check it with the
explorer, a source file with a selection, a split, the terminal, the
palette, a context menu, a plugin dialog (Keyboard Shortcuts), and a Markdown
file in compose mode, under a dark and a light editor theme.

### The skin reference

A set of static pages, one per part of the client in a known state (the
palette, each menu, Settings, a completion list, the diagnostics panel, a
terminal, the Workboard, and so on), saved from the running client with its
scripts taken out. A bar on each page puts any skin on it as the client
would, reloads the skin's CSS in place, names the part under the pointer
and steps between the pages, so a skin can be written against all of them
without driving the application. Its index lists every part and which skins
style it. Build it once (`cargo build -p fresh-editor --features web`), then
from `web-client/e2e`:

```
SKIN_REF_SKINS=~/my-skin npm run skin-reference
python3 -m http.server -d skin-reference-out
```

`SKIN_REF_SKINS` names your skin folders (`:` between them): the pages link
them, so a saved change shows on the next Reload CSS. `SKIN_REF_SHOTS=1`
also takes a picture of every page in every skin (`shots/<skin>/`), shown on
the index; `SKIN_REF_ONLY=palette-commands,settings` takes only those pages;
`SKIN_REF_OUT` puts the set elsewhere.

The static pages are laid out in Default's measures (where a menu opens,
how far apart a list's rows are, a terminal's size), so they cannot show a
skin's own spacing at the pixel. `SKIN_REF_LIVE=slate,classic` also
takes every scene in the running client with each of those skins picked, at
twice the pixels, into `live/<skin>/<viewport>/`, at the sizes
`SKIN_REF_LIVE_VIEWPORTS` names (default `1280x800,390x844`, a desktop and a
phone).

Each skin is there in each of its looks, as the bar's list names them: a
skin with a light and a dark theme in both (`slate` and `slate:light`, the
system's light or dark emulated), one with a single theme in it, and one
that names none (Classic) under the config theme `high-contrast` and under
`light`. A bare id in `SKIN_REF_LIVE` takes all of its looks (the second
into `live/<skin>-light/`); `slate:light` takes one.

## The page: strings for text rows, the tree for everything else

The page is one tree (`app/tree`, mounted on `#app` by `app/js/chrome.js`).
`index.html` holds only mount points: `#app` and `#device`, where a skin puts
its furniture. Everything around the text comes from the parts' state through
that tree: the top bar, the menu bar and its menus, the sidebar and the docks
with their panels and tabs, the dialogs, the prompt and palette, the popup,
the status bar, and the editor area's splits, sashes and tabs. A part that
changes what it shows calls `chrome.mark()`, and the page is drawn again on
the next frame, diffed by key. No view code finds an element or sets a class
by hand.

**Text rows stay HTML strings.** These are an editor's rows and gutter, a
compose view's document (`doc.js`) and a terminal's screen. They live in
elements their owners make: a pane's surface and terminal box, a widget
panel's surface, a prompt's toolbar. The page places those elements with
`b.place(key, element)` and never reconciles inside them. Their owners draw
them with their own pools and diffs (`pool.js`, `view.js`, `doc.js`,
xterm.js, the widget panels' own trees).

**Why.** Rows are the hot path. A keystroke or a scroll redraws a screenful
of runs, and building the row strings, keeping them in a pool and swapping
only the rows that changed is far cheaper than describing each run as an
element for a reconciler to diff. The chrome is the opposite case: there is
little of it, it changes rarely, and it has the most state (open, active,
hidden, sized, focused). Drawn from state, that state has one place to live,
and it can be tested without a browser. `app/test/chrome.test.mjs` draws the
page, its panels, menus and prompt on the tree's memory backend
(`node --test app/test/`).

So a new part of the page is a view in the tree. Only text that is drawn row
by row belongs in a string.

## Type checking the client

The client is plain JavaScript checked by [inty](https://github.com/sinelaw/inty)
(types are inferred; where one is stated it is a `/** … */` annotation, so
the files run as they are; a type of a module the file doesn't import is
named by `/** import type { Pane } from "./view.js" */`, which loads
nothing):

```
cargo install --git https://github.com/sinelaw/inty inty-cli
crates/fresh-editor/web-client/typecheck.sh        # INTY=path/to/inty to pick the binary
```

It checks every module under `web/js` and `web/plugins` (not the vendored
xterm.js) in one run, with three declaration files: `types/browser.d.js`
(browser APIs inty's DOM library leaves out), `types/wire.d.js` (the
workspace server's replies and every type they hold, generated from
`src/workspace_server/protocol/msg.rs` with ts-rs by `generate_wire_types`
— `scripts/gen_schema.sh` runs it, and CI's "web client wire types" job
checks the committed file is current) and `types/fresh.d.js` (the
shapes modules share: edit primitives, the server's events, diagnostics,
colours, syntax spans, and the plugin API's records).

`ot.js`, `rpc.js`'s functions and `highlight.js`
are typed. The client keeps to what inty takes by design: no class
inheritance (a `Buffer` holds its kind's source), no rest parameters
(`ui.row` and `ui.col` take their children as one array), no setters or
dynamic import, and a constructor only sets fields (whatever needs
`this`, such as event listeners, is set up by a `listen()` its creator
calls).

The application (`app.js`'s `App`) is built by `main.js` from its parts,
each a module of its own: the keyboard (`keyboard.js`), copy and paste
(`clipboard.js`), the layout tree (`splits.js`) and what is remembered of
it (`layout_memory.js`), the terminals' tabs (`terminal_tabs.js`), a
document's format (`doc_format.js`), opening files (`file_opening.js`),
the editor's plugins (`editor_plugins.js`) and the unsaved marks
(`unsaved.js`). Each asks the editor only for what it uses, through a
record type it declares (`KeyboardEditor`, `PluginsEditor`, …); `main.js`
builds each record from closures over the App made after them, so no
part is handed `this` while App is being built and none imports
`app.js`. `app/test/narrow_editors.test.mjs` checks each record against
its type and its uses.

inty's records are closed: a key left out of an object literal is not in
its type, so an option bag whose callers each pass some of its keys does
not check. So a record lists every field, at every place one is made:

- A named record type (in `types/fresh.d.js` when modules share it)
  declares every field. A field that may genuinely have no value is
  nullable (`T | Null`, written `null`: this code's "none"; `T?`, which is
  `T | Undefined`, works alike); any other has a real default instead —
  `bold: false`, `when: "always"`, `title: ""`, `center: false`.
- Each construction site writes every key: a full literal, or a named
  constant of the type for one used repeatedly (`MATCH`, `PLAIN`). A
  constant is annotated with its type (`/** const MATCH: Style */`), as
  inty does not take a value already typed `{fg: Null}` where a
  `Color | Null` is wanted.
- No spread overrides a field of a typed record (`{...defaults, bold:
  true}`, `{...st, fg}`): inty types the result's field as the new value's
  type, not the record's. Write the record out, or use a function that
  does (`restyler`, `withWavy` in `paint.js`).
- An option record has no default (`opts = {}`): every caller passes one
  (`{ center: false }`). A function's trailing argument is passed too
  (`null` where it may have none) — inty counts one left out as an arity
  error; a function with a different arity has a name of its own
  (`register`, `registerKeyed`).
- A class's fields are all set in its constructor, at their defaults.

The records so far: decorations (`Style`, `OverlayOptions`,
`ConcealOptions`, `InlineOptions`, `LineOptions`, `Block`,
`GutterOptions`), a drawn style (`Drawn`, in `paint.js`), navigation
(`OpenOptions`, `CursorOptions`), panels (`PanelOptions`) and virtual
buffers (`Entry`, `VirtualOptions`). Command specs are `{title, hidden,
run}`; panel UI trees (`UINode`) and menu items (`MenuItem`) are unions
of a record per kind. What does not check yet: a language server
request's params (a record per method through one function), pick items
whose `value` may be `null`, and what inty's own limits leave (a value
narrowed from `null` or `undefined`, a key known only at run time, DOM
declarations it lacks).

## Limits

- Ignore rules are git's own files only (`.git/info/exclude` and every
  `.gitignore`), not `core.excludesFile`. Each folder's `.gitignore` costs one
  read through the filesystem per walk (a round trip on a remote host).
- An SSH connection is not re-established if it drops. Agent sessions are
  terminals: their state is read from the stream, as the editor does (a
  full-screen agent that keeps redrawing reads as working). The orchestrator's host gaps against the editor's are in
  `docs/internal/web-client-plan.md`.
