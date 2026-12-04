# The workspace server and the web client

Fresh split in two: a Rust **data server** (`src/workspace_server/`) that
owns the workspaces of a machine, and thick clients that are the whole
editor experience — the **web client** here (`app/`), and the terminal
editor (`fresh --workspace-server ADDR`). The server is built on the
editor's own engine: the lazy piece-tree buffer, its filesystem
abstraction, its authorities and the remote agent.

## Running

```
cargo run -p fresh-editor --features web -- --cmd serve [--port N] [--restricted] \
    [--ssh [user@]host[:port] | --container NAME_OR_ID | --agent] [--slow-network] [DIR]
```

Then open the printed URL (`http://127.0.0.1:8090/` by default; the server
listens on loopback only). `DIR` (default: the current directory) on the
host the flags name is the first workspace; the web client opens more, on
any of these hosts, and moves between them (see Orchestrator).

| Flag | Meaning |
|---|---|
| *(none)* | Local: files, processes and terminals on this machine. |
| `--ssh [user@]host[:port]` | The workspace is on another machine. Files go through the editor's remote agent (a Python script bootstrapped over one `ssh` connection: ranged reads, line counting, walking and searching on the remote side). The connection is the editor's (`connect_ssh_authority`: the agent must answer before the workspace opens, and it reconnects). Processes run through the agent; terminals and language servers through `ssh` with the same port, identity and options. The connection runs with `BatchMode`, so key-based login is required. Needs `python3` on the remote. |
| `--container NAME_OR_ID` | A devcontainer-style workspace: files are read on this machine; processes, terminals and language servers run in the running container through `docker exec`. `DIR` must be bind-mounted at the same path in the container; this is checked at start. |
| `--agent` | The remote agent run locally without `ssh`: the whole remote file path minus the transport, for testing it. Processes are local. |
| `--slow-network` | Adds network-like delays to every filesystem call (any authority). |
| `--restricted` | The first workspace starts untrusted: no processes, terminals or language servers (and no probing for them) until the client trusts it. Files and documents work. |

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
what was sequenced since (`src/workspace_server/host/ot.rs`, mirrored by `app/js/ot.js`) and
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
selected commit's diff as panels of one tab — which replaced `git.js`'s
log; `compare_files`, two files side by side in a buffer group whose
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
the editor saves a setting (`config.save`; its Settings and Help entries
name editor actions this client does not have, and `executeAction`
refuses them), which replaced `welcome.js`; and a client plugin that does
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
spacer, divider, list, tree, text, labelled section, overlay, board);
another kind (dualList, number, popup, component, windowEmbed) is
refused. A board is the editor's: its columns side by side, each
scrolling its cards; one selection across them that stays on its card
wherever the plugin moves it (↑/↓, Home/End, PgUp/PgDn in a column,
←/→ to the nearest card of the next column with cards and back to the
one left, Enter or a double click to open); Shift+arrows and a drag ask
the plugin to `move` a draggable card, the drag drawn as the editor
draws it (a ring where the card was, a gap opening where it would land
with its lines dimmed in it, the gaps it leaves closing). A sidebar section's body and a
prompt's toolbar are still the server's to lay out and run (`widget.*`,
below): `app/js/widgets.js` draws the cells it answers and sends the
pointer, keys and typed text back. Either way the events go to the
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
(`settings.get` / `settings.set`, `app/js/settings.js`), the browser keeping
only what the editor has no equivalent of. See `docs/internal/web-client-plan.md` for how each editor feature is ported.

## The terminal editor as a client

`fresh --workspace-server 127.0.0.1:8090 [DIR]` runs the terminal editor
as another thick client of this server, next to any browsers: it opens DIR
(default: the current directory, a path on the server's machine) as a
workspace and keeps everything of its own — buffers, undo, layout, keymaps,
plugins, its language-server client — while the workspace is the server's
(`crates/fresh-editor/src/workspace_server/editor_client.rs`):

- files and one-shot processes through the editor's remote agent, which
  the server runs on the workspace's host (`agent.open`);
- language servers as processes the server pipes to it (`proc.pipe`);
- terminals as the server's (`term.*`), drawn by the editor's emulator;
- every file buffer a replica of the server's document
  (`crates/fresh-editor/src/app/shared_docs.rs`): the buffer records its
  changes, sends them as `doc.edit`, applies other clients' `doc.ops` as
  edits (cursors, markers and undo follow them), and saves, reverts and
  closes through the server. Huge files are not shared.

The message types and the client are `crates/fresh-editor/src/workspace_server/protocol`.

## Protocol

`POST /api` with a JSON object `{op, client, ...}` answers `{"ok": ...}` or
`{"error": {"code", "message"}}`: `code` is stable and meant for programs,
`message` is for people. The client sends its operations that change
documents or files (`doc.open`, `doc.close`, `doc.edit`, `doc.save`,
`doc.reload`, `fs.write`, `fs.create`, `fs.rename`, `fs.delete`, `fs.copy`,
`workspace.trust`) one at a time, each after the previous one is answered,
so the server applies them in the order they were made; reads, searches and
language-server requests are not held back. `hello` registers a client and returns its id; the
client then opens `GET /events?client=ID`, a Server-Sent Events stream of
JSON events. When that stream ends the client is forgotten: its documents
are closed, its watches removed and its processes killed.

A client views one workspace. `hello {workspace?}` binds it to that one (by
default the first open), and answers `{client, workspace, workspaces}`:
`workspace` is what the client starts from (`{id, name, root, host,
trusted, terminals, lsp}`), or `null` when the one asked for is closed (or
none is open); `workspaces` is every open workspace (`{id, name, root, host,
status}`). Every other operation acts on the client's workspace; a client
of a closed one gets `not_found`. Viewing another workspace is a new
client.

Operations:

- `hello`, `workspace.trust`, `workspace.seen` (the user has seen what
  needed attention)
- `workspace.open` (`{root, host, trusted, agent, worktree, name, folder}`; `host`
  is `{kind: "local"}`, `{kind: "ssh", target, identity, options}` (an
  identity file and more `ssh` arguments, both optional), `{kind: "container", id}`
  or `{kind: "agent"}`; `~` is the home folder on that host; a folder
  already open on the same host answers that workspace as it is; `agent`, a
  command, starts an agent session in it, which needs `trusted`;
  `agent_resume` takes it up again after a restart;
  `worktree: {branch, base}` makes a new git worktree of the folder's
  repository and opens that, also `trusted` only; `name` and `folder` place
  it in the dock; answers `{workspace, agent}`), `workspace.close`
  (`{workspace, discard, remove_worktree}`: stops its terminals, processes
  and language servers; refused with `unsaved` while it holds unsaved
  documents, unless `discard`; `remove_worktree` deletes its worktree, the
  branch stays; a workspace that could not be opened again is dismissed),
  `workspace.list` (`{workspaces, folders}`, as `hello` answers them: for a
  client that says no hello, the editor's plugins),
  `workspace.retry` (open again one that could not be), `workspace.set`
  (`{workspace, name, folder, pinned}`), `folder.create` / `folder.rename`
  / `folder.delete` (the dock's folders, `A/B` nested; a renamed folder's
  subfolders and workspaces follow, a deleted one's move up),
  `agents.scan` (`{host}`: Claude Code and Codex sessions on the host, each
  `{agent, id, cwd, branch, title, mtime, resume}`)
- Machines (this machine is always there and never declared): the ones
  the user declared, kept with the registry, then each `Host` alias in
  `~/.ssh/config` on the server's machine (not a pattern; `Include`s
  followed), which needs no declaring and is reached by its alias.
  `hello` answers them, and so does `machine.list` (`{machines}`, each
  `{name, host, ssh_config}`; New Workspace asks again as it opens, since
  another client may have changed them), `machine.add` (`{name, host}`:
  the host is reached first, so one that cannot be is refused; without a
  name it is called by its host; a name already declared is redeclared;
  answers `{machines}`), `machine.remove` (`{name}`: a declared machine
  is forgotten; workspaces open on it stay open; answers `{machines}`), and
  `machine.browse` (`{host, path}`: the folders in `path` on that host,
  through its authority, for choosing a workspace's folder; `""`, `~` and
  `~/…` start at the home folder there; answers `{path, parent, home,
  dirs: [{name, path}]}`; a host is connected once and kept), and
  `machine.git` (`{host, path}`: whether git, run there, says the folder
  is in a work tree: `{repo, folder, toplevel}`)
- `fs.list`, `fs.stat`, `fs.read`, `fs.read_bytes` (`{path}`: the
  file's bytes as they are, base64, `{data64}`; up to 16 MiB), `fs.write`, `fs.find` (`{query}`:
  the editor's project listing, matched by its fuzzy matcher), `fs.create`,
  `fs.rename`, `fs.delete`, `fs.copy`, `fs.watch`, `fs.unwatch`,
  `search.project`
- `doc.new` (an untitled document), `doc.open` (`{path}`, or `{untitled:
  N}` to join an untitled document the server keeps), `doc.close`
  (`discard` to give up unsaved edits; answers `{dropped, others}`), `doc.info`,
  `doc.window` (`{around, before, after, bytes}`: lines around a byte, at
  most `bytes` on either side; a window of a huge line starts or ends inside
  it, on a character boundary, and says so with `head_cut` / `tail_cut`),
  `doc.text`, `doc.search`, `doc.line_start`, `doc.edit`, `doc.unsaved`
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
- `term.open` (`{cols, rows, name, command, resume}`: the login shell, or
  `command` in it — an agent session — and `resume`, the command that takes
  it up again when the server restarts), `term.input` (`{term, data}` as text, or `data64` as base64 bytes), `term.resize`,
  `term.attach` (the replay, and `{name, command, agent, title, state}`),
  `term.close`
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
- `agent.open`: the editor's remote agent on the workspace's host as a
  piped process (answers `{proc}`; its first output line says it is
  ready), for a client that reaches the workspace's files and runs its
  one-shot processes through the agent protocol, as the terminal editor
  does. The server's own program, so it runs in a restricted workspace too
  (`proc.run` and `proc.pipe` do not)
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
- `keymap.get`: the editor's keymap as its configuration for the viewed
  workspace resolves it — the active keymap (`default`, `emacs`, …) with
  the user's own keybindings over it — as `{keymap, bindings: [{keys,
  action, args}]}`: every key or chord that does something in a buffer, in
  the editor's compact syntax (`C-x C-s`, `M-S-<`, `f12`), single keys
  first and fewer modifiers first (`src/workspace_server/host/settings.rs`)
- `settings.get`: the editor settings a client has an equivalent of, by
  name (`keymap`, `theme`, `auto_save`, `rulers`, …), and the keymaps
  (`{settings, keymaps}`); `settings.set` (`{name, value}`): one of them
  written to the user's config file through the editor's own writer (the
  file the terminal editor reads; `bad_request` for another name or a value
  of the wrong type); every client then hears `settings.changed`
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
- `plugins.list`: the editor's plugins, for a client that runs them itself
  (`{plugins: [{name, js, strings}], errors}`): every one the editor loads
  (the bundled ones, the user's, the packages'), enabled and ordered as its
  configuration for the viewed workspace has them, compiled to one script
  by the editor's own compiler, with its strings (`editor.t`'s templates)
  in the editor's locale (`src/workspace_server/host/plugins.rs`)
- `plugin.read_dir` (`{path}`): a folder's entries as the editor's plugin
  API reads them (`editor.readDir`, through the editor's own
  `PluginFilesystem`): `{entries: [{name, is_file, is_dir}]}`, none when
  it cannot be read
- `window_state.get`: the plugins' window state for the viewed workspace
  (`editor.getWindowState`), `{state: {plugin: {key: value}}}`, and
  `window_state.set` (`{plugin, key, value, workspace?}`; null deletes;
  `workspace` names another open workspace, the editor's other window, by
  its id): kept in the workspace's file as `session_plugin_state`, where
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
- `plugin.create_dir` (`{path}`) and `plugin.replace_file` (`{path,
  text}`): the editor's `createDir` (the folder and those above it) and
  `replaceFile` (written atomically, replacing the file), through the
  editor's own `PluginFilesystem` on the workspace's filesystem:
  `{ok}`; a replaced file is announced as changed
- `widget.*`: plugin widget panels (`mountWidgetPanel`, a sidebar
  section's body, `mountSidebarSection`, a prompt's toolbar,
  `setPromptToolbar`, and a floating panel, `mountFloatingWidget`),
  laid out by the server with the
  editor's own panel code (the description a pane-mounted panel or a
  sidebar section's body has in the terminal, and the behaviour behind
  it, `app::panel_host::PanelHost`) and sent back folded into cells, so a
  client that runs the editor's plugins draws them without a second
  implementation (`src/workspace_server/host/widgets.rs`). A panel is the
  client's own, named by `{plugin, panel}`; it goes with the client.
  - `widget.mount` (`{plugin, panel, spec, options, width, height,
    theme, place, compose}`: `spec` and `options` as the plugin API has them, the
    box in cells, `theme` a key `theme.list` names, `place` `"pane"` (the
    default), `"section"`, a sidebar section's body, or `"toolbar"`, a
    prompt's toolbar: its frame has as many rows as its controls wrap
    onto, at most the box's, or `"floating"`, a floating panel: the box
    is the client's whole page, or its left column for a dock, and
    `floating` is `{width_pct, height_pct, dock, focus_marker, title,
    closable, start_blurred, mode, label_align}`, the rest of
    `mountFloatingWidget`'s arguments; `compose` a pane's buffer's
    compose column, `setLayoutHints`' `composeWidth`, null for the box's
    width), `widget.update` (`{plugin,
    panel, spec}`), `widget.unmount` (`{plugin, panel}`), `widget.mutate`
    (`{plugin, panel, mutation}`), `widget.command` (`{plugin, panel,
    action}`), `widget.resize` (`{plugin, panel, width, height,
    compose}`),
    `widget.theme` (`{theme}`: every panel of the client; answers
    `{frames}`)
  - `widget.pointer` (`{plugin, panel, input}`; `input` is `{kind:
    "press"|"release"|"move"|"wheel", x, y, button: "left"|"right"|"middle",
    clicks, delta, axis: "vertical"|"horizontal", ctrl, alt, shift}`, at a
    cell of the box, or off it: a press holds the pointer, and its moves
    and release are sent wherever they go, so a `draggable` tree row or
    board card dragged there is decided by the editor's drag code),
    `widget.key` (`{plugin, panel, key, mode}`:
    one key in the editor's notation, `Down`, `S-Tab`, `C-c`, `a`; `mode`
    the plugin mode of the panel's buffer, "" for none: its shortcuts, the
    keys the focused control leaves, and a chord's keys, sent one at a time
    and held by the panel, are resolved by the editor's keymap), `widget.text`
    (`{plugin, panel, text}`: into the focused field), `widget.tick`
    (`{plugin, panel}`: the frame a moving panel owes, below)
  - `widget.mode` (`{name, bindings, shortcuts, scoped,
    inherit_normal_bindings}`: `bindings` `[[key, command]]`, a chord's
    keys with spaces between; `shortcuts` the keys that run ahead of the
    focused control; `scoped` `[[key, [control]]]`): a plugin mode
    (`defineMode`) the client's panels read their keys against, loaded as
    the editor loads it, in place of one of the same name
  - `widget.focus` (`{plugin, panel, focused}`): a section or a
    floating panel takes the keyboard or gives it up (its plugin hears
    `focus` / `blur` as the editor sends them); `widget.close` (`{plugin,
    panel}`): a section closed by its user (its `×`, or the buffer it is
    about closing), its plugin told `cancel`; both refused for a pane's
    panel
  - `widget.floating` (`{plugin, panel, control, arg}`): a floating
    panel moved or restyled as `floatingPanelControl` asks (its op is
    `control`: a request's `op` names the request), applied by the
    editor's code: `"dock"`, `"center"`, `"anchor"` (`arg` the page's
    cell `y << 16 | x`), `"focus"`, `"blur"`, `"fullscreen"`, `"fill"`,
    `"frameless"` (`arg` non-zero: on). The dock's width is the client's
    column's (`"dock_width"` sizes it); a floating panel is moved into
    the sidebar's sections (`"sidebar"`), or a section out of it, by no
    client here, which refuses it. The panel's Esc, its `[×]` and a
    press away from an anchored one close it as the editor closes it:
    its plugin hears `cancel` and the frame says `closed`
  - Each answers the panel's frame: `{plugin, panel, rows, cursor,
    focus_key, events, clipboard, paste, consumed, action, chord, pressed,
    keyboard, closed, wake, at, scrim, mirror, reader}`. `rows`
    is one array per line of runs `{text, fg, bg, bold, dim, italic,
    underline, reversed, strike}` (colours `#rrggbb`, null for the ground;
    a wide glyph is one run character over two cells); `cursor` is `[x,
    y]` or null; `events` are the `widget_event`s the plugin hears
    (`{widget_key, event_type, payload, focus_key}`), in order;
    `clipboard` is text a copy put there; `paste` asks the client for its
    clipboard's text as `widget.text`; for `widget.key`, `consumed` says
    the panel took the key (otherwise it is the client's own), `action`
    the command of the panel's mode it ran (the client runs it: the
    plugin's handler of that name, else the editor's action), and `chord`
    the keys of a chord typed so far, as the editor shows keys ("" for
    none); `pressed` (`[x, y]`) is
    a press no widget took, on the panel's own surface; `keyboard` says a
    section took the keyboard (a press on it) or gave it up (its Esc), so
    the client moves its focus to match; `closed` that the section is
    gone; `wake`, in ms, that something in the panel is moving on the
    server's clock (a tree's move preview, a board card's gaps opening or
    settling) and the client asks for the next frame then (`widget.tick`);
    for a floating panel, `rows` are its box's cells and `at` (`[x, y]`)
    the box's corner in the page (the pointer is sent at the page's
    cells), and `scrim` says the page behind a centred panel is dimmed
  - `widget.toggle` (`{plugin, panel, key}`): the control under `key`
    activated by name, focused or not (`toggleOverlayToolbarWidget`)
  - A page (a pane's panel with `options.page`, read as the terminal
    reads one, `app::page_reader::PageReader`): the server keeps it laid
    out whole and the client keeps its rows as its buffer's text (the
    editor's page's mirror buffer), so the client's own motions, search
    and selection move its buffer's caret. A frame's `mirror` is its
    rows, when they changed; `reader` (`{at: [row, byte], extend}`) is
    where its reader moved (a Tab, a press, a drag), for the client to
    seat its buffer's caret there. `widget.read` (`{plugin, panel, at,
    anchor}`, `[row, byte]` each, `anchor` null with no selection): the
    caret moved by the client, which the reader follows, the window
    revealing it, with `focusFollowsCursor` the focus seated on its row,
    and the selection washed over the page. A page's key the panel does
    not take is the window's when the editor's keymap resolves it to one
    (a page up or down: the window moves); otherwise it is the client's
  - `unsupported`: a window embed, and a place other than a pane's
    panel, a sidebar section, a prompt's toolbar or a floating panel (a
    page anywhere but a pane is refused)
- `config.get`: the editor's whole configuration as it resolves it for the
  workspace viewed, with the client's session laid over it as the editor
  lays its own (`lay_session_settings`: its plugins' `setSetting`s, then
  the defaults of the settings fields they declared): `{config}`, the
  plugin API's `getConfig()`, its `plugins.<name>.settings` the plugin's
  `getPluginConfig()`. `keymap.get`, `settings.get` and
  `config.indentation` read the same
- `config.set` (`{path, value}`): a plugin's `setSetting`, for the
  client's session, checked as the editor checks it (refused when it makes
  no configuration); `config.declare` (`{plugin, field, default}`): a
  settings field a plugin declared (`defineConfigX`), its default laid
  under the plugin's settings when the configuration sets none. Each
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
| `unsaved` | `workspace.close`: the workspace holds unsaved documents; `discard` closes it anyway |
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
`doc.unshown` lists the documents holding unsaved text no client shows
(`{docs: [{doc, path, untitled, copy_of}]}`); the client opens them in tabs
when it starts.

Events: `doc.ops`, `doc.saved`, `doc.renamed` (`{doc, from, info}`; `from`
is null for an untitled document saved as a file),
`doc.deleted` (`{doc, info}`), `doc.changed_on_disk` (`{doc, info}`),
`doc.reloaded` (`{doc, lost, info}`), `doc.info` (`{doc, info}`, after `doc.set`), `doc.indexing`, `doc.indexed`,
`lsp.diagnostics` (`{doc, uri, version, items}`: `uri` is the one the
language server names the document by), `lsp.published` (`{uri, items}`:
every server's diagnostics of a file now, open or not, in the servers'
terms; `hello` carries them all, as `published`), `term.data`, `term.size`, `term.exit`, `proc.exit`,
`fs.changed`, `workspace.trusted` (with the available language servers),
`lsp.status` (`{status}`, after a server was restarted or stopped, or said
what it offers; `hello` carries it too, as `servers`),
`lsp.edited` (`{label, changes, opened}`: a language server edited files;
`opened`, those opened for it, which the client shows in tabs),
`lsp.refresh` (`{language, what}`: ask that language's server for `what`,
`inlayHint`, `semanticTokens` or `codeLens`, of its documents again) —
to the clients of the workspace they concern; and to every client,
`workspace.added` (`{workspace}`), `workspace.removed` (`{workspace: id}`),
`workspace.changed` (`{workspace}`: its name, folder, pin, or a retry),
`orchestrator.folders` (`{folders}`) and `workspace.status` (`{workspace:
id, status}`, when it changes). A workspace entry: `{id, name, label,
root, host, remote, folder, pinned, created, worktree, status, error}` —
`label` the user's name, `remote` (`{kind, detail, connected}`, null on
this machine) as the editor's `listWindows` names one on another machine, `error` (and no `status`) for one that could not be
opened again.

A workspace's `status`: `trusted`; `docs` and `modified` (open and unsaved
documents); `terminals` (each `{id, name, command, agent, title, state,
bells}`; `state` is `working`, `waiting`, `done`, `idle`, `unknown` or
`exited`); `procs`; `errors` and `warnings` (from the language servers'
latest reports for its open documents); `branch` (read from `.git/HEAD`
through its filesystem); `viewers` (clients viewing it); `worked` (when
the user last typed into its files or terminals); and `attention`, why it
needs the user — a terminal rang the bell, or an agent session turned
waiting, done or exited — until a client viewing it sends
`workspace.seen` (which also sees its terminals' finished work).

## Orchestrator

One server, many workspaces — the editor's Orchestrator, for this split.
Each workspace is a folder on a host (this machine, an SSH host, a
container, the local agent) with its own trust, files, terminals, agents
and language servers. A browser tab views one at a time (`?ws=<id>`);
switching loads the page for the other one, so its tabs, splits, terminals
and plugins come back as this browser left them and never mix with
another's. Two tabs can view two workspaces side by side.

- **The dock** (View ▸ Orchestrator Dock, the workspace's name in the top
  bar; Alt+O moves the keyboard to it and back): a column left of the
  sidebar listing every workspace, its state at the right edge — `●` needs
  you, `✓` finished work you haven't looked at, `*` working, `·` idle, `?`
  no signal, `!` could not be opened (Enter retries) — with its branch,
  unsaved files, `⊘` restricted and a remote host's mark. Pinned ones come
  first, then folders (nested; each rolls up its `●` and `✓`) and the rest,
  or **By date** (Today, This week, Older, by when you last typed in it).
  A click switches; right-click or F2: Switch, Rename (until renamed, a
  workspace takes its agent terminal's title), Move to Folder, Pin to Top,
  Run Agent, Close, Close and Delete Worktree; on a folder: New Subfolder,
  Rename, Delete. `/` searches. **Menu ▾**: grouping, New Workspace, New
  Folder, Import Sessions, Workboard, Jump to Attention and Back.
- **New Workspace…** (`+ New`): the agent — Claude Code, Codex, OpenCode or
  Aider from the editor's registry (`app/js/agents.js`: how each takes a
  first prompt, its auto-mode flags), a plain terminal, or a command — and
  its first prompt; the host and folder (`~` for home, recent ones
  offered); git: **a new worktree on a new branch** (the default; in
  `~/.local/share/fresh/workspace-server/worktrees/<repo>/` on the host, the branch
  `<repo>-N` cut from the default branch unless named) or the folder as it
  is; trust; a name and a dock folder. **Launch** (Ctrl+Enter) switches to
  it; **Launch in Background** (Alt+Enter) stays, and the dock shows it being
  made, and why it failed, with Retry.
- **Run Agent…**: an agent from the same registry, here, in a terminal tab
  in the active split; its tab shows its state (`*` working, `●` waiting, `✓` done, `·` idle).
- **Import Sessions…**: the Claude Code and Codex sessions run outside the
  editor on a machine (their transcripts, read through its authority);
  Enter opens New Workspace filled in to resume one (`claude --resume`,
  `codex resume`) in its folder.
- **Workboard** (Workboard: Open): every workspace on one board by what it
  needs — Inbox (Needs you, Ready to review, Working, Parked) or Board
  (Backlog, Needs me, Working, Review); Tab switches, Enter opens, `n` goes
  to the next that needs you.
- The status bar counts the other workspaces that need you or finished
  (`● 1 needs you  ✓ 1 done`); a click, or **Jump to Attention**, goes to
  the one waiting longest (**Jump Back** returns). Viewing a workspace that
  needed you says why in the status bar.
- **Close Workspace** stops its terminals and agents (asking first) and asks
  before discarding unsaved files; with **Delete Worktree** its git worktree
  goes too (the branch stays). Pages viewing it are told.
- The registry — workspaces with their names, folders, pins, trust,
  worktrees, and the folders — is kept in
  `~/.local/share/fresh/workspace-server/orchestrator-<port>.json` on this machine and
  opened again at start, with the same ids, and the agents that were
  running in them take up where they left off (`claude --continue`, `codex
  resume --last`, …; an imported session by its id); one that cannot be
  opened again is listed with why, to retry or dismiss.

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
the whole UI; `Select Theme…` previews live and the choice is the editor's
`theme` setting (`settings.set`; a skin's theme, unknown to the terminal
editor, is kept in the browser). A plugin sets them with `fresh.setTheme(app, {"--bg": ...})`; a
skin overrides them in its stylesheet (see Skins).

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
| `--caret`, `--selection`, `--current-line`, `--occurrence` | the editor's cursor, selection, current line, occurrences |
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

A theme colours the page; a **skin** dresses it: the frame around the
editor, where the chrome goes and how it looks, its type and density, and the
editor theme that paints the buffers. Built in: **Default** (the page's own
look), **Compact** (a dense frame mixed from any editor theme),
**Winamp Classic** (a brushed-metal player window with LCD content) and
**Bridge** (a starship console, with its own editor theme and font). Pick one
with **Select Skin…** in the palette or the skin button at the end of the top
bar (moving through the list tries each on; Escape puts the last one back),
or cycle with **Ctrl+Alt+T**. The choice is per browser; `?skin=default` in
the URL overrides it, to get back from a skin that hides the way.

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

Picking a skin with an editor theme switches the editor theme too (it is an
ordinary choice after that: Select Theme… changes it). A skin's own theme is
a theme like the editor's: `skin/<id>` in `theme.list`, resolved by the
editor's loader (so `"extends": "builtin://dark"` works), and listed in
Select Theme… as "<name> (skin)".

### The skinning surface

A skin is CSS against the client's stable structure. `<html>` carries
`skin-<id>` for the skin and every skin it extends, and `frame-full` or
`frame-bezel`. The parts:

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
| `#prompt` | the palette and prompts: `.bar` (`.label`, `input`), `.list` (`.item`, `.item.sel`, `.d` its detail), `.hint` |
| `#popup`, `.ctxmenu` | hover and other pop-ups; every menu — the menu bar's, their submenus and the context menus: `.menu-item` rows (`.check`, `.label`, `.keys`; `.hi` highlighted, `.sub`, `.disabled`), `hr` separators, `.checks` on a menu with a check column |
| `.panel` | a plugin panel: `.panel-head` (`.t`, `.panel-actions` > `.panel-action` buttons, `.x`), `.panel-body`; placed as `.panel-sidebar`, `.panel-right`, `.panel-bar`, `.panel-dialog` (over a `.backdrop`) |
| `.ui-*` | the client's own controls (the explorer, its dialogs): `.ui-list` / `.ui-list-row` (`.sel`, `.header`; a tree's pinned ancestor rows `.sticky`, the innermost `.last`; while a row is dragged the list is `.dragging` and its landing row (or the list) `.drop-target`), `.ui-tree-row`, `.ui-input`, `.ui-button` (`.primary`), `.ui-toggle` (`.on`), `.ui-select`, `.ui-markdown` |
| `.float-layer`, `.float-box` | a plugin's floating panel: the layer over the client (`.scrim` behind a dialog), its box (`.modal`, `.popup`; `.frameless` for a full page such as the Workboard) with `.float-head` (`.float-title`, `.float-close`) over `.float-body`; docked in the left column it is `.panel.float-dock` |
| `.w*` | a plugin's panel as the widget runtime draws it, in a floating box, a docked panel or a buffer: `.wpanel` holds `.wrow` / `.wcol`, `.wlabel`, `.wline`, `.wraw` (rows a plugin lays out in cells), `.wsection` (`legend`), `.wdivider`, `.whints` > `.whint` (`kbd` the key), `.wbutton` (`.primary`, `.danger`, `.bare`), `.wtoggle`, `.wradio` (`.wradio-option.on`), `.wdropdown` (`.wdropdown-value`, `.wdropdown-options` > `.wdropdown-option.sel`), `.wtext` > `.wfield` (`.wcombo`, `.wcompletions` > `.wcompletion.sel`), `.wprose` (markdown: `h1`–`h6`, `.md-code`, `.md-table`, `.md-item` with `.md-mark`), `.wlist` > `.wlist-row` and `.wtree` > `.wtree-row` (`.sel`; `.wtree.cards`; `.wtree-head`, `.wtree-check`, `.wtree-disclosure`, `.wtree-action`), `.wboard` > `.wboard-col` (`.wboard-head`, `.wboard-rule`, `.wboard-body` > `.wboard-card.sel`, `.wboard-empty`; `.wboard.focused`) |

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
buffers and terminals; keep `--mono` monospace). All follow `@scale` unless
the skin sets them. A plugin's panel (`.wpanel`) sets its own from them:
`--w-font` and `--w-font-size` for its controls, labels and cards (the UI
font), `--w-mono` and `--w-mono-size` for what it lays out in cells or what
is typed (raw rows, lists, trees, fields); a skin can set either pair on
`.wpanel`. A font can come with the skin: an `@font-face` whose
`src` is a file in its folder, as Bridge bundles Antonio.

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
the files run as they are):

```
cargo install --git https://github.com/sinelaw/inty inty-cli
crates/fresh-editor/web-client/typecheck.sh        # INTY=path/to/inty to pick the binary
```

It checks every module under `web/js` and `web/plugins` (not the vendored
xterm.js) in one run, with two declaration files: `types/browser.d.js`
(browser APIs inty's DOM library leaves out) and `types/fresh.d.js` (the
shapes modules share: edit primitives, the server's events, documents,
diagnostics, colours, syntax spans, and the plugin API's records).

`ot.js`, `rpc.js`'s functions, `diff.js` and `highlight.js`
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
  full-screen agent that keeps redrawing reads as working). The orchestrator's gaps against the editor's are in
  `PLAN.md`.
