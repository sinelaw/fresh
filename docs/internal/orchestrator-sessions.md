# Orchestrator & Session Persistence

Purpose: explain how Fresh manages many concurrent editor/agent sessions (the
Orchestrator "dock"), how each session's state is persisted and restored across
restarts, and the Live/Dormant lifecycle — separating what is *shipped* from the
large body of forward-looking design docs.

This doc is the implementation-anchored counterpart to the design files listed
under "Superseded / aspirational docs" at the end. Where those describe phased
roadmaps, this records what the code actually does.

---

## 1. Concepts and naming

The Orchestrator lets one Fresh process hold several independent editor sessions
— typically one per git worktree, each often running a coding agent (Claude,
aider) in a terminal — and switch between them instantly via a left-column
**dock**.

There are three names for the same thing at three layers, and the disambiguation
matters:

- **`Window` / `WindowId`** — the editor-internal type. Modelled on VS Code
  "windows" specifically to avoid colliding with Fresh's two pre-existing
  "session" concepts (workspace-recovery sessions and config-layer sessions).
- **"agent session"** — what the Orchestrator UX calls a Window. Parallel-agents
  is the user-facing domain language.
- **`PersistedWindow`** — the on-disk/in-memory shape produced by boot discovery.

Throughout this doc "session" = `Window`. Do not confuse it with the
client/server *session-persistence* feature (detach/reattach, design-decisions.md
#8) or `fresh session attach` CLI subcommands (#3) — those are unrelated
subsystems that happen to share the word.

The Orchestrator itself is a **TypeScript plugin**. It owns all dock/dialog UI
and the new-session/worktree/agent-resume logic; the Rust core provides
per-`Window` state ownership, persistence, and a small set of host APIs
(`createWindowWithTerminal`, `setWindowState`, authority attach). There is **no
`SessionLifecycle` enum** in Rust — lifecycle is expressed implicitly through the
data structures below.

> Note: the split-rendering "orchestration" plumbing in the rendering layer is
> **not** session UI. It carries shared selection/decoration context. The actual
> dock UI is in the plugin.

---

## 2. The session-as-Window model (the pivotal decision)

The defining architectural choice (orchestrator-sessions-design.md, "Step 0"):
**each `Window` owns its state outright** — buffers, splits, terminals, LSP,
file explorer, position history, and its `Authority` — rather than keeping
editor-global pools with per-session membership pointers.

Consequences that fall out by construction:

- Switching session is a **single field write** (`active_window = id`), not a
  "warm-swap" that stashes and restores N fields. The class of "forgot to swap
  field X back" bugs is eliminated.
- "Save all buffers" iterates only the active window's buffers; closing a session
  drops its struct (and SIGTERMs its agent terminals) — no orphan PTYs.
- The Orchestrator plugin's state is untouched by a session swap, so "the
  Orchestrator lives *above* sessions" is true structurally.

Alternatives considered and rejected (sessions-design.md trade-off section):

- **(A) Plugin-driven cwd mutation** (one editor, plugin asks core to rebuild
  cwd): smallest core change, but visible seams between subsystem rebuilds.
- **(C) Multi-process** (one Fresh server per worktree): best crash isolation
  but a substantial fixed memory overhead per server and the biggest lift; crash
  isolation was not a requirement.
- **(B) First-class `Window` in core** (chosen): larger core migration, atomic
  swap, inactive sessions stay warm in memory.

The per-subsystem move off `Editor` onto `Window` (buffers, LSP, terminal
subsystem, event logs, file explorer, position history, …) is **shipped**. The
earlier interim "manual switch between two sessions" steps in the design doc are
superseded by this model.

---

## 3. Session persistence model

### 3.1 The registry *is* the directory set

There is **no central session-list file**. A session *is* a directory (one
session per canonical dir), and the registry is the per-directory workspace
cache:

- A per-directory workspace file under the data dir's `workspaces/`, named
  `<encoded-root>.<stable_id>.json`. The `stable_id` is the workspace's
  **durable identity** and the window's id (`WindowId`): one identity for
  both — minted once at window creation (`workspace::generate_stable_id`,
  `WindowId::generate`), adopted from the file on restore
  (`apply_workspace_layout`), and stable across restarts and relabels. The
  workspace server names a workspace by it too, and every request about one
  names it.
  The encoded canonical root in the filename is only a *locator index* so
  root-based lookup can prefilter on names without reading every file; the
  `working_dir` recorded inside the file stays authoritative wherever names
  collide. Each file carries the window's identity (`stable_id`, `label`,
  `session_plugin_state`, `authority_spec`) *plus* its buffer/split layout.
- A per-plugin global-state file under the data dir's `orchestrator/state/` —
  editor-wide plugin global state, one file per plugin (not per-project).

Path encoding is reversible percent-encoding. State lives under the platform
data dir (e.g. `$XDG_DATA_HOME/fresh/`), **never the working tree** —
regression-tested.

This is the v3 keying, layered on the v2 design. v2 deliberately replaced an
earlier global `windows.json` (which itself replaced per-cwd `windows.json`
files) because a per-cwd store made "yesterday's directories" bleed into
today; it keyed each file purely on the canonical root, which gave one
session per dir for free but left the workspace with **no identity other
than its path** (runtime `WindowId`s are even re-derived from sorted-root
order at boot). v3 adds the durable `stable_id` and keys *storage* on it,
which is the prerequisite for ever hosting multiple workspaces on one
directory; the one-session-per-directory invariant itself still holds and is
now enforced by explicit dedup:

- **Lookup by root** (`workspace::find_workspace_file_by_root`) prefilters by
  the encoded-root filename prefix, verifies each candidate's recorded
  `working_dir`, and when several files claim one directory (a legacy
  root-keyed file plus its re-keyed successor, mid-migration) picks the
  freshest snapshot — highest `saved_at`, stable-id-bearing files breaking
  ties.
- **Discovery** applies the same arbitration per canonical root, so boot
  still yields at most one window per dir.
- **Legacy migration is lazy and crash-safe**: a pre-stable-id file (named
  `<encoded-root>.json`, no `stable_id` field) loads normally; the owning
  window keeps its freshly minted id; the next save writes the id-keyed file
  and only then retires the legacy one (write-new-then-delete-old — a crash
  in between leaves both, and arbitration picks the newer).
- `Workspace::delete` removes **every** file claiming the directory, so a
  killed workspace can't resurrect from a stale duplicate.

### 3.2 The `Workspace` file shape

The `Workspace` record is the per-dir file. Beyond the editor-state fields
(split layout, per-split view state, cursors/scroll, bookmarks, file explorer,
histories, folds, terminals), four fields make it the session record:

- `stable_id` — the durable workspace identity the file is named after (see
  §3.1). `None` only in legacy files that predate it.
- `label` — optional display name; defaults to the root basename. Lives here
  precisely because `windows.json` was dropped.
- `session_plugin_state` — the window's own per-session plugin state, carrying
  the Orchestrator's `project_path` / `shared_worktree` keys. Distinct from
  `plugin_global_state` (editor-wide, separate store).
- `authority_spec` (`SessionAuthoritySpec`) — how to rebuild/reconnect this
  session's backend on restore; the `Local` variant is skip-serialized so
  ordinary sessions carry no redundant marker. See §6.

Writes are **atomic** (temp file + fsync + rename) so a crash never leaves a
torn file. The schema is versioned, with a "version too new" guard on load.

### 3.3 Discovery and GC at boot

Boot discovery runs from the editor factory *before* an `Editor` exists. It:

1. Migrates legacy layouts (§3.4), then
2. Scans the workspace cache, parses each file's working directory, and returns
   one `PersistedWindow` per survivor.
3. IDs are assigned by **sorted canonical root** so they stay stable run-to-run
   for a stable dir set.

GC is careful: a local session's file is deleted only on a *definitive* "this
dir is gone" answer (a not-found result, or a confirmed "not a directory").
Any ambiguous error (permission, IO, unmounted FS) keeps the file rather than
irreversibly losing the session. **Remote sessions are never GC'd against the
local filesystem** — their `root` is a path on the remote host, so checking it
locally would silently delete every remote session's file on next boot. This is
regression-tested.

### 3.4 Migration chain

Idempotent, best-effort, and reversible (every retired file keeps a `.bak`):

- Per-cwd `windows.json` files are folded into one v2 envelope, decoding
  `project_path` from the slug and renumbering id collisions.
- The global `windows.json`'s `label` / `session_plugin_state` are backfilled
  into the matching per-dir workspace files, then it is retired. After this the
  workspace cache is the sole registry.
- Per-cwd plugin-state files are merged into the global state dir.

---

## 4. Session lifecycle (Live / Dormant / inert / warm)

The lifecycle is a set of *implicit* states realized by three mechanisms. There
is no single enum.

### 4.1 Lazy materialization (inert → warm)

At boot only the **foreground** window is restored eagerly. Which one that is
depends on how the editor was launched.

**Ordinary launch** — decided by the launch cwd, not by "last used globally":

1. If the globally-last-used session belongs to this cwd, reopen it.
2. Else the most-recently-created session whose `root == cwd` (highest id).
3. Else none → boot a clean base window at cwd.

> Step 1 is currently unreachable. `PersistedWindows::active` is the field it
> reads, and `read_persisted_windows_env` synthesises it as `0` — there is no
> on-disk "active session" index, only the set of workspace files (§3.1). So an
> ordinary launch resolves by step 2 or 3. Kept as written because the intent
> is right and `active` is still in the serialized shape; `open_last_workspace`
> below is what actually implements "where I was last", on a per-workspace
> stamp rather than a single pointer.

**Auto Attach** (Orchestrator mode) follows the same cwd rule: a bare `fresh` opens the
directory it was typed in. It used to reopen the most recently focused
workspace wherever it was; with the dock closed by default nothing on screen
said you were somewhere else.

**`open_last_workspace`** (config, default off) is that old pick, for a bare
`fresh` in either mode. It is resolved *before* the editor is built
(`bare_launch_dir` in `main.rs`, through the program's workspace server's
`last_used_root`): the
launch directory becomes the root of the local workspace with the highest
`last_focused_at` (epoch ms), stamped by `set_active_window` and at window
creation, persisted by `capture_workspace` and re-adopted by
`apply_workspace_layout`. A per-workspace stamp rather than a global pointer:
it cannot dangle, and deleting the most recent workspace promotes the next one
for free. With no stamped workspace the launch stays in the cwd. Only this
lookup reads the whole registry; boot itself reads the launch directory's
workspaces in every mode.

Matching is on **`root`, not `project_path`** — a worktree session carries
`project_path == <parent repo>` but `root == <worktree>`, and matching on
`project_path` resurrected the wrong window. This is regression-tested.

Every *other* discovered session comes back as an **inert shell**: a `Window`
with only an empty seed layout, no splits/LSP, recorded in a pending-materialize
set. It is restored from disk lazily on first dive/preview, which:

- removes the id from the pending set up front (idempotent; a corrupt
  workspace doesn't retry every frame),
- runs the same restore path as a cold launch,
- **snapshots and restores `plugin_global_state`** around the per-window restore
  so a background window's stale copy can't clobber the live one.

The **"warm" in-memory layout is intentionally not persisted** across restarts —
re-warming on first dive (a fast lazy load versus a far slower log replay) is
fast enough.

The quit-time counterpart deliberately **skips windows still pending
materialization**: they hold only their empty seed, while the on-disk file is
authoritative — saving the seed would clobber the real workspace.

### 4.2 Live / Dormant (remote backends)

For remote sessions, persistence introduces an explicit Live/Dormant split
(PER_SESSION_BACKENDS_DESIGN.md, **shipped** for local/container/SSH/Kubernetes):

- **Live** — connection established (local always; remote after a successful
  connect). The `Authority` routes every filesystem/spawn primitive.
- **Dormant** — the `SessionAuthoritySpec` is known but not connected. The window
  runs on a **local placeholder authority** (instantly usable, never holds a dead
  handle) and is presented as the real backend, disconnected. At boot,
  unmaterialized remote sessions are carried in a separate dormant-remote
  collection and keep their `authority_spec` so a later save doesn't downgrade
  them to local.

Reconnect happens on activate (switch or explicit), not at boot — SSH/Kubernetes
via core connect functions, containers via a `session_reattach_requested` plugin
hook. Agent terminals re-run *after* reconnect, inside the real backend, never on
the placeholder.

### 4.3 Terminal Live / Scrollback

Orthogonal to session lifecycle: each restored terminal comes back in **Live**
mode so focusing its tab re-enters a live PTY rather than read-only scrollback;
Ctrl+Space flips to Scrollback. The PTY itself is ephemeral and re-spawned; only
the backing file (scrollback + screen snapshot) is persisted (design-decisions.md
#18).

### 4.3.1 Per-buffer restart of an exited terminal

The same rejoin mechanism, scoped to one buffer and driven by the user rather
than by reactivation. When a terminal's process exits, `handle_terminal_exited`
snapshots everything a respawn needs — geometry, cwd, backing/log files, launch
and agent-resume argv, the ephemeral flag — into `Window::exited_terminals`
(keyed by `BufferId`) *before* closing the PTY handle, since the exit path drops
the buffer↔terminal binding and the handle that carries the geometry.

`Window::restart_terminal_buffer` replays that record through
`Window::respawn_terminal_pty`, the single respawn primitive also used by the
remote-reconnect sweep (`respawn_terminals_through_authority`) — so the two
cannot drift on argv precedence (agent-resume → launch → shell, gated by
`terminal.resume_agents`), on composing argv through the window's *current*
authority, on reusing the backing/log files, or on re-keying the terminal-id-keyed
maps onto the new id. Restart is offered for **every** exited terminal, not only
agent ones; a resume spec only changes which argv runs and how the indicator is
worded.

A live terminal is never restarted: the record exists only in the exited state,
and `Editor::restart_terminal` reports "still running" instead. Surfaces:
`Action::RestartTerminal` from the command palette, the View → Terminal menu, and
the clickable `{terminal_restart}` status-bar element (`StatusBarClickable::RestartTerminal`).

The record is persisted. `capture_workspace` walks `exited_terminals` alongside
the live `terminal_buffers` (adding their buffer→terminal entries to the layout's
`terminal_id_map`, which otherwise only covers live bindings) and writes each as a
`SerializedTerminalWorkspace` carrying an `exited: Some(ExitedTerminalState)`
marker — skip-serialized, so live terminals are unchanged on disk. On restore
that marker short-circuits `restore_terminal_from_workspace` into
`restore_exited_terminal`, which loads the backing file and re-arms the record
*without spawning*: a workspace must not silently re-run a process the user had
finished with, and for an agent that would mean resuming the conversation on
reopen. The same ephemeral-without-command rule applies as for live terminals.

One consequence worth noting in `respawn_terminal_pty`: a terminal restored as
already-exited holds an id the `TerminalManager` never had, so the allocator can
hand that very id back to the respawn. The old handle is therefore torn down only
when the ids differ — an unguarded close would kill the terminal just spawned.

### 4.4 Plugin-level agent state

The dock additionally shows a coarse agent state inferred from terminal output:
`working` (recent output, or an OSC "running" marker), `blocked` (quiet, and
the last screen lines read as a question for the user), `done` (quiet after a
burst of work that happened while the window was not active — cleared on
activation), `idle`, `unknown` (no output yet, or the terminal exited). Rows
show `*` / `●` / `✓` / `·` / `?`, folder rows roll up `●n ✓n`, and the dock
header carries `● N need you · ✓ N done` while either is non-zero. A
transition into `blocked`/`done` in a non-active window is announced in the
status bar (`● name needs you (F8 jumps)`, optional bell — see 5.0), and
`Orchestrator: Jump to Attention` walks the pending workspaces (blocked first)
and then returns; `Orchestrator: Jump Back` returns at once. Bind a key to
`orchestrator_jump` / `orchestrator_jump_back` to use them without the palette.
`blocked`/`done` are heuristics over the output stream, display-only, and not
part of the persistence model.

The "question on screen" rules are data, not code: the built-in set (v1) can
be replaced by `<data dir>/orchestrator/detection-rules.json` — `{ "version":
N, "blocked": ["regex", …], "workMinMs"?, "idleAfterMs"?, "recentLines"? }` —
and, when `detection_rules_url` is set, by a published file fetched at startup
(and by `Orchestrator: Reload Detection Rules`) whenever its version is newer
than the local one. `Orchestrator: Explain State` (and `fresh --cmd agent
explain <ID>`) prints the decision chain — which line matched which rule,
output age, OSC marker, unseen-work flag, rule-set version and source — so a
wrong badge is a bug report with evidence. The CLI verbs (`fresh --cmd
workspace list`, `agent list|get|explain|wait|start`) are documented in
agent-fresh-cli-exposure-plan.md.

### 4.5 Auto Attach (the bare-`fresh` launch, "Orchestrator mode" in the code)

`config.auto_attach` (top-level boolean, default **true**; `orchestrator_mode`
before, which the v3 config migration renames) makes a command line with
*nothing on it* attach to the shared background editor rather than open an
editor in this terminal. Internally the launch is still called Orchestrator
mode (`--orchestrator-mode`, `Editor::orchestrator_mode`, the `orchestrator`
daemon name). It is consulted for that one shape of
invocation and no other: `fresh FILE`, `fresh --cmd …`, `fresh -a …` all behave
identically whether it is on or off. The gate is literally
`std::env::args_os().count() == 1` plus "stdin is a terminal"
(`wants_orchestrator_launch` in `main.rs`) — reading argv rather than parsed
arguments is deliberate, since *any* flag means "just this, here".

What the mode is, end to end:

- **One shared daemon.** The client attaches to a daemon named
  `ORCHESTRATOR_DAEMON` (`"orchestrator"`), starting it if it is not up. Named
  rather than keyed on the working directory, which is the whole point: `fresh`
  typed anywhere joins the editor you already have. When the daemon is already
  running the client sends `ClientControl::OpenWindow` for its cwd, so the
  daemon switches to that directory's workspace (creating it if needed);
  nothing else is reconfigured. With `open_last_workspace` on it sends nothing
  and the daemon stays where it is.
- **`fresh -a` with no name is the same launch** while the setting is on.
- **Inside a Fresh terminal it plays no part.** Every such terminal sets
  `FRESH_SESSION`, a direct editor's included, so a `fresh` there is already
  inside an editor it can reach: files and directories are forwarded to it, and
  anything that would nest a second editor (a bare `fresh`, `-a`, `--simple`,
  `-a NAME`, piped input) is answered "Already in Fresh" instead
  (`try_forward_nested` / `already_in_enclosing` in `main.rs`).
- **It runs until it is told to quit.** No idle timeout: with nothing attached
  it still holds the workspaces, terminals and agents.
- **The mode crosses the spawn as a flag.** The daemon is a separate process
  and cannot see the client's command line, so `DaemonSpawn::orchestrator_mode`
  forwards `--orchestrator-mode`, which becomes
  `EditorServerConfig::orchestrator_mode` and then the `orchestrator_mode`
  parameter of `Editor::with_options`. It is a *parameter*, not a read of
  `config.auto_attach`: the config field is the user's preference, which
  can be on while this particular launch named a file.
- **The cwd's workspace comes back**, as for any launch (§4.1).
- **The editor itself is an ordinary one.** The empty-workspace settings
  (`editor.auto_create_empty_buffer_on_last_buffer_close`,
  `file_explorer.auto_open_on_last_buffer_close`) and the boot `[No Name]`
  buffer behave as in a direct launch. They used to be overridden on the
  grounds that the dock was showing your workspaces, which stopped being true
  when the dock started closed.
- **Unsaved work follows the directory.** The daemon keeps hot-exit and crash
  recovery in one session store (`recovery/sessions/orchestrator/`), a direct
  launch in one per directory; `Editor::adopt_recovery_for` moves the other
  store's entries for a workspace in before it is restored, unless that
  store's editor is still running.
- **The dock starts closed** — in every launch mode, a bare `fresh`
  included: the manifest declares `"open": false`, and nothing about the
  launch mode overrides it. Under `auto_open_dock: "auto"` a dock remembered as
  open at quit does not reopen (older builds opened it by default); only a
  remembered close counts. A file launch (`fresh FILE`, `--simple`) never
  opens it. `never` and `always` settle it outright — and the user's own open or close
  (View ▸ Orchestrator Dock, Toggle Dock, the dock's `×`) writes the matching
  one, so the next start follows the user's last instruction rather than a
  mode set long ago; a Settings edit to `always` / `never` applies at once. The
  plugin's own opens and closes (a dive, a new or recovered workspace) write
  nothing. The launch mode used to OR itself over
  the two, which left the setting with no effect at all and reopened a closed
  dock in the launch mode that is the default since 0.5.2 (#3442); later it
  only opened the dock on a first launch, until new users were found to be
  better served by an editor that starts plain. The host makes the call at
  construction (`Editor::apply_startup_dock_chrome`), and the plugin mounts
  at `ready` because `editor.dockOpen()` says so.
- **The column is carved before the dock exists.** The dock's content is
  this plugin's, mounted from `ready` after every plugin has loaded; the
  column is the host's. The plugin declares it in
  `orchestrator.manifest.json`, the host remembers what the user left in
  `<data>/chrome.json`, and `Editor::apply_startup_dock_chrome` decides at
  construction whether the slot is open and how wide. The plugin mounts at
  `ready` iff `editor.dockOpen()`, laid out to `editor.dockCols()`; a column
  nothing mounted into is handed back when the hook's sentinel lands. See
  `docs/internal/plugins.md` §6.2a.
- **First run** — no workspaces at all — boots a clean base window at the cwd
  with its `[No Name]` buffer, and the welcome screen opens itself as a tab as
  in any launch.

The switch is user-visible in two places: **Auto Attach** in Settings
(schema-driven, no UI code), and the checkbox at the top of the welcome screen,
which writes the core setting through the `saveSetting` plugin API.

> **The daemon's startup hooks.** Orchestrator mode depends on `ready` firing,
> and until this landed `EditorServer` fired neither `plugins_loaded` nor
> `ready` — only the in-process path in `main.rs` did. Plugins loaded and their
> commands worked, but nothing that keys off "startup finished" ever ran in a
> daemon: no dock, no welcome screen, in *every* `fresh -a` session.
> `initialize_editor` and the authority-swap rebuild now fire both, in the
> in-process path's order.

---

## 5. The dock UX

All UI is plugin-side: `plugins/orchestrator.ts` and the modules in
`plugins/orchestrator/` (see the code map at the top of `orchestrator.ts`).
Shipped surfaces:

- **Dock** — persistent left-column session list, in compact rows or two-line
  cards (see below). Toggled via `orchestrator_dock_toggle`. Live-switch with
  ↑/↓ rebuilds the active window in place. Its search (`/`) finds a workspace
  by name across every project; **Orchestrator: Open** (`orchestrator_open`)
  opens the dock with the keyboard in that search. Menu ▾ holds the project
  filter, "all worktrees" (Alt+T) and "empty workspaces" (Alt+I).
- **Row menu** (right-click, F2, or the `⋯` a hovered row shows) — Visit,
  Rename, Move, Pin, Refresh, and the lifecycle actions Stop (only for a
  workspace with an agent running) / Archive / Delete, each confirmed first.
- **New Session form** (`NEW_SESSION_MODE = "orchestrator-new-form"`) — see §7.

The modal "Open" picker (a second list with a live preview, a current/all
projects scope and checkbox bulk actions) was removed; the dock covers its
uses one workspace at a time.

### 5.0 Dock settings

The dock's opening state is user-configurable through the **plugin** config API
(`editor.defineConfigBoolean` / `defineConfigEnum` at the top of orchestrator.ts,
rendered by the Settings UI under **Plugins › orchestrator**, stored at
`plugins.orchestrator.settings.*`). They're plugin config rather than core
config because they're meaningless without this plugin loaded, and the plugin
API already supplies schema validation, the User/Project/Session layering, and
the generated settings widgets.

| Setting               | Default  | Effect                                              |
| --------------------- | -------- | --------------------------------------------------- |
| `auto_open_dock`        | `"auto"` | Whether the dock opens (unfocused) on the `ready` event: `never`, `always`, or `auto` — as the user left it, else closed. Opening or closing the dock yourself writes `always` / `never`, so a start follows your last instruction; editing it to `always` / `never` opens or closes the dock now. The pre-#3442 booleans are read as `never` / `auto` and rewritten. |
| `default_view`         | `"card"` | Density the dock opens at: `card` or `compact`.      |
| `show_all_worktrees`    | `false`  | Initial state of the "all worktrees" checkbox.       |
| `worktree_refresh_seconds` | `30`  | How often an open dock with "all worktrees" on re-scans `git worktree list`, so worktrees added or removed outside Fresh show up without reopening it. `0` turns the periodic scan off; **Refresh** in any row's right-click menu still re-scans on demand. Worktrees git reports as `prunable` (directory deleted without `git worktree remove`) are never listed. |
| `show_empty_workspaces` | `true`   | Initial state of the "show empty" checkbox (i.e. `hideTrivial = !show_empty_workspaces`). |
| `notifications`       | `"all"`  | Status-bar notice when a background workspace turns `blocked` (`needs-you`) or also `done` (`all`); `off` leaves only the dock's attention line. |
| `notify_sound`         | `false`  | Ring the terminal bell with each notice.             |
| `detection_rules_url`   | `""`     | URL of a published detection-rules JSON; adopted when newer than the local file. |

These keys were camelCase (`autoOpenDock`, `showAllWorktrees`, …) until plugin settings moved to the snake_case every other config key uses. A config still holding an old key is read under the new one, and the first save rewrites it (`RENAMED_PLUGIN_SETTINGS` in `config_io.rs`).

Each is a *default*, not a lock: the dock's own "view" button and the two
Filters checkboxes still override it for the rest of the session
(`dockViewOverride`, `lastShowWorktrees`, `lastHideTrivial` — all `null` until
touched). Settings are re-read on every dock open, so an edit takes effect on
the next toggle of the dock, no reload required.

### 5.0a Folders

The dock's tree lists workspaces outside every folder first, then the
folders (depth first), then the external sessions groups (§5.3a). A
workspace or external session row is a `flush` tree leaf: it draws no
disclosure gutter, so it starts in the column its folder's child folders
put their ▼/▶ — a folder's members line up with its subfolders, and a
top-level row sits at the left edge.

**Move to Folder…** (a row's context menu, or `Orchestrator: Move to
Folder`) does not open a list of folders. It puts the dock in a pick: a
banner names what is moving and offers **Top level**, **New folder…** and
Cancel; workspace and session rows dim, and a click or Enter on a folder
files the item there. Esc, or leaving the dock, cancels. The pick is the
same for a workspace (`moveWorkspace`) and an external session row (filed
as it is, §5.3a).

**Dragging** a workspace or external session row with the mouse onto
another row files it the same way, where that row is: into a folder, or
into the folder of the workspace or external session dropped on. An
external session dropped on an external sessions group goes back to its own
product's group; a workspace is never filed there. The rows are
`draggable` tree nodes: a click on one acts on the release, and a drag that
ends off the tree, or back on its own row after leaving it, does nothing.
Held past the top or bottom of the list — on the divider above it or the
key hints below it; on its first or last row only where the list meets the
screen's edge — a drag scrolls the list toward the pointer while there is
more that way, faster the farther out, so a folder out of sight can be
reached.

While a row is dragged the dock shows what is in hand and where it would
land. The row itself is drawn lifted: its text inverted and slanted, which
shows on any band (a dimmed colour on the selection band is lifted back to
a legible one). The row a drop would file it into — the folder, or for an
external session going home its product's group, kept on screen for the
drag even when empty — wears `ui.list_drop_target_bg` across the whole row.
That is a theme colour of its own: the tab drop zone's is the selection
colour in several themes, and the selected row is on screen too. The host
tells the plugin where the drag is (`drag`, `{ key, target }`, from the
first row the drag leaves its own for) and when it is over (`dragend`,
dropped or not, when the tree's drag ends — `fresh_ui::Ui::dragging`), so
a plain click never flashes any of it.

### 5.1 Project scoping (the "yesterday's directories" fix)

Globally-listed sessions confused users by combining unrelated projects. The
dock lists every project by default and narrows to one through Menu ▾'s
project filter; a search always looks across every project. Persisted sessions
are **never auto-activated** — any "Resume last?" must be explicit and
dismissible. `project_path` exists purely as this grouping metadata; it is *not*
used to choose the boot window (§4.1).

### 5.2 PR pills

Rich session display was the forcing function for a host change
(orchestrator-pr-pill-wireframes.md). Three options were weighed:

- **A** enriched single line (zero host change, but cramped),
- **C** paired list entries (fragile selection/height math),
- **B** true two-line pill — chosen and **shipped**. The `list` widget gained
  multi-row item specs so an item can span several rows; selection background
  spans all rows; the hit area covers them; visible-row counting is in pills, not
  lines.

PR data is fetched by running `gh pr view <branch> --json` per visible session,
throttled with a short TTL and cached on the session; missing `gh` or no PR
renders a dim fallback.

### 5.3 Discovered worktrees

Rows can be on-disk worktrees found via `git worktree list` that have **no live
window yet**. Their row id is `discovered:<path>` (it names no window) and they
have no terminal id; diving
*attaches* a new session to that `root`, and the row is dropped from the
in-memory session map the moment a real window opens there.

### 5.3a External sessions: sessions open outside the editor

Collapsible groups at the foot of the dock, one per product (**Claude**,
**Codex**; the external sessions groups), list Claude and Codex sessions that are open right now but are not a workspace here — running
in another terminal, as a `claude --bg` job, or in the vendor's cloud. It
complements the on-demand Import dialog (`agent_discovery.ts`), which reads the
tools' transcript *history*: this answers "what is open", automatically, and
includes cloud sessions this machine never saw.

- **Feed** — `live_sessions.ts`, a plugin of its own, polls while the dock is
  open (every `poll_seconds`, default 60, and when it opens; cloud at most once a
  minute) and pushes to the orchestrator's `setExternalSessions`. Opening the
  dock asks for a fresh listing (`refreshExternal`). Parsing and the
  open-a-row rules are pure, in `lib/live_sessions.ts`
  (`plugins/tests/live_sessions.test.ts`). A separate plugin so the
  orchestrator's own e2e tests — which load only the orchestrator — never see
  the real machine's sessions.
- **Sources** (each a plugin setting under `plugins.live_sessions`):

  | Source | From | Default |
  | --- | --- | --- |
  | Claude on this machine | `claude agents --json` (terminal and `--bg` sessions), plus the CLI's registry of running sessions (`~/.claude/sessions/<pid>.json`, live pids only) for the SDK-driven ones it skips — Claude Desktop's and editor extensions' | on |
  | Claude Desktop (Code tab) | Desktop's own records, `<userData>/claude-code-sessions/<account>/<org>/local_<id>.json` (`userData` = `~/Library/Application Support/Claude`, `~/.config/Claude`, `%APPDATA%\Claude`): every session not `isArchived`, running or not, merged with the running ones by CLI session id; its folder is `worktreePath`, else `cwd`. One over SSH carries its connection (`sshConfig`: `sshHost`, `sshPort`, `sshIdentityFile`; a record naming only an id is resolved from `<userData>/ssh_configs.json` or the `sshConfigs` of the Claude settings), and the CLI Desktop installed on that host comes from `<userData>/ssh-remote-server-state.json` (`hostFacts["ssh:<sshHost>:<port>"].cliRelPath`, e.g. `.claude/remote/ccd-cli/<version>`) | on (with the Claude source) |
  | Codex on this machine | running `codex` processes (`ps`, cwd via `lsof` or `/proc`); not on Windows | on |
  | Codex Cloud | `codex cloud list --json` (applied tasks hidden) | on |
  | Claude cloud + Remote Control | `GET /v1/code/sessions?statuses=active` (paged) — the list `claude --teleport` reads, asked for active sessions only — with the Claude CLI's own sign-in (`~/.claude/.credentials.json`, or the macOS Keychain) | on |

  Every source is on by default; the Claude cloud one is also a checkbox in
  the dock's Menu ("Claude cloud sessions", saved like any setting), because
  it is the one a user may want off: it is not a published API and can
  change with any Claude Code release, and on macOS reading the Keychain may
  ask once. Remote Control sessions (`environment_kind: "bridge"` — a Claude
  on one of the user's own machines, driven from the web app) come in the
  same list; one whose machine is disconnected is still active, so it is
  listed, marked offline. A session's activity comes from its
  `worker_status` only (`status: "active"` just means not archived). The
  token goes out only as a
  request header (`editor.httpFetch`'s `headers`, added for this), never on a
  command line, and is never refreshed here: refreshing rotates the refresh
  token and would sign the CLI out; an expired sign-in reads as a problem
  line ("run `claude` once") until the CLI next runs. Every active session is
  listed; `cloud_max_age_days` (default 0 = none) can hide idle ones, and
  archived ones are never shown.
- **Rows** are kept apart from `orchestratorSessions` (they are not
  workspaces, so none of Stop / Archive / Delete / rename apply). Each group
  header is a `folder` node with a reserved id (`__external:claude`,
  `__external:codex`), so it folds and rolls up `●n ✓n` like a folder; it
  starts open, and the fold is what is remembered. A row is its state and
  title only (a tail would be cut off at the dock's edge, and neither the
  folder ▤ nor a ☁/⇄ glyph is drawn: the tree's ▼/▶ says what a folder is).
  What the session is goes in the first, read-only lines of its menu:
  **Source** (`liveSource`: "Claude on claude.ai", "Claude Remote Control",
  "Claude Desktop over SSH (host)", "Claude background job", "Codex Cloud",
  …), **Where** (its folder, or a cloud session's repository), **State**,
  **Last active**, and where a teleported copy went. A group with no sessions is not shown
  unless one of its sources failed (an expired sign-in): its menu says what
  went wrong. Rows keep first-seen order. A local session whose directory is
  already a workspace here is not listed (the workspace stands for it), nor is
  a cloud session already materialized, nor a session over SSH that is a
  workspace on its host, in its folder.
- **Opening** a row (Enter, a click, context menu *Open* / *Take Over
  Here*) connects to the session or takes it over here. Nothing leaves the
  editor on a click: a row that could only be opened outside it — a Codex
  Cloud task's page, a Claude cloud session (teleporting it is a choice of
  checkout), a Desktop session with no POSIX shell to take it over — opens
  its menu at the row instead — one row below the click, so the row stays
  in sight — where **Take Over Here** / **Fork Here (Teleport)…**, **Open in Claude
  Desktop** (`claude://code/continue?session=<Desktop's local_ id>`) and
  **Open in Browser** are each named. A Claude cloud row's menu reads **Open
  in Browser**, **Fork Here (Teleport)…**, **Move to Folder…** (with **Go to
  <workspace>** first once it has a copy here). Clicking a row that opens
  its menu leaves the dock's highlight on that row; it does not jump back to
  the active workspace while the menu is up. `claude --cloud <id>`, which would
  attach a terminal to a Claude cloud session without moving it, is
  account-gated ("not enabled for your account" on an ordinary one), so it
  is not used.

  | Row | Workspace | Terminal runs |
  | --- | --- | --- |
  | Claude cloud (Fork Here (Teleport)…) | a checkout the user picks in the New Workspace form, on a fresh worktree | `claude --teleport <id>` |
  | Claude Desktop session over SSH | a remote workspace on that host (the dialog's SSH create: its placeholder row, host-key prompt, errors), in the session's folder | the takeover (below), resuming with the CLI Desktop installed there, else `claude` |
  | Claude Desktop session running in Desktop | its folder | the takeover (below) |
  | Claude Desktop session not running | its folder | `claude --resume <id>` |
  | Claude `--bg` job | the job's cwd | `claude attach <job>` |
  | Claude in a terminal inside tmux (the registry records its pane) | its cwd | `env -u TMUX tmux attach-session -t <session> ; select-window ; select-pane` — the live session itself |
  | Claude / Codex in another terminal | its cwd | a shell — never a second copy of the agent, which would write the same conversation twice |

  **The takeover** (`takeoverArgv`, POSIX `sh`, run where the session runs):
  find the copy running now in the CLI's registry (`<config>/sessions/<pid>.json`
  names the session), stop it — only a pid still running `claude`, since a
  registry file can outlive its process and the pid be reused — wait for it
  to exit, then `exec <cli> --resume <id>`. One copy writes the conversation
  at any time. This is what Claude Desktop's own SSH sessions are: Desktop
  deploys a server to `~/.claude/remote/` on the host, which runs its CLI
  (`~/.claude/remote/ccd-cli/<version>`) as an SDK session in the session's
  folder and re-adopts it across reconnects; the conversation is the CLI's
  own transcript on the host (`~/.claude/projects/<folder>/<id>.jsonl`, which
  Desktop byte-syncs a copy of). Verified against Desktop 2.9939.4 and a
  host it deployed to: the taken-over session resumed with its history, and
  the running copy was stopped. Two caveats: Desktop hands its CLI a sign-in
  at each spawn and leaves none on the host, so the first takeover on a host
  where `claude` was never signed in asks for a sign-in there; and Desktop,
  if the session is opened in it again, starts its own copy once more.

  For a Claude cloud session, **Fork Here (Teleport)…** (named for what it
  does, below) opens the New Workspace form with `claude --teleport <id>` filled in,
  on a fresh worktree (the teleport checks the session's branch out), pointed
  at an open workspace of the same repository when there is one. When the
  row is filed in a folder, the form files the workspace it creates there
  (`intoFolder`) the moment it is born.

  Teleport **copies**; it does not move. Per the Claude Code docs, "the
  terminal gets its own copy of the session: new work there stays local and
  doesn't appear in the cloud session on claude.ai"; the cloud session is
  left as it was, still active, until it is archived or its environment
  expires. Fresh keeps it that way — a fork, never archived — so after a
  teleport the row stays in its group (it is still an active cloud session),
  marked `teleported → <workspace>`: the form records which workspace the
  copy became (global state `orchestrator.teleported`, cloud id → the
  workspace's durable id), and the row's menu then offers **Go to
  <workspace>** first, above another teleport (a second copy). The form names the workspace after the session: the
  worktree and branch get a slug of its title (`liveBranchName`), and the
  workspace is renamed to the title itself.

  **Connecting to a live session.** There is no general way to attach a
  terminal to a Claude session another process runs (`claude --resume` of a
  running conversation starts a second copy). What connects: `claude attach`
  for a `--bg` job; the tmux pane for a terminal session in tmux. A Claude
  Desktop session has no terminal to attach to, so it is taken over instead
  (above); Desktop's own link to it stays in the row's menu.

  Arrowing onto a row never opens it (unlike a workspace row, which
  live-switches): opening creates a workspace. **Move to Folder…** on a row
  files the row itself (§5.0a) — nothing is opened, forked or teleported:
  the row leaves its product group and is drawn in the folder, among the
  workspaces, while the session stays open (global state
  `orchestrator.external_folders`, row key → folder id; a row whose folder
  is gone returns to its group). Once opened it is an ordinary workspace and
  drops out of the listing.
- **Gaps** — the Codex desktop app's sessions on its shared app-server have no
  non-interactive listing and are not shown; Codex processes carry no session
  id, so their rows open the folder only; sessions running locally on *other*
  machines appear only if they are cloud sessions.

### 5.4 Lifecycle actions

Shipped via a process-group signal API (`editor.signalTerminal`, SIGTERM→SIGKILL
on the pgid):

- **Stop** — kill the agent's process group; recoverable (relaunch). No confirm.
- **Archive** — `git worktree move` to an `.archived/` graveyard; recoverable via
  Unarchive. No confirm.
- **Delete** — `git worktree remove` + rmdir; **not** recoverable, confirm
  required.

Cross-machine recovery (archived sessions synced via a
`refs/heads/<user>/fresh-sessions` git branch) is **designed but deferred**
(v1.1+).

### 5.5 Known UX gaps (shipped Phase 1)

The core loop (work → list → switch → work) is mechanically solid and
per-session state persists. Focus/input routing has open gaps:

- **F1** — the dock can hold keyboard focus while a terminal consumes keys. The
  cause is that dock keys are dispatched at the floating-panel layer, shadowed by
  terminal mode. A guard prevents the failure; the proper fix (dock as a
  first-class `KeyContext` chrome, like the file explorer) is deferred.
- **F2** — diving into a switched session lands focus in the file tree, not the
  buffer.
- **F3** — hiding the dock can leave a stale gutter until the next resize,
  because the stored last-frame size is the full size rather than the chrome
  area.

---

## 6. Per-session backends (cross-ref: PER_SESSION_BACKENDS_DESIGN.md, AUTHORITY_DESIGN.md)

Each `Window` owns its own `Authority` outright — it is **not `Clone`** and is
owned by exactly one window, so backend isolation is enforced by the type system.
The persisted recipe is `SessionAuthoritySpec`:

- `Local` — host-local; the default and back-compat (skip-serialized).
- `Plugin` — devcontainer/docker; reconnectable only by the installing plugin.
- `RemoteAgent` — born-attached SSH / Kubernetes; reconnectable by core. The
  transport spec covers SSH (user, host, port, identity file, remote path, …) and
  kubectl-exec (context, namespace, pod, container, workspace).

Terminal/agent argv is composed through the active authority's command wrapper
(direct / prefix for docker exec / SSH with a `cd` hop / kube), so an agent
always runs *inside* the session's backend, not on the host. Per-session
**trust** and **env** are likewise move-only session-scope handles consumed into
the authority — no shared copy, sharing rejected at compile time. All four phases
(SessionProfile/Dormant restore, reconnect-on-activate, per-session trust,
per-session env) are **shipped**; warm background remote sessions surviving
restart with keepalives are **deferred** (v1.1+).

---

## 7. New-session / base-path flow

The New Session form fields (Phases 1–5 **shipped**):

- **Project Path** — an *arbitrary* path, no longer implicit from cwd. A debounced
  async git probe on each keystroke detects whether the path is a git repo / a
  linked worktree, and enables/disables the worktree controls. The placeholder
  shows the canonical repo root (or cwd for non-git).
- **Create new git worktree** checkbox — enabled only for git paths. Checked
  (default) → `git worktree add` under the repo; the new session's `root` is the
  fresh worktree. Unchecked → `root` *is* the project path itself
  (`shared_worktree = true`), which also covers non-git directories and
  multi-session-sharing-one-tree.
- **Branch** — base ref for the worktree fork (git + worktree-on only).
- **Agent** dropdown — a bare `terminal`, then the launcher-priority coding
  CLIs `claude` / `codex` / `opencode`, then `aider`, then `custom…`. Built from
  the agent registry, so adding a registry entry surfaces a preset
  automatically.
- **Auto mode** checkbox (local backend, agent-dependent) — appends the agent's
  documented auto / reduced-approval flag to the launch (and resume) argv, e.g.
  `claude --permission-mode auto` (the *safe*-autonomous mode, deliberately not
  the `--dangerously-skip-permissions` full bypass), codex's
  `--sandbox workspace-write --ask-for-approval on-request` with the automated
  reviewer, `aider --yes-always`. A setting the user already typed (say
  `--permission-mode plan`) is not added again. Hidden for agents with no such flag (opencode gates it
  via config) and for a bare terminal.
- **Start prompt** box (local backend, agent-dependent) — an initial task handed
  to the agent as a launch argument, positional (`claude "…"`, `codex "…"`) or
  behind the agent's prompt flag (`opencode --prompt "…"`, `aider -m "…"`).
  Applied to the launch only, never replayed on resume. Hidden for agents with
  no launch-prompt argument and for a bare terminal.
- **Input history** — per-field MRU (Up/Down), global per user, capped, stored
  under the data dir's `orchestrator/`.

Creation is atomic via the host API:

```ts
editor.createWindowWithTerminal({ root, label, cwd: root,
  command: launchArgv, resume: resumeArgv, relaunch, resumeRequires });
editor.setWindowState("project_path", effectiveProjectPath);
editor.setWindowState("shared_worktree", sharedWorktree);
```

`createWindowWithTerminal` is dispatched into core, which enforces
**one-session-per-canonical-directory** (reuses an existing window if `root` is
already open) and persists the `command` argv and the agent-resume record (`resume`, `relaunch`,
`resumeRequires`) onto the terminal. The
two `setWindowState` keys land in the window's `session_plugin_state` and are
read back at boot.

Type-aware New Session forms for SSH/Kubernetes backends
(NEW_SESSION_DIALOG_WIREFRAMES.md, segmented-tab "Option A") are **designed, not
shipped** — today's form is the local worktree/folder flow.

---

## 8. Agent resume

Goal: a restored session **rejoins** its agent conversation instead of coming
back as a bare shell or re-running the launch command. No agent-specific logic
lives in Rust; the core only stores argv and picks which one to run.

The plugin's agent registry (`plugins/lib/agent_*.ts`) has two strategies:

- **provision** (Claude): mint a session id at launch
  (`claude … --session-id <uuid>`) and resume with it
  (`claude --resume <uuid>`). Trusted by construction: no output capture, no
  parsing. A command that already picks its session (`--resume <id>`,
  `--continue`) gets no minted id and resumes by what it names; one that forks
  it (`--fork-session`) resumes as the newest, since the new id is unknown.
- **continue** (codex / opencode / aider): resume the most recent session in
  the cwd: `codex resume --last` (resume is a *subcommand*, not a flag),
  `opencode --continue`, `aider --restore-chat-history`. A session found on
  disk rather than launched by Fresh is resumed by its id where the agent
  takes one (`codex resume <id>`, `opencode --session <id>`).

`plugins/lib/agent_launch.ts` turns a typed command into three argv, unit
tested in `plugins/tests/agent_launch.test.ts`:

- **launch** runs now: the typed command, Auto mode's flags, the minted id,
  the Start prompt.
- **resume** rejoins the conversation: the agent, its resume form, then the
  flags the user typed (less those picking a session) and Auto mode's.
- **relaunch** starts the agent afresh: the typed flags and Auto mode's,
  without the minted id or the Start prompt.

The agent is found past a launcher (`env K=V`, `npx -y`, `pnpm dlx`, `bunx`)
and by package name or Windows executable (`@anthropic-ai/claude-code`,
`claude.exe`); the launcher rides all three argv. A remote (SSH/Kubernetes)
agent is not given a minted id, since its restart re-runs the launch argv.

For Claude, `resumeRequires` names the transcript the conversation writes
(`<config>/projects/*/<id>.jsonl`). The config folder is `CLAUDE_CONFIG_DIR`
from the command's own `env` prefix, else from the editor's environment; one
set only by a project environment (direnv) is not seen. It is passed only for a
folder on this computer.

The core keeps one `AgentResume { argv, requires, relaunch }` per terminal,
persisted on the terminal's serialized workspace, and makes one decision for
restore, restart and reconnect (`app/agent_resume.rs`):

- **Launch** the launch command when `requires` is missing and the agent quit
  before its conversation began (nothing to resume);
- **Relaunch** when `terminal.resume_agents` is off, or when another live
  terminal in the same folder would rejoin the same "newest" conversation
  (two codex terminals in one folder: the first resumes, the second starts
  afresh);
- **Resume** otherwise.

A window is restored on its first dive, so reopening the editor doesn't spend
tokens on sessions never looked at.

Without an agent record the order is the OSC 7577 resume command, then the
launch command, then a plain shell. A remote workspace restored before it
reconnects is not judged "nothing to resume".

---

## 9. The daemon (not session multiplexing)

The server daemon module is unrelated to the Orchestrator. It is a thin
**background-server detach** helper: PID-file read/write, daemonize (double-fork
+ `setsid` on Unix; unsupported on Windows), detached server spawn, and a
process-liveness check. It backs the client/server detach/reattach feature
(design-decisions.md #8), where the `session_id` is a *socket/PID* identifier —
**not** an Orchestrator window. The daemon does not switch or multiplex
Orchestrator sessions; the editor process manages windows itself.

---

## 10. Quick reference — implemented vs planned

Implemented (shipped):

- Directory-keyed session registry + atomic per-dir workspace files; full
  legacy-migration chain with `.bak` safety.
- Lazy materialization (inert → warm on first dive), cwd-scoped boot selection,
  quit-time save that won't clobber unmaterialized seeds.
- Dock + New Session form, PR pills, project filter, Stop/Archive/Delete from
  the row menu. (The Open dialog, its preview and its multi-select shipped
  and were later removed.)
- Per-session backends (Local/Plugin/RemoteAgent), Live/Dormant restore,
  reconnect-on-activate, per-session trust + env, type-enforced isolation.
- Agent resume (provision/continue), resume-spec persistence, deferred-to-dive
  rejoin.
- One-session-per-canonical-directory enforcement.
- external sessions group: Claude/Codex sessions open outside the editor (local
  processes, `--bg` jobs, Codex Cloud, Claude cloud and Remote Control), materialized
  into workspaces on open, and filed into folders as they are (§5.3a).

Planned / aspirational (in design docs, not in code):

- Cross-machine session recovery via a `refs/heads/<user>/fresh-sessions` branch.
- Warm background remote sessions surviving restart (keepalives).
- Type-aware SSH/Kubernetes New Session form (segmented tabs).
- Dock as a first-class `KeyContext` chrome (resolves focus gaps F1/F2).
- Broader agent registry, per-resume confirm policy, path/branch completion.
- Collapsible project-group headers (currently a flat list with per-row tag).

---

## Superseded / aspirational source docs

These were mined to write this doc. Most are **phased design records**, not
status reports — read them for rationale, treat their later phases as aspirational
unless confirmed against code here.

- `orchestrator-sessions-design.md` — the session-as-Window model and
  Step-0 migration. *Mostly shipped; its early "manual switch" steps are
  superseded by the materialization model in §4.*
- `orchestrator-new-session-base-path.md` — arbitrary project paths, worktree
  toggle, input history, global persistence. *Phases 1–5 shipped; 6–7 deferred.*
- `orchestrator-open-dialog-and-lifecycle.md` — picker UX, Stop/Archive/Delete,
  project scoping. *Phases 1–5 shipped; cross-machine recovery deferred. The
  picker itself has since been removed; its lifecycle actions live in the
  dock's row menu.*
- `orchestrator-pr-pill-wireframes.md` — two-line PR pill (Option B). *Shipped.*
- `orchestrator-dock-gaps.md` — open dock UX gaps + the "dock as chrome" (P1) /
  layer-compositor (P2) principles. *Phase 1 shipped; P1/P2 aspirational.*
- `orchestrator-bringup-dataflow-review.md` — boot dataflow fixes.
  *§2–5 landed (pick-on-root, non-colliding ids, explorer at window root); unify-
  restore-path §6 still TODO.*
- `ORCHESTRATOR_DOCK_NNG_FINDINGS.md` — usability findings F1–F8. *Test results;
  several fixes shipped, F1/F2/F3 open.*
- `ORCHESTRATOR_DOCK_NNG_USABILITY_GUIDE.md`, `dock-ux-test-plan.md` — test
  protocol / checklist. *Methodology, not design.*
- `PER_SESSION_BACKENDS_DESIGN.md` — SessionProfile, Live/Dormant, per-session
  trust/env. *Phases 1–4 shipped; warm-background deferred.* (Also see
  `AUTHORITY_DESIGN.md`, `K8S_AUTHORITY_DESIGN.md`.)
- `NEW_SESSION_DIALOG_WIREFRAMES.md` — type-aware SSH/Kube form. *Designed, not
  shipped.*
- `design-decisions.md` #3 (CLI subcommands) and #8 (dual-socket client/server
  persistence) — *shipped, but a different "session" subsystem; see §1/§9.*
