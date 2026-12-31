//! Editor `Window` — a project-rooted unit of editor state.
//!
//! A `Window` bundles the state that is logically scoped to one
//! project root: the file tree, ignore matcher, LSP client set,
//! file watchers, split layout, and buffer membership. Switching the
//! active window re-targets the entire editor UI (file explorer,
//! quick-open, LSP roots) without recreating buffers, terminals, or
//! plugin state — those live on the `Editor` and survive switches.
//!
//! See `docs/internal/orchestrator-sessions-design.md` for the full
//! design rationale.
//!
//! ## Naming
//!
//! Internally we call these "windows" (modelled on VS Code windows)
//! to disambiguate from Fresh's pre-existing workspace-recovery and
//! config-layer "session" concepts. Orchestrator presents windows as
//! "agent sessions" in its UX, since the parallel-agents domain
//! language is what users see — but the editor types are `Window`,
//! `WindowId`, etc.
//!
//! ## Migration status
//!
//! Steps 0a–0f, 0j, 0k phases 1–3, and 0l shipped. Per-subsystem
//! state that used to warm-swap on `setActiveWindow` —
//! `panel_ids`, `file_explorer`, `lsp`, the
//! `splits` pair, `buffers`, `buffer_metadata`, the terminal
//! subsystem (`terminal_manager` + `terminal_buffers` +
//! `terminal_backing_files` + `terminal_log_files`),
//! `event_logs`, `position_history` (with its `in_navigation` /
//! `suppress_position_history_once` companion flags),
//! `bookmarks`, `grouped_subtrees`, `composite_buffers`,
//! `composite_view_states`, all 23 LSP-request-tracking maps
//! (pending-/in-flight/applied, debounce timers,
//! `next_lsp_request_id`, `completion_items`, `dabbrev_state`,
//! code-action attribution), the per-window async `bridge`, and
//! the chrome surfaces (`status_message`, `plugin_status_message`,
//! `prompt`) — all live directly on `Window`. `set_active_window`
//! is a pointer write (plus first-dive seed allocation for
//! windows that have never been activated).

pub mod buffers;

pub(crate) use buffers::Backing;
pub use buffers::WindowBuffers;

use crate::app::types::ChromeLayout;
use crate::app::window_resources::WindowResources;
use crate::model::cursor::GoalColumn;
use crate::model::event::{Event, LeafId};
use crate::model::filesystem::Canonical;
use crate::services::lsp::diagnostics::AnchoredDiagnostic;
use crate::services::lsp::manager::{configure_lsp_servers, LspManager, ServerKey};
use crate::types::LspFeature;
use crate::view::file_tree::FileTreeView;
use crate::view::split::{SplitManager, SplitViewState};
use fresh_core::{BufferId, WindowId};
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;

/// Scanning budget for "where does the visible window end".
///
/// A drawn row holds at most a pane's width of text, so a screenful of lines
/// is a few tens of kilobytes; this is generous against that and, unlike the
/// line count alone, it bounds the answer on a file whose next line break is
/// megabytes away. Overshooting merely widens a window that is compared
/// against the cursor's byte, so a generous bound costs nothing but is still a
/// bound.
const VISIBLE_WINDOW_SCAN_BYTES: usize = 256 * 1024;

/// The bytes `rows` lines from `top_byte` take in `buffer` — the visible
/// text, for search highlights — reading at most `VISIBLE_WINDOW_SCAN_BYTES`.
pub(crate) fn visible_range(
    buffer: &mut crate::model::buffer::TextBuffer,
    top_byte: usize,
    rows: usize,
) -> std::ops::Range<usize> {
    let end = buffer
        .advance_lines_within(top_byte, rows, VISIBLE_WINDOW_SCAN_BYTES)
        .min(buffer.len());
    top_byte..end
}

/// A project-rooted unit of editor state.
///
/// After Step 0b every per-subsystem field listed below is owned
/// outright by the window — there are no warm-swap stashes.
/// `setActiveWindow` is a pointer write; reads of the active
/// window's state route through Editor accessors
/// (`split_manager()`, `file_explorer()`, `lsp()`,
/// `panel_ids()`, …). Cross-window access goes
/// through `Editor.windows.get(&id)` directly.
/// A clickable path-link highlighted under a Ctrl+hover in the live terminal
/// grid. Coordinates are relative to the terminal content area.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TerminalLinkHover {
    /// The terminal buffer the link is in.
    pub buffer_id: BufferId,
    /// Grid row (0-based, within the content area) containing the link.
    pub row: u16,
    /// Column range (0-based char columns) the link spans, for underlining.
    pub cols: std::ops::Range<usize>,
}

/// A terminal whose process quit while its buffer stayed open as read-only
/// scrollback, keyed by `BufferId` in [`Window::exited_terminals`].
///
/// The exit path drops the buffer↔terminal binding and closes the PTY handle,
/// so every input a respawn needs — geometry, cwd, backing/log files, launch
/// and agent-resume argv — is snapshotted here *before* that teardown. That
/// makes [`Window::restart_terminal_buffer`] a pure function of this record,
/// exactly like a workspace restore is a pure function of the persisted
/// terminal entry.
#[derive(Debug, Clone)]
pub struct ExitedTerminal {
    /// The PTY session that died. Kept for the status message and so a
    /// second exit for the same id can be recognised as stale.
    pub terminal_id: crate::services::terminal::TerminalId,
    /// Wait-status exit code, when the platform reported one.
    pub exit_code: Option<i32>,
    /// Geometry of the dead PTY, so the reborn one matches its split.
    pub cols: u16,
    pub rows: u16,
    /// Working directory the dead PTY ran in.
    pub cwd: Option<PathBuf>,
    /// Scrollback/log files to keep appending to, so a restart continues the
    /// transcript rather than starting blank.
    pub backing_path: Option<PathBuf>,
    pub log_path: Option<PathBuf>,
    /// Launch argv (`Window::terminal_commands`), absent for a plain shell.
    pub command: Option<Vec<String>>,
    /// How the agent rejoins its conversation (`Window::terminal_agent_resume`).
    /// Absent for non-agent terminals.
    pub agent_resume: Option<crate::workspace::AgentResume>,
    /// Whether the dead terminal was ephemeral (plugin/Orchestrator-created).
    pub ephemeral: bool,
    /// Whether the dead terminal's child held a script capability token, so a
    /// restart mints it a new one instead of bringing the agent back unable to
    /// drive the editor.
    pub script_access: bool,
    /// The tab title as it read *before* the exit marker was appended, so a
    /// restart can put it back. `None` for an auto-named tab, which re-derives
    /// its name from the reborn process.
    pub title: Option<String>,
    /// The name an auto-named tab last carried, for the opposite case to
    /// [`Self::title`]: a *restart* re-derives the name from the reborn
    /// process, but a restore across an editor restart has no process to read
    /// and used to fall back to `*Terminal N*` (#3074). Persisted as
    /// `SerializedTerminalWorkspace::auto_title` and re-applied without
    /// marking the tab explicitly titled, so a later restart still hands the
    /// name back to auto-naming. `None` for an explicitly-titled tab, and for
    /// one that never resolved a name beyond the `*Terminal N*` default.
    pub auto_title: Option<String>,
    /// Restored without a process only because the workspace was Blocked
    /// (#3778), not because it exited: a save keeps it as the live terminal
    /// it was, so it runs again once the folder is trusted.
    pub held_by_trust: bool,
    /// There is no conversation to resume: the path its launcher named
    /// (`resume_requires`) is known not to be there — it quit before a
    /// conversation began (a declined trust prompt, a failed start) — so a
    /// restart re-runs the launch command instead. Never set for an agent
    /// that named no such path: without one there is no telling, and it is
    /// offered a resume as it always was.
    pub nothing_to_resume: bool,
}

impl ExitedTerminal {
    /// Short name of the process that died — the basename of the resume or
    /// launch argv's program (`claude`, `codex`, …), or `None` for a terminal
    /// that was just the user's shell.
    pub fn program_name(&self) -> Option<&str> {
        // An *empty* resume vector is the plain-shell restore marker, not a
        // rejoinable agent — fall through to the launch command rather than
        // reporting no program at all.
        self.agent_resume
            .as_ref()
            .map(|r| &r.argv)
            .filter(|argv| !argv.is_empty())
            .or(self.command.as_ref())
            .and_then(|argv| argv.first())
            .map(|program| {
                program
                    .rsplit(['/', '\\'])
                    .next()
                    .filter(|s| !s.is_empty())
                    .unwrap_or(program.as_str())
            })
    }

    /// Whether restarting this terminal rejoins an agent conversation (as
    /// opposed to re-running the launch command or opening a plain shell).
    /// Not when its first run died before there was one: `claude --resume
    /// <id>` then fails with "No conversation found", and offering it is
    /// offering a second failure.
    pub fn resumes_agent(&self) -> bool {
        self.agent_resume
            .as_ref()
            .is_some_and(|r| !r.argv.is_empty())
            && !self.nothing_to_resume
    }
}

/// Per-terminal-buffer editor state, keyed by `BufferId` in
/// [`Window::terminal_buffers`]. PTY I/O lives in the `TerminalManager`; the
/// byte-stream backing files stay keyed by `TerminalId`.
#[derive(Debug, Clone)]
pub struct TerminalBuffer {
    /// The PTY session feeding this buffer, scoped to this window.
    pub terminal_id: crate::services::terminal::TerminalId,

    /// The splits currently viewing THIS terminal in read-only scrollback.
    ///
    /// This is the single source of truth for live-vs-scrollback, and it is
    /// **per split**: a split showing this terminal is *live* iff its `LeafId`
    /// is absent here, and *scrollback* iff present. Keeping it per-split is
    /// what lets the same terminal stream the live PTY grid in one split while
    /// another split reads frozen scrollback, independently, even when neither
    /// is focused (fresh#2595).
    ///
    /// There is exactly one representation of "live" (absence), so no split can
    /// be in a contradictory state, and — because this lives on `TerminalBuffer`
    /// — only terminals can carry a mode at all. Membership is written solely
    /// through [`Window::set_split_terminal_scrollback`] and pruned on split
    /// close via [`Window::forget_split_terminal_modes`].
    scrollback_splits: std::collections::HashSet<LeafId>,

    /// The subset of `scrollback_splits` that entered scrollback *implicitly*
    /// — dropped there by a selection gesture on the live grid
    /// (`begin_terminal_grid_selection`) rather than by an explicit request
    /// (Ctrl+Space, Shift+PageUp, wheel-up, process exit).
    ///
    /// Implicit scrollback is an implementation detail of drag-to-select, so
    /// it also *ends* automatically: completing the gesture (copying the
    /// selection) or abandoning it (a bare click) resumes the live grid.
    /// Engaging with the scrollback as a view — scrolling it — clears the
    /// marker, converting the visit to an explicit one that only ends by the
    /// explicit rules. Invariant: `drag_scrollback_splits ⊆
    /// scrollback_splits`, maintained by `set_scrollback_in` (any transition
    /// through the sole mutator clears the marker; the drag path re-marks
    /// afterwards).
    drag_scrollback_splits: std::collections::HashSet<LeafId>,
}

impl TerminalBuffer {
    /// A freshly opened/attached terminal buffer. Every split showing it starts
    /// live (the scrollback set is empty).
    pub fn new_live(terminal_id: crate::services::terminal::TerminalId) -> Self {
        Self {
            terminal_id,
            scrollback_splits: std::collections::HashSet::new(),
            drag_scrollback_splits: std::collections::HashSet::new(),
        }
    }

    /// Whether `split` is viewing this terminal in read-only scrollback.
    pub fn is_scrollback_in(&self, split: LeafId) -> bool {
        self.scrollback_splits.contains(&split)
    }

    /// Whether `split`'s scrollback visit is implicit (drag-initiated).
    pub fn is_drag_scrollback_in(&self, split: LeafId) -> bool {
        self.drag_scrollback_splits.contains(&split)
    }

    /// Record `split`'s live↔scrollback edge for this terminal: `true` adds it
    /// to the scrollback set, `false` removes it (back to live). Sole mutator,
    /// reached via [`Window::set_split_terminal_scrollback`]. Every transition
    /// clears the implicit (drag-initiated) marker: leaving scrollback ends
    /// the visit, and an explicit (re-)entry downgrades an implicit one —
    /// only `begin_terminal_grid_selection` re-marks, after calling this.
    fn set_scrollback_in(&mut self, split: LeafId, scrollback: bool) {
        if scrollback {
            self.scrollback_splits.insert(split);
        } else {
            self.scrollback_splits.remove(&split);
        }
        self.drag_scrollback_splits.remove(&split);
    }

    /// Mark or unmark `split`'s scrollback visit as implicit (drag-initiated).
    /// Marking a split that isn't in scrollback is a no-op, preserving the
    /// subset invariant.
    fn set_drag_scrollback_in(&mut self, split: LeafId, drag: bool) {
        if drag && self.scrollback_splits.contains(&split) {
            self.drag_scrollback_splits.insert(split);
        } else if !drag {
            self.drag_scrollback_splits.remove(&split);
        }
    }

    /// Drop `split` from this terminal's scrollback set (split closed / no
    /// longer shows this terminal), reverting it to the live default.
    fn forget_split(&mut self, split: LeafId) {
        self.scrollback_splits.remove(&split);
        self.drag_scrollback_splits.remove(&split);
    }
}

/// Scroll one view of a buffer by `delta` lines (negative = up, positive =
/// down) — the body of [`Window::scroll_split_by_lines`]. After scrolling,
/// skips ensure_visible and snaps the viewport top to a fold boundary if the
/// new top byte landed inside a collapsed fold.
fn scroll_view_by_lines(
    state: &mut crate::state::EditorState,
    view_state: &mut crate::view::split::BufferViewState,
    delta: i32,
) {
    let top_byte_before = view_state.viewport.top_byte();
    if let Some(rows) = flat_scroll_rows(view_state, state) {
        view_state
            .viewport
            .scroll_flat_rows(&rows, &state.buffer, delta as isize);
        view_state.viewport.set_skip_ensure_visible();
        return;
    }
    let soft_breaks = state.collect_soft_break_positions(view_state.is_page_view());
    let virtual_lines = state.collect_virtual_line_positions(view_state.is_page_view());
    // Resolved before the mutable buffer borrow below: the
    // row-space path needs only `&Buffer`.
    let scroll_geometry = wrap_scroll_geometry(view_state, state);
    let hidden_ranges = collapsed_hidden_ranges(view_state, state);
    if let Some(geometry) = scroll_geometry {
        // Row arithmetic off the wrap index: no text is read, so a
        // wheel event on a file that is one enormous line costs the
        // same as on any other. The byte-walking fallback below only
        // runs before the index has been built for this geometry.
        let index = state
            .wrap_indices
            .get(&geometry)
            .expect("geometry resolved from a built index");
        view_state
            .viewport
            .scroll_visual_rows(index, &state.buffer, delta as isize);
    } else if delta < 0 {
        let lines_to_scroll = delta.unsigned_abs() as usize;
        view_state.viewport.scroll_up(
            &mut state.buffer,
            &soft_breaks,
            &virtual_lines,
            &hidden_ranges,
            lines_to_scroll,
        );
    } else {
        let lines_to_scroll = delta as usize;
        view_state.viewport.scroll_down(
            &mut state.buffer,
            &soft_breaks,
            &virtual_lines,
            &hidden_ranges,
            lines_to_scroll,
        );
    }
    view_state.viewport.set_skip_ensure_visible();

    let buffer = &mut state.buffer;
    // Resolved first, from the folds and viewport as they are;
    // the viewport is written after.
    let snap_to = (!view_state.folds.is_empty())
        .then(|| {
            let top_line = buffer.get_line_number(view_state.viewport.top_byte());
            let range = view_state
                .folds
                .resolved_ranges(buffer, &state.marker_list)
                .into_iter()
                .find(|r| top_line >= r.start_line && top_line <= r.end_line)?;
            let target_line = if delta >= 0 {
                range.end_line.saturating_add(1)
            } else {
                range.header_line
            };
            Some(
                buffer
                    .line_start_offset(target_line)
                    .unwrap_or_else(|| buffer.len()),
            )
        })
        .flatten();
    if let Some(target_byte) = snap_to {
        view_state.viewport.set_top_byte(target_byte);
        view_state.viewport.set_top_view_line_offset(0);
    }
    tracing::trace!(
        "scroll_split_by_lines: delta={}, top_byte {} -> {}",
        delta,
        top_byte_before,
        view_state.viewport.top_byte()
    );
}

/// An LSP completion candidate together with the server that offered it.
///
/// A language can be served by several servers at once and their results
/// are merged into one popup, so a candidate on its own is not enough to
/// act on: `CompletionItem::data` is an opaque handle that only its own
/// server can interpret, and `completionItem/resolve` — the request that
/// supplies auto-imports for servers that defer them — is meaningless when
/// sent anywhere else. Keeping the origin next to the item makes "which
/// server does this belong to?" answerable wherever the candidate travels.
#[derive(Clone, Debug, PartialEq)]
pub struct LspCompletionCandidate {
    /// What this candidate is: the response it came in and its place in
    /// it (`lsp:<response>:<ordinal>`). **The server's identity for it, not
    /// the popup's**: filtering and re-ranking move a candidate's row, and
    /// labels repeat (one `HashMap` per crate that exports one), so neither
    /// the row's position nor its label names it. The response number keeps
    /// a re-request for an incomplete list from reusing a position.
    pub id: String,
    /// The candidate as the server sent it.
    pub item: lsp_types::CompletionItem,

    /// `LspHandle::id()` of the server that offered `item`, or `None` for
    /// candidates that came from no server (injected directly in tests).
    pub server: Option<u64>,
}

impl LspCompletionCandidate {
    /// A candidate with no server behind it — nothing can be resolved
    /// against a server that doesn't exist.
    pub fn unattributed(id: String, item: lsp_types::CompletionItem) -> Self {
        Self {
            id,
            item,
            server: None,
        }
    }
}

/// A file a workspace listed that exists but failed to open on restore —
/// see [`Window::unopened_files`].
#[derive(Debug, Clone)]
pub struct UnopenedFile {
    /// The path as the workspace recorded it: relative to the window's root
    /// for a file under it, absolute for an external file.
    pub path: PathBuf,
    /// Whether a split listed it as a tab.
    pub in_tabs: bool,
    /// Whether the workspace listed it under `external_files`.
    pub external: bool,
    /// Its saved cursor and scroll state, carried through unchanged.
    pub state: Option<crate::workspace::SerializedFileState>,
}

pub struct Window {
    /// Its identity: its workspace's durable `stable_id` (`ws-…`), minted
    /// once when the workspace is created (by the caller, before the
    /// window is built: the workspace server adopts the workspace under
    /// it) and kept across restarts and relabels. Keys this workspace's
    /// on-disk snapshot (`workspaces/<root>.<id>.json`) and its recovery
    /// entries.
    pub id: WindowId,

    /// Whether this is the base window: the one the editor started with
    /// at its launch directory when no workspace of that directory was
    /// kept.
    pub base: bool,

    /// The connection this workspace acts through: where it acts, whether it
    /// may (`workspace_trust`), with what env, and what keeps the carrier alive.
    /// Shared with the registry, never with another window (issue #2280); that
    /// is why it is here and not in the `Clone` `WindowResources`.
    connection: std::sync::Arc<crate::services::authority::Connection>,

    /// User-visible label. Defaults to the basename of `root` (or
    /// "main" when the root is the original process cwd). Not
    /// required to be unique.
    pub label: String,

    /// When this window was last brought to the foreground, in Unix epoch
    /// milliseconds. Seeded at construction (a window is created *because*
    /// you are going to it) and re-stamped by `set_active_window`.
    ///
    /// Persisted through [`Workspace::last_focused_at`], which is what
    /// Orchestrator mode reads at boot to reopen the workspace you were
    /// last in. Deliberately not touched by the temporary retargeting in
    /// `with_window_retargeted` — that borrows the active pointer to run
    /// something against another window and puts it straight back, which
    /// is not the user going anywhere.
    pub last_focused_at: u64,

    /// Whether this window ever adopted an on-disk workspace snapshot.
    ///
    /// Set by `apply_workspace_layout`, which is the one door every
    /// restore path goes through. It answers the single question the
    /// issue-#2027 save guard could not: an all-virtual snapshot from a
    /// window that *did* restore is the user having closed everything
    /// and must be written; the same snapshot from a window that never
    /// restored is a shell that never held the real content and must
    /// not overwrite it. Both look identical without this.
    pub workspace_restored: bool,

    /// Canonical absolute path of the project root. Read-only after
    /// construction; closing a window and creating a new one is the
    /// way to "rename" the root.
    pub root: PathBuf,

    /// Files this window's workspace listed that exist but could not be
    /// opened this session (a permission blip, an I/O error, a path briefly
    /// shadowed by a directory). The snapshot is built from the live
    /// buffers, so without these a save would write each file's place away
    /// for good (#3532); `capture_workspace` writes them back instead. A
    /// file that is gone from disk is not listed: dropping it is right. One
    /// leaves the list when the window opens it.
    pub unopened_files: Vec<UnopenedFile>,

    /// A file is being opened by going to a definition: nobody is asked to
    /// trust its project ([`WorkspaceTrust::opened`]).
    ///
    /// [`WorkspaceTrust::opened`]: crate::services::workspace_trust::WorkspaceTrust::opened
    pub(crate) following_definition: bool,

    /// Things the user needs told about this window's restore, queued by
    /// `restore_unnamed_buffers` and shown by `log_restore_summary`.
    ///
    /// The summary sets the status bar last, so a message set during the
    /// restore itself is overwritten by "Restored N buffer(s)" — which is
    /// how a half-recovered buffer came back looking ordinary. Queued here,
    /// the warning is what the user is left looking at.
    pub recovery_notices: Vec<String>,

    /// File-explorer view (expansion, scroll, selection). `None`
    /// means "never opened" — the caller rebuilds at `root` on first
    /// toggle. Each window has its own view; switching windows shows
    /// the new window's tree (or none, if it hasn't been opened yet).
    pub file_explorer: Option<FileTreeView>,

    /// LSP manager (running language servers, configs, per-language
    /// root URIs). Each window owns its own LSP set, rooted at its
    /// project root; inactive windows' servers remain running in the
    /// background — that's the warm-LSP property the design's
    /// trade-off discussion calls out as a memory cost worth paying
    /// so dive-back is instant.
    ///
    /// `None` means "this window has never spawned any LSP"; the
    /// next LSP feature trigger will lazily create one.
    /// This window's language-server manager. Every window owns one,
    /// built in [`Window::new`] rooted at the window's project root —
    /// there is no "window without a manager" state (that was the
    /// "No LSP manager available" bug). Servers are still spawned
    /// lazily on demand; an idle window's manager holds only config.
    pub lsp: LspManager,

    /// Utility-dock panel-id → buffer-id occupancy. Each window
    /// gets its own dock — when one window has the search panel
    /// claimed and the user dives elsewhere, the new window starts
    /// with an empty dock and rebuilds on demand.
    pub panel_ids: HashMap<String, BufferId>,

    /// Buffers attached to this window. Each window owns its
    /// `EditorState`s outright; closing the window drops them.
    /// Opening the same file in two windows produces two independent
    /// buffers.
    pub buffers: WindowBuffers,

    /// Per-buffer metadata (display name, file path / LSP URI,
    /// virtual-buffer mode, read-only flag, LSP-opened set, preview
    /// flag, etc.) for the buffers in `Window.buffers`. Lives next
    /// to the buffer storage it describes; closing a window drops
    /// every metadata entry along with the buffers themselves.
    pub buffer_metadata: HashMap<BufferId, crate::app::types::BufferMetadata>,

    /// Per-buffer undo/redo event log. Lives next to `buffers`
    /// because undo history is buffer-scoped — closing a window
    /// drops the buffer and its log together.
    pub event_logs: HashMap<BufferId, crate::model::event::EventLog>,

    /// File buffers restored as **empty placeholders** because this window's
    /// authority is remote: reading their content synchronously during restore
    /// would freeze the single-threaded editor loop over a slow link. The editor
    /// drains this each tick, reads each file off-loop, and fills the buffer via
    /// `AsyncMessage::RemoteBufferContentLoaded`. Always empty for local windows.
    pub(crate) pending_content_load: Vec<(BufferId, PathBuf)>,

    /// Status message (shown in this window's status bar). Per-window
    /// because each window has its own context — a save in window A
    /// shouldn't flash a status message into window B's UI. Only the
    /// active window's chrome renders, so background-window status
    /// messages are naturally invisible.
    pub status_message: Option<String>,

    /// Plugin-provided status message (displayed alongside the core
    /// status, also per-window).
    pub plugin_status_message: Option<String>,

    /// Active prompt (minibuffer) for this window. Each window can
    /// have its own prompt mid-flight; switching windows preserves
    /// each window's prompt state independently.
    pub prompt: Option<crate::view::prompt::Prompt>,

    /// Per-window async bridge — the (Sender, Receiver) pair the
    /// LSP manager (and per-window terminal/file-explorer tasks
    /// once they migrate) uses to deliver async responses back to
    /// the main loop. Each window owns its own channel so cleanup
    /// on `closeWindow` is automatic (the receiver drops, senders
    /// error and stop). Editor-global async messages (plugin
    /// runtime callbacks, file-open dialog) flow through
    /// `Editor.async_bridge` instead.
    pub bridge: crate::services::async_bridge::AsyncBridge,

    // ---- LSP request-tracking state (moved from Editor in Step 0k) ----
    /// Per-window LSP request-id allocator. Each window's LspManager
    /// talks to its own server connections, and each connection only
    /// requires per-connection request-id uniqueness — no global
    /// namespace needed. Starts at 0 per window.
    pub next_lsp_request_id: u64,

    /// In-flight LSP completion requests, each mapped to the server it was
    /// sent to (`LspHandle::id()`). A language can be served by several
    /// servers at once and every one of them gets its own request, so the
    /// map is what tells a response which server produced it — the
    /// candidates it carries are only resolvable against that server.
    pub pending_completion_requests: std::collections::HashMap<u64, u64>,

    /// Original LSP completion candidates (for type-to-filter), merged
    /// from every server that answered.
    pub completion_items: Option<Vec<LspCompletionCandidate>>,
    /// Completion responses merged into `completion_items` so far; numbers
    /// each response for its candidates' ids (`LspCompletionCandidate::id`).
    pub completion_responses: u64,

    /// The candidate behind each *LSP row* of the completion popup
    /// currently on screen, in row order. Rows past the end of this vector
    /// are buffer-word candidates, which have no LSP item behind them.
    ///
    /// Written only by `Editor::build_completion_popup_rows`, from the same
    /// filtered list it converts into popup rows — so "popup row N" and
    /// "entry N here" are the same candidate by construction. The accept
    /// path needs that identity because completion *labels* are not
    /// unique: with auto-import candidates advertised (#2603) a server
    /// offers one `HashMap` row per crate exporting one, each with a
    /// different `use` line.
    pub completion_popup_lsp_items: Vec<LspCompletionCandidate>,

    /// Id of the in-flight `completionItem/resolve` request, if any. Only
    /// the answer to *that* request may edit the buffer: a late reply to a
    /// resolve the user has already moved past would apply an import for a
    /// candidate that is no longer the accepted one.
    pub pending_completion_resolve_request: Option<u64>,

    /// Scheduled completion-trigger time (debounced quick-suggestions).
    pub scheduled_completion_trigger: Option<std::time::Instant>,

    /// Dabbrev cycling state (Alt+/ session).
    pub dabbrev_state: Option<crate::app::DabbrevCycleState>,

    /// Pending LSP go-to-definition request id.
    pub pending_goto_definition_request: Option<u64>,

    /// Pending LSP find-references request id and the symbol name.
    pub pending_references_request: Option<u64>,
    pub pending_references_symbol: String,

    /// Pending LSP go-to-implementation request id and the symbol name.
    pub pending_implementation_request: Option<u64>,
    pub pending_implementation_symbol: String,

    /// Pending LSP signature-help request id.
    pub pending_signature_help_request: Option<u64>,

    /// Pending LSP code-actions request ids and per-request server-name
    /// attribution + the selected-from list.
    pub pending_code_actions_requests: std::collections::HashSet<u64>,
    pub pending_code_actions_server_names: std::collections::HashMap<u64, String>,
    pub pending_code_actions: Option<Vec<(String, lsp_types::CodeActionOrCommand)>>,

    /// Pending inlay-hints requests keyed by request id.
    pub(crate) pending_inlay_hints_requests:
        std::collections::HashMap<u64, crate::app::InlayHintsRequest>,

    /// Pending folding-range requests + per-buffer in-flight tracking + debounce.
    pub(crate) pending_folding_range_requests:
        std::collections::HashMap<u64, crate::app::FoldingRangeRequest>,
    pub folding_ranges_in_flight: std::collections::HashMap<BufferId, (u64, u64)>,
    pub folding_ranges_debounce: std::collections::HashMap<BufferId, std::time::Instant>,

    /// Pending semantic-tokens-full requests + per-buffer in-flight tracking +
    /// the next-allowed-refresh debounce.
    pub(crate) pending_semantic_token_requests:
        std::collections::HashMap<u64, crate::app::SemanticTokenFullRequest>,
    pub(crate) semantic_tokens_in_flight:
        std::collections::HashMap<BufferId, (u64, u64, crate::app::SemanticTokensFullRequestKind)>,
    pub semantic_tokens_full_debounce: std::collections::HashMap<BufferId, std::time::Instant>,

    /// Pending semantic-tokens-range requests + per-buffer in-flight,
    /// last-request, and last-applied tracking.
    pub(crate) pending_semantic_token_range_requests:
        std::collections::HashMap<u64, crate::app::SemanticTokenRangeRequest>,
    pub semantic_tokens_range_in_flight:
        std::collections::HashMap<BufferId, (u64, usize, usize, u64)>,
    pub semantic_tokens_range_last_request:
        std::collections::HashMap<BufferId, (usize, usize, u64, std::time::Instant)>,
    pub semantic_tokens_range_applied: std::collections::HashMap<BufferId, (usize, usize, u64)>,

    /// Back/forward navigation stack (cursor jumps, file switches)
    /// scoped to this window. Each window has its own history so
    /// switching windows doesn't pollute the other window's
    /// back-stack — diving back into a window resumes navigation
    /// where you left it.
    pub position_history: crate::input::position_history::PositionHistory,

    /// `true` while a back/forward jump is in progress. Suppresses
    /// `track_cursor_movement` from recording the jump itself as a
    /// new entry. Per-window so windows don't fight over the flag
    /// during cross-window orchestration.
    pub in_navigation: bool,

    /// One-shot suppression of position-history recording for the
    /// next buffer-switch (used by file-open paths that don't want
    /// to leave a trail entry for the about-to-be-loaded file).
    pub suppress_position_history_once: bool,

    /// Bookmarks (single-char register → buffer + byte position) for
    /// this window. Bookmarks point at this window's buffers and
    /// follow the window across `setActiveWindow` switches — every
    /// window has its own register set.
    pub(crate) bookmarks: crate::app::bookmarks::BookmarkState,

    /// Files recently closed in this window, most recent first, for
    /// "Recent Files". Per window so it offers this workspace's
    /// files only; persisted with the workspace.
    pub(crate) closed_files: crate::app::closed_files::ClosedFiles,

    /// Composite buffers in this window (separate from regular
    /// buffers). These display multiple source buffers in a single
    /// tab — Live Grep results, References, Diagnostics list,
    /// etc. Owned per-window so the panel state follows the window
    /// that opened it.
    pub composite_buffers: HashMap<BufferId, crate::model::composite_buffer::CompositeBuffer>,

    /// Per-split view state for composite buffers in this window.
    /// Keyed by (split_id, buffer_id) — each split that hosts a
    /// composite buffer gets its own scroll-row tracking.
    pub composite_view_states:
        HashMap<(LeafId, BufferId), crate::view::composite_view::CompositeViewState>,

    /// Grouped `SplitNode` subtrees for this window, keyed by their
    /// `LeafId` (which is what `TabTarget::Group(leaf_id)`
    /// references). Each entry is a `SplitNode::Grouped` node
    /// holding the layout for one buffer group (Live Grep, References,
    /// Diagnostics, etc.). These subtrees are NOT part of the main
    /// split tree — they live here and are dispatched to at render
    /// time when the current split's active target is a `Group`.
    /// Per-window because a buffer-group panel belongs to the window
    /// that opened it.
    pub grouped_subtrees: HashMap<LeafId, crate::view::split::SplitNode>,

    /// Terminal subsystem (PTY processes + render-state grids) for
    /// this window. Owned per-window so closing a window joins its
    /// PTY threads — no orphan agents survive a `closeWindow`.
    pub terminal_manager: crate::services::terminal::TerminalManager,

    /// Per-terminal-buffer editor state, keyed by buffer id and scoped to
    /// this window: the PTY id feeding the buffer plus its remembered
    /// live/scrollback interaction mode. See [`TerminalBuffer`].
    pub terminal_buffers: HashMap<BufferId, TerminalBuffer>,

    /// Backing files for terminal buffers (the rendered visible-screen
    /// + scrollback content the buffer actually displays).
    pub terminal_backing_files: HashMap<crate::services::terminal::TerminalId, std::path::PathBuf>,

    /// Raw log files for terminal buffers (the unfiltered byte stream
    /// from the PTY, used for replay / save-history).
    pub terminal_log_files: HashMap<crate::services::terminal::TerminalId, std::path::PathBuf>,

    /// Terminal buffers whose tab title was set explicitly (plugin- or
    /// command-derived). These are excluded from foreground-process
    /// auto-naming so a program running inside doesn't clobber the chosen
    /// title; an OSC title emitted by the program still takes precedence.
    pub terminal_explicit_titles: std::collections::HashSet<BufferId>,
    /// Terminals opened on this computer in a window whose own terminals run
    /// elsewhere (a plugin's `createTerminal({ local: true })` in an SSH or
    /// container window). A restart starts them here again, a reconnect or an
    /// authority change leaves them be, and while their window's terminals
    /// run elsewhere their tab names say `(local)`.
    pub local_terminals: std::collections::HashSet<BufferId>,

    /// Last time foreground-process names were polled for terminal tab
    /// auto-naming. Throttles the `tcgetpgrp` + `/proc` reads to roughly
    /// once a second rather than every frame. `None` until the first poll.
    pub(crate) terminal_fg_poll_at: Option<std::time::Instant>,

    /// Cached foreground-process name per terminal buffer, refreshed on the
    /// [`FG_POLL_INTERVAL`] poll. Present means a name was read; absent
    /// means none was available (so callers fall back to the OSC title or
    /// default). Applied to the tab every frame so the title stays put
    /// between polls without re-running the syscall.
    pub(crate) terminal_fg_cache: HashMap<BufferId, String>,

    /// Plugin-managed per-window state. Outer key is plugin name,
    /// inner is the plugin-defined key. Read via
    /// `editor.getWindowState(key)` and written via
    /// `editor.setWindowState(key, value)`. Persisted to the
    /// orchestrator's global `windows.json` under the platform
    /// data dir so it survives editor restarts.
    pub plugin_state: HashMap<String, HashMap<String, serde_json::Value>>,

    /// Declarative spec for *how to rebuild this workspace's backend* — the
    /// persisted source of truth behind the live `resources.authority`. Set
    /// when an authority is installed for the workspace (`setAuthority` →
    /// `Plugin`, born-attached remote → `RemoteAgent`, new local → `Local`)
    /// and round-tripped through the workspace's workspace file so a restart /
    /// relaunch can reconnect the backend rather than degrade it to local.
    /// `Local` (the default) for an ordinary host-local workspace. A workspace
    /// whose spec is remote but whose live `authority` is local is *dormant*
    /// — disconnected, awaiting reconnect. See
    /// `docs/internal/PER_SESSION_BACKENDS_DESIGN.md`.
    pub authority_spec: crate::services::authority::SessionAuthoritySpec,

    /// Error from the most recent failed *reconnect* of this dormant remote
    /// workspace (the dive-triggered `bring_dormant_remote_online`
    /// path). `Some` drives the status-bar remote indicator into `FailedAttach`
    /// for this window — a persistent, per-window signal that survives until the
    /// next successful reconnect (cleared on success / on a fresh reconnect
    /// attempt) or the user dismisses it. Per-window rather than the editor-wide
    /// `remote_indicator_override` (which the devcontainer plugin owns) so a
    /// failed SSH/kube reconnect on one workspace can't bleed its error onto
    /// another window's indicator.
    pub remote_reconnect_error: Option<String>,

    /// Each pane's leaf handle, by the pane: the factory the description
    /// mounts its content and its bars by, and the view of the rows its
    /// last text pass drew that the content leaf's `text_byte_at` and the
    /// keyboard's visual-line motion read (`view::shell::buffer_host`). One
    /// handle per pane for as long as the pane exists, so the leaf is never
    /// replaced (design §3.7.1).
    pub(crate) panes: HashMap<LeafId, crate::view::shell::buffer_host::PaneHandle>,
    /// One reveal handle per pane's tab strip, for as long as the pane
    /// exists — an `Anchor` binds to its element on mount, so a fresh one
    /// each frame would bind to nothing.
    ///
    /// This is what is left of `tab_scroll_offset` as a live mechanism: the
    /// window's position is the window's, and the editor's only say is which
    /// tab to show. `RefCell` because `pane_strips` builds the description
    /// from `&self`, the same reason `Editor::prose_reveal` is one.
    pub(crate) tab_reveal:
        std::cell::RefCell<HashMap<LeafId, std::rc::Rc<fresh_ui::behavior::Anchor>>>,

    /// Per-window editor-chrome layout cache: status bar, menu,
    /// popups, prompt overlay, full-frame cell-theme map. Each
    /// window has its own status bar / prompt / popup state, so the
    /// cache is per-window. Repopulated by the renderer for the
    /// active window every frame.
    pub(crate) chrome_layout: ChromeLayout,

    /// Last-known terminal screen dimensions, mirrored from
    /// `Editor::terminal_width` / `Editor::terminal_height` whenever
    /// `Editor::resize` loops over windows. Per-window because
    /// `Window::resize_visible_terminals` and other per-window resize
    /// logic need the screen size without reaching back to `Editor`.
    pub(crate) terminal_width: u16,
    pub(crate) terminal_height: u16,

    /// Effective width (cols) of the editor-global left dock, pushed
    /// down by `Editor::relayout` (the single layout funnel). Mirrored
    /// here — like `terminal_width` — so per-window terminal sizing
    /// (`resize_visible_terminals`) can subtract the dock without
    /// reaching back to `Editor`. `0` when no dock is shown. This is a
    /// derived cache, never a source of truth: `Editor::dock` owns the
    /// real placement and `relayout` recomputes this from it.
    pub(crate) dock_cols: u16,

    /// Where the last layout put this window's panes.
    ///
    /// **A record from layout, not of a paint.** The painter records nothing
    /// a layout could answer (the E.1 rule); this is the layout's own answer,
    /// kept for the callers that ask *between* frames — a terminal's PTY
    /// sized to its pane, a tab strip's width, the plugin snapshot, the pane
    /// beside this one — which cannot read the shell tree themselves: it is
    /// the editor's, it describes only the active window, and a frame may be
    /// holding it. Every layout that places this window's panes writes it:
    /// `Editor::render`, `Editor::recompute_layout`,
    /// `Editor::refresh_pane_rects`, and the layout funnel
    /// (`Editor::push_layout_geometry`), which lays the active window's frame
    /// out and every other window's grid offscreen before anything reads
    /// them. Read through [`Self::visible_panes`] or [`Self::pane_rects`].
    ///
    /// Empty until the first layout. `Editor::with_options` runs one, so a
    /// window that exists has been laid out at least once.
    pub(crate) pane_rects: crate::view::shell::geometry::PaneRects,

    /// The size the frame last gave each pane's terminal, by (pane,
    /// terminal buffer): see `Window::fit_terminals_to_panes`. Only ever
    /// compared with the frame's own next layout, never with the PTY.
    pub(crate) frame_fitted_terminals:
        std::collections::HashMap<(crate::model::event::LeafId, BufferId), (u16, u16)>,

    /// Editor-global resources shared by `Arc` clone (config, theme
    /// registry, keybindings, command registry, filesystem authority,
    /// the buffer-id allocator, …). See [`WindowResources`] for the
    /// full inventory and rationale.
    pub(crate) resources: WindowResources,

    /// Buffer currently opened in "preview" (ephemeral) mode, together
    /// with the split (pane) it lives in. At most one preview exists
    /// per window. Pre Step-0 this lived on `Editor`; moved here so
    /// preview tracking follows the window's other view-state.
    ///
    /// This is the **single source of truth** for preview state: a buffer is
    /// "the preview" iff this tuple is `Some` and points at it
    /// ([`Window::is_buffer_preview`]). At most one preview exists editor-wide,
    /// so the "two previews" / "orphan preview flag" states are unrepresentable.
    ///
    /// Invariants:
    /// - The preview is anchored to the split it was opened in.
    /// - Cleared when the buffer is closed or promoted. Promotion fires the
    ///   deferred `after_file_open` hook (see `promote_buffer_from_preview`).
    pub preview: Option<(LeafId, BufferId)>,

    /// Path-link currently highlighted under a Ctrl+hover over the live
    /// terminal grid. `Some` means the renderer underlines the given grid row
    /// columns to signal it's clickable. Cleared when Ctrl is released or the
    /// pointer leaves a resolvable path. See [`TerminalLinkHover`].
    pub terminal_link_hover: Option<TerminalLinkHover>,

    /// Track which byte ranges have been seen per buffer (for the
    /// `lines_changed` plugin-hook optimisation). Keyed by `BufferId`,
    /// follows the buffers onto Window.
    pub seen_byte_ranges: HashMap<BufferId, std::collections::HashSet<(usize, usize)>>,

    /// Previous viewport states for `viewport_changed` hook detection.
    /// Stores `(buffer, top_byte, width, height)` from the end of the last
    /// render frame. Keyed by `LeafId`, per-window because the splits
    /// it tracks are per-window.
    pub previous_viewports: HashMap<LeafId, (BufferId, usize, u16, u16)>,

    /// Whether scroll syncing applies to splits showing the same
    /// buffer. Per-window UX toggle.
    pub same_buffer_scroll_sync: bool,

    /// The focused pane and the column its partners were last given after a
    /// frame's layout (`sync_left_column_after_layout`), so that column is
    /// not copied again: a partner that cannot scroll that far would be
    /// pushed out and pulled back on every frame. Cleared when a group is
    /// created, so a new partner gets the column.
    pub(crate) last_horizontal_sync: Option<(LeafId, usize)>,

    /// A pane scrolled by the pointer (wheel, scrollbar) since the last
    /// frame's scroll sync. It drives that sync instead of the focused pane:
    /// the wheel scrolls the pane under the pointer, and syncing from the
    /// focused partner instead put the scrolled pane straight back.
    pub(crate) scroll_sync_driver: Option<LeafId>,

    /// Per-window interactive search-and-replace session state.
    /// Drives the F+y/n/!/q UX during `replace_in_buffer` /
    /// `replace_all`. Per-window because the search target buffer
    /// and the visible matches are window-scoped.
    pub(crate) interactive_replace_state: Option<crate::app::types::InteractiveReplaceState>,

    /// Cross-split scroll-sync manager for side-by-side diff views.
    /// Per-window because the splits it pairs are per-window.
    pub scroll_sync_manager: crate::view::scroll_sync::ScrollSyncManager,

    /// Whether the file-explorer panel is visible in this window.
    pub file_explorer_visible: bool,

    /// Whether the user's own close is what hid the explorer (see
    /// `FileExplorerState::closed_by_user`). Set and cleared by
    /// `Editor::toggle_file_explorer`; saved only while the explorer is
    /// hidden, so any later open forgets it.
    pub file_explorer_closed_by_user: bool,

    /// Whether a file-explorer rebuild is in flight (debounce flag).
    pub file_explorer_sync_in_progress: bool,

    /// Path an expand-to-path request named while
    /// `file_explorer_sync_in_progress` was already set. Replayed when the
    /// in-flight expand lands, so an open that overlaps an earlier one still
    /// reaches the tree (issue #2988).
    pub file_explorer_sync_deferred: Option<PathBuf>,

    /// Width of the file-explorer panel.
    pub file_explorer_width: crate::config::ExplorerWidth,

    /// Side (left/right) the file-explorer panel docks on.
    pub file_explorer_side: crate::config::FileExplorerSide,

    /// Pending toggles for show-hidden/show-gitignored that apply on
    /// the next file-explorer rebuild.
    pub pending_file_explorer_show_hidden: Option<bool>,
    pub pending_file_explorer_show_gitignored: Option<bool>,

    /// Decorations supplied by plugins for the file explorer (badges,
    /// status icons, etc.) keyed by absolute path.
    pub file_explorer_decorations:
        HashMap<String, Vec<crate::view::file_tree::FileExplorerDecoration>>,

    /// Compiled decoration lookup cache invalidated when
    /// `file_explorer_decorations` changes. Shared with the explorer's
    /// window, which describes its rows at layout; a rebuild replaces it.
    pub file_explorer_decoration_cache:
        std::rc::Rc<crate::view::file_tree::FileExplorerDecorationCache>,

    /// The file explorer's window, as its page keys ask it: how far a page
    /// is, which the list that draws the tree records at layout.
    pub(crate) file_explorer_pager: std::rc::Rc<fresh_ui::behavior::Pager>,

    /// Slot overrides supplied by plugins for the file explorer keyed by
    /// namespace. These are additive overrides: unspecified fields continue to
    /// fall back to compatibility providers.
    pub file_explorer_slot_overrides:
        HashMap<String, Vec<fresh_core::file_explorer::FileExplorerSlotEntry>>,

    /// Compiled slot-override lookup cache invalidated when
    /// `file_explorer_slot_overrides` changes. Shared the same way.
    pub file_explorer_slot_override_cache:
        std::rc::Rc<crate::view::file_tree::FileExplorerSlotOverrideCache>,

    /// Hover-popup correlation state (which buffer / cursor a hover
    /// request was issued from). Per-window because hover requests
    /// route through the active window's LSP.
    pub(crate) hover: crate::app::hover::HoverState,

    /// Active find-in-buffer search session (if any).
    pub(crate) search_state: Option<crate::app::types::SearchState>,

    /// Overlay namespace used for search-result highlights. Per-window
    /// because the overlays it scopes are per-buffer (per-window).
    pub search_namespace: crate::view::overlay::OverlayNamespace,

    /// Overlay namespace for the one *current* search match (the match
    /// Find Next landed on, or the one Query Replace is asking about).
    /// Kept apart from `search_namespace` because that namespace's overlay
    /// markers are the source of truth for match positions.
    pub search_current_namespace: crate::view::overlay::OverlayNamespace,

    /// Range that should be reused when the next search is confirmed
    /// (e.g. after the user picks a hit in the search overlay).
    pub pending_search_range: Option<std::ops::Range<usize>>,

    /// Overlay-preview state used by the floating-prompt preview pane
    /// when it's showing a buffer view.
    pub overlay_preview_state: Option<crate::app::types::OverlayPreviewState>,

    /// Cursor-position snapshot captured when the user opens the
    /// goto-line prompt, restored on Esc.
    pub(crate) goto_line_preview: Option<crate::app::GotoLinePreviewSnapshot>,

    /// Pending plugin-issued prompt callback id (used by
    /// `editor.startPrompt` to deliver the prompt result back).
    pub pending_async_prompt_callback: Option<fresh_core::api::JsCallbackId>,

    /// Pending `editor.pickFile` callback id. While set, the Open File
    /// browser delivers the confirmed path here instead of opening it.
    pub pending_file_pick_callback: Option<fresh_core::api::JsCallbackId>,

    /// Buffer ids the user picked "save before quit" for via the
    /// modified-buffers prompt; consumed in order on quit.
    pub pending_quit_unnamed_save: Vec<BufferId>,

    /// Per-window search UX toggles. Each window has its own search
    /// session, so these flags follow the search state.
    pub search_case_sensitive: bool,
    pub search_whole_word: bool,
    pub search_use_regex: bool,
    pub search_confirm_each: bool,

    /// Scheduled (debounced) per-buffer LSP feature requests for the
    /// active window's LSP. Per-window because the LSP they target is
    /// per-window (Step 0k).
    pub scheduled_diagnostic_pull: Option<(BufferId, std::time::Instant)>,
    /// Backoff for [`Window::resync_desynced_lsp_documents`], per server:
    /// grows while resends to that server keep failing, so a server that
    /// never takes them is not retried on every frame, and does not hold up
    /// repairs for the others (#3794).
    lsp_resync_backoff: LspResyncBackoff,
    pub scheduled_inlay_hints_request: Option<(BufferId, std::time::Instant)>,

    /// LSP languages the user dismissed the "do you want to enable
    /// LSP for this language?" popup for. Per-window because LSP is
    /// per-window — different windows can prompt independently.
    pub user_dismissed_lsp_languages: std::collections::HashSet<String>,

    /// Whether each configured server command resolves on this window's
    /// authority, as last probed: once per command for the status bar, so a
    /// container's `command -v` is not run every frame, and again by the
    /// LSP popup, whose fresh answer replaces it (installing a server and
    /// clicking the pill is how the bar learns of it).
    pub lsp_command_present: std::collections::HashMap<String, bool>,

    /// This window's plugin editor mode (`setEditorMode`, e.g. flash's
    /// label mode). Per-window because such
    /// modes drive affordances that belong to one window's flow. A modal
    /// editing personality that should hold in every window (vi) is the
    /// editor-wide input mode instead (`Editor::input_mode`), which this
    /// outranks in this window.
    pub editor_mode: Option<String>,

    /// Which edit-rule rewrites Enter / Tab / Shift+Tab take: all, except
    /// while `insert_line_below` (vi's `o`) runs its Enter, which opens a
    /// line and must not clear an empty list item. Set around that step only.
    pub edit_rule_reach: fresh_core::edit_rules::RuleReach,

    /// Per-window prompt histories (one ring per `PromptType`). Each
    /// window has its own minibuffer, so each maintains its own
    /// history.
    pub prompt_histories: HashMap<String, crate::input::input_history::InputHistory>,

    /// Buffer id pending close-confirmation prompt resolution.
    /// Per-window because the prompt that produced this is per-window.
    pub pending_close_buffer: Option<BufferId>,

    /// Pluggable completion service that orchestrates this window's
    /// completion providers (dabbrev, buffer words, LSP, plugin
    /// providers). Per-window because the providers it orchestrates
    /// (notably the LSP set) are per-window.
    pub completion_service: crate::services::completion::CompletionService,

    /// Overlay namespace for LSP diagnostic overlays in this window
    /// (filter / bulk-remove key). The diagnostics it scopes are buffer
    /// overlays, and buffers are per-window, so the namespace follows.
    pub lsp_diagnostic_namespace: crate::view::overlay::OverlayNamespace,

    /// Last `result_id` seen per URI *and per server* for incremental
    /// pull diagnostics. Keyed URI → server → result_id. Per-server
    /// because `Diagnostics` is a merged feature: several servers (e.g.
    /// `ruff` + `ty`) can each pull-serve the same URI with their own
    /// independent result-id streams, so a single shared id would send
    /// one server's cursor to another. Per-window because each window has
    /// its own LSP manager.
    pub diagnostic_result_ids: HashMap<String, HashMap<ServerKey, String>>,

    /// `$/progress` token → progress info for this window's LSP servers.
    /// Drives the spinner in the status bar's LSP pill. Per-window
    /// because the LspManager that emits these tokens is per-window.
    pub(crate) lsp_progress: HashMap<String, crate::app::LspProgressInfo>,

    /// Status of each `(language, server_name)` pair attached to this
    /// window's LspManager (running, errored, restarting, …).
    pub lsp_server_statuses:
        HashMap<(String, String), crate::services::async_bridge::LspServerStatus>,

    /// Most recent request timeout per `(language, method)`, so a feature
    /// that came back empty can say *why* it is empty. A request that
    /// expires is delivered to the feature as "no result", which is how
    /// issue #2197 got its "F12 reports No definition found" symptom — the
    /// server never answered at all.
    ///
    /// Keyed by method, and consumed once, because the editor also makes
    /// requests the user did not: without that, a background `inlayHint`
    /// expiring at t=0 would explain a `definition` the server answered
    /// correctly and promptly with `[]` at t=2s.
    pub lsp_request_timeouts: HashMap<(String, String), LspRequestTimeoutRecord>,

    /// Plugin-contributed menu items merged into the LSP-Servers popup
    /// (the one opened by clicking the LSP indicator). Keyed by
    /// `(language, plugin_id)` so each plugin owns its own slice and
    /// can refresh it independently. The items render as an extra
    /// section in `build_and_show_lsp_status_popup` between the
    /// built-in actions and the trailing "View Log / Dismiss" rows.
    /// Selecting one fires `action_popup_result` with `popup_id =
    /// "lsp_status"` and `action_id = "{plugin_id}|{item_id}"` so the
    /// contributing plugin can react.
    ///
    /// See #1941 follow-up "Option B": instead of plugins pushing
    /// their own separate popup (which created the stacked-popup UX
    /// problem), they contribute items into the single LSP-Servers
    /// popup.
    pub lsp_menu_contributions: HashMap<(String, String), Vec<crate::app::LspMenuItem>>,

    /// Recent `window/showMessage` payloads from this window's LSP
    /// servers. Bounded ring (newest entries kept, drops the oldest
    /// when the soft cap is exceeded).
    pub(crate) lsp_window_messages: Vec<crate::app::LspMessageEntry>,

    /// Recent `window/logMessage` payloads from this window's LSP
    /// servers, on the same bounded-ring pattern as `lsp_window_messages`.
    pub(crate) lsp_log_messages: Vec<crate::app::LspMessageEntry>,

    /// Push-model diagnostics keyed by URI, then by server. Each
    /// `publishDiagnostics` from a server replaces that server's slice
    /// for the URI; the merged view is materialised in
    /// `stored_diagnostics`. Each entry carries a byte anchor so its
    /// position tracks edits between re-publishes via `CoordMap` (#2602).
    pub stored_push_diagnostics: HashMap<String, HashMap<ServerKey, Vec<AnchoredDiagnostic>>>,

    /// Pull-model diagnostics (rust-analyzer-style native pull) keyed by
    /// URI, then by server — mirroring `stored_push_diagnostics`.
    /// `Diagnostics` is a merged feature, so multiple servers (e.g.
    /// `ruff` + `ty` for Python) can each pull-serve the same URI; keying
    /// by server keeps their results from clobbering one another (#2615).
    /// Independent of `stored_push_diagnostics`; both are merged into
    /// `stored_diagnostics`. Each entry carries a byte anchor so its
    /// position tracks edits between re-pulls via `CoordMap` (#2602).
    pub stored_pull_diagnostics: HashMap<String, HashMap<ServerKey, Vec<AnchoredDiagnostic>>>,

    /// Merged view of push + pull diagnostics with every position mapped
    /// forward to the buffer's current version, exposed to plugins and read
    /// by hover / the diagnostics panel. Derived — never a source of truth;
    /// `recompute_merged_diagnostics` rebuilds it from the anchored push/pull
    /// stores. `Arc` wrapper so plugin snapshots can hold a refcount-bumped
    /// reference; mutation goes through `Arc::make_mut` (CoW).
    pub stored_diagnostics: Arc<HashMap<String, Vec<lsp_types::Diagnostic>>>,

    /// Per-URI folding ranges from `textDocument/foldingRange`. Same
    /// `Arc` + CoW pattern as `stored_diagnostics` so plugin snapshots
    /// don't pin the underlying map across mutations.
    pub stored_folding_ranges: Arc<HashMap<String, Vec<lsp_types::FoldingRange>>>,

    /// What this window's file explorer follows on disk, through its
    /// workspace server (`Editor::poll_file_tree_changes`). Per-window
    /// because the file tree is per-window.
    pub(crate) explorer_watches: crate::app::file_operations::ExplorerWatches,

    /// Last time this window paced the workspace server's look at its
    /// documents' files.
    pub last_auto_revert_poll: std::time::Instant,

    /// Last time this window's file explorer brought the paths it follows
    /// up to date.
    pub last_file_tree_poll: std::time::Instant,

    /// Whether this window has found the `.git/index` paths to watch.
    pub git_index_resolved: bool,

    /// The `.git/index` paths this window watches for changes (one per
    /// repo; several in a monorepo), as found: submodule and worktree
    /// gitdirs (`.git/modules/<x>/index`) included.
    pub watched_git_indexes: Vec<PathBuf>,

    /// Receiver for the one-shot background git-index resolution (discovering
    /// every repo's `.git/index` to watch, including monorepo sub-repos).
    /// `Some` while that resolution thread is in flight.
    pub pending_git_index_rx: Option<std::sync::mpsc::Receiver<Vec<PathBuf>>>,

    /// Terminals in this window that should not persist to the
    /// workspace file. Plugin-created terminals default to ephemeral;
    /// user-opened terminals are absent and persist as before.
    pub ephemeral_terminals: std::collections::HashSet<crate::services::terminal::TerminalId>,

    /// Argv each terminal was spawned with, when it ran a command other
    /// than the plain shell (e.g. an Orchestrator agent). Captured at spawn
    /// and persisted into the workspace so a restored workspace re-runs the
    /// same command rather than coming back as a bare shell. Terminals
    /// spawned as a plain shell have no entry.
    pub terminal_commands:
        std::collections::HashMap<crate::services::terminal::TerminalId, Vec<String>>,

    /// How each agent terminal rejoins its conversation (the Orchestrator's
    /// `resume`, `resumeRequires` and `relaunch`), persisted as the
    /// workspace's `agent_resume`. See `app/agent_resume.rs`.
    pub terminal_agent_resume: std::collections::HashMap<
        crate::services::terminal::TerminalId,
        crate::workspace::AgentResume,
    >,

    /// Shell terminals restored running their OSC 7577 program; they get
    /// their shell back when it exits.
    pub program_resumed_terminals: std::collections::HashSet<crate::services::terminal::TerminalId>,

    pub program_resume_polled_at: Option<std::time::Instant>,

    /// Terminals whose child was handed a `FRESH_CMD_TOKEN` capability token
    /// (`allowScript`), mapped to the token that terminal's *current*
    /// incarnation carries.
    ///
    /// Membership — not the token value — is what survives a restart: it is
    /// persisted as the workspace's `script_access` flag and re-minted on
    /// restore, because the token table is in-memory and process-global, so
    /// the string a previous run handed out means nothing to this one. The
    /// value is kept so a respawn can revoke the token its predecessor held
    /// instead of leaving it in the table for the life of the process.
    pub terminal_script_tokens:
        std::collections::HashMap<crate::services::terminal::TerminalId, String>,

    /// Terminals whose process has quit while their buffer stayed open,
    /// keyed by that buffer. Everything needed to respawn the same process
    /// in place lives in the record, so a restart doesn't depend on the
    /// terminal-id-keyed maps surviving the teardown. Populated by
    /// `handle_terminal_exited`, consumed by
    /// [`Window::restart_terminal_buffer`], and dropped when the buffer
    /// closes or comes back live.
    pub exited_terminals: HashMap<BufferId, ExitedTerminal>,

    /// Plugin-development workspace per buffer (temp dir + LSP
    /// configuration for plugin buffers). Buffer-keyed and buffers
    /// are per-window, so the workspace map follows.
    pub plugin_dev_workspaces:
        HashMap<BufferId, crate::services::plugins::plugin_dev_workspace::PluginDevWorkspace>,

    /// Per-buffer plugin status-bar token values. Outer key: BufferId;
    /// inner key: "plugin_name:token_name"; inner value: current text
    /// to render. The registry of which tokens exist lives globally on
    /// `Editor.status_bar_token_registry`; this map holds only the
    /// values plugins have pushed for individual buffers.
    pub status_bar_values: HashMap<BufferId, HashMap<String, String>>,

    /// Mouse drag/selection/scrollbar state for this window. Drag
    /// targets reference per-window LeafIds and BufferIds.
    pub(crate) mouse_state: crate::app::types::MouseState,

    /// Currently focused widget context (Normal / FileExplorer /
    /// Terminal / Prompt …). Per-window because each window has its
    /// own focus state — switching windows preserves each window's
    /// focused widget.
    pub key_context: crate::input::keybindings::KeyContext,

    /// Pending chord sequence for multi-key bindings (e.g. C-x C-s).
    /// Each window tracks its own in-progress chord.
    pub chord_state: Vec<(crossterm::event::KeyCode, crossterm::event::KeyModifiers)>,

    /// Multi-click detection state (per-window because clicks land
    /// inside a window).
    pub previous_click_time: Option<std::time::Instant>,
    pub previous_click_position: Option<(u16, u16)>,
    /// The modifiers the previous press was made with: a press with other
    /// modifiers starts a new run rather than counting as its next click.
    pub previous_click_modifiers: crossterm::event::KeyModifiers,
    pub click_count: u8,

    /// GPM software-cursor position for this window (when GPM is
    /// active and we draw our own cursor).
    pub mouse_cursor_position: Option<(u16, u16)>,
    pub gpm_active: bool,

    /// Per-window chrome toggles. Each window can independently show
    /// or hide its menu bar / tab bar / status bar / prompt line.
    pub menu_bar_visible: bool,
    pub menu_bar_auto_shown: bool,
    pub tab_bar_visible: bool,
    pub status_bar_visible: bool,
    pub prompt_line_visible: bool,

    /// Timing state for auto-recovery saves and persistent auto-saves
    /// in this window.
    pub last_auto_recovery_save: std::time::Instant,
    pub last_persistent_auto_save: std::time::Instant,
    /// The files the last persistent auto-save left unsaved because they
    /// changed on disk, as reported in the status bar; it's only reported
    /// again once that changes, rather than every interval.
    pub auto_save_changed_on_disk: Vec<std::path::PathBuf>,

    /// Warning domain registry for this window's status indicator.
    pub warning_domains: crate::app::warning_domains::WarningDomainRegistry,

    /// Tab context menu state (right-click on a tab in this window).
    pub tab_context_menu: Option<crate::app::types::TabContextMenu>,

    /// "+" new-tab popup menu state (left-click on the tab bar's trailing
    /// `+` button). Offers "New Terminal" / "New File".
    pub new_tab_menu: Option<crate::app::types::NewTabMenu>,

    /// File-explorer context menu state (right-click in the explorer).
    pub file_explorer_context_menu: Option<crate::app::types::FileExplorerContextMenu>,

    /// Close-split confirmation popup state (left-click on a split tab bar's
    /// `×` button). Offers "Close split" / "Cancel".
    pub close_split_menu: Option<crate::app::types::CloseSplitMenu>,

    /// Theme inspector popup (`show_theme_info_at_cursor`) anchored in this
    /// window.
    pub theme_info_popup: Option<crate::app::types::ThemeInfoPopup>,

    /// Event debug dialog state (when the event-debug modal is open in
    /// this window). The dialog records keystrokes for the window's
    /// input pipeline so it's logically per-window.
    pub event_debug: Option<crate::app::event_debug::EventDebug>,

    /// File-open dialog state (when PromptType::OpenFile is active in
    /// this window's prompt).
    pub file_open_state: Option<crate::app::file_open::FileOpenState>,

    /// Buffer groups (multiple buffers shown as one tab) in this window.
    pub buffer_groups: HashMap<crate::app::types::BufferGroupId, crate::app::types::BufferGroup>,
    /// Reverse index: buffer ID → group ID.
    pub buffer_to_group: HashMap<BufferId, crate::app::types::BufferGroupId>,
    /// Next buffer group id within this window.
    pub next_buffer_group_id: usize,

    /// Plugin keystroke-callback queue (in-flight `getNextKey()` callbacks).
    pub pending_next_key_callbacks: std::collections::VecDeque<fresh_core::api::JsCallbackId>,

    /// Whether a plugin currently has key-capture active in this window.
    pub key_capture_active: bool,

    /// Keys queued while `key_capture_active` was set but no callback
    /// was pending — drained on the next `AwaitNextKey`.
    pub pending_key_capture_buffer: std::collections::VecDeque<fresh_core::api::KeyEventPayload>,

    /// Macro state (record/playback/registers) — one window's macro
    /// session at a time.
    pub(crate) macros: crate::app::macros::MacroState,

    /// Plugin-defined custom contexts active in this window (drives
    /// command palette visibility, e.g. "config-editor").
    pub active_custom_contexts: std::collections::HashSet<String>,

    /// Whether keyboard capture is active for the terminal in this
    /// window (terminal mode swallows non-toggle keys).
    pub keyboard_capture: bool,

    /// In-flight review session hunks for this window.
    pub review_hunks: Vec<fresh_core::api::ReviewHunk>,

    /// Pending file-open queue (PendingFileOpen) for this window.
    pub pending_file_opens: Vec<crate::app::PendingFileOpen>,

    /// Whether this window has a hot-exit recovery prompt pending.
    pub pending_hot_exit_recovery: bool,

    /// Plugin "wait until file opens" tracking (buffer_id → (wait_id, …)).
    pub wait_tracking: HashMap<BufferId, (u64, bool)>,

    /// Wait ids that have completed and need to be reported back to plugins.
    pub completed_waits: Vec<u64>,

    /// Background line-scan state for this window (line counts for
    /// large files).
    pub(crate) line_scan: crate::app::line_scan::LineScan,

    /// Background search-scan state for this window.
    pub(crate) search_scan: Option<crate::app::search_scan::ActiveSearchScan>,

    /// Anchor for the search-result overlay in this window.
    pub search_overlay_top_byte: Option<usize>,

    /// Per-window UI animation runner.
    pub animations: crate::view::animation::AnimationRunner,

    /// Plugin error log (populated when plugin status messages match
    /// error patterns; tests assert against this).
    pub plugin_errors: Vec<String>,

    /// Cut/copy clipboard for file-explorer ops in this window. Each
    /// window has its own paste buffer; cross-window file ops would
    /// require a separately-shared clipboard.
    pub file_explorer_clipboard: Option<crate::app::file_explorer::FileExplorerClipboard>,
}

/// The last LSP request that expired for a language.
#[derive(Debug, Clone)]
pub struct LspRequestTimeoutRecord {
    /// The server the request was sent to.
    ///
    /// The record is keyed by the label the server registered under, which
    /// for a universal server is `"universal"` rather than any language —
    /// so the lookup has to be able to ask whether that server's scope
    /// accepts the buffer's language, the way `is_lsp_server_ready` does.
    pub server_name: String,
    /// When the timeout was reported.
    pub at: std::time::Instant,
    /// How long it waited.
    pub timeout: std::time::Duration,
    /// Timeouts in a row on that server, including this one.
    pub consecutive: u32,
}

impl LspRequestTimeoutRecord {
    /// Whether this timeout is recent enough to explain a request that
    /// just came back empty. Requests are answered (or expire) one at a
    /// time, so a few seconds is a generous window.
    pub fn explains_empty_result(&self) -> bool {
        self.at.elapsed() < std::time::Duration::from_secs(5)
    }
}

/// Build the [`LspManager`] every window owns: rooted at the window's
/// own `root`, wired to its own `bridge` (which
/// `process_async_messages` drains every frame) and the shared tokio
/// runtime, and configured with the full server set. Called from
/// [`Window::new`] so the manager is present *by construction* — there
/// is no window without one, and no "No LSP manager available" state to
/// represent.
pub(crate) fn build_window_lsp(
    id: WindowId,
    root: &std::path::Path,
    authority: &crate::services::authority::Authority,
    resources: &crate::app::window_resources::WindowResources,
    bridge: &crate::services::async_bridge::AsyncBridge,
) -> LspManager {
    let root_uri = crate::app::types::file_path_to_lsp_uri(root);
    let mut lsp = LspManager::new(id, root_uri);

    // No runtime means async features are disabled (matches the
    // historical base-window path when the tokio runtime fails to build).
    if let Some(runtime) = resources.tokio_runtime.as_ref() {
        lsp.set_runtime(runtime.clone(), bridge.clone());
    }

    // Wire the LSP backend from the window's authority at construction:
    // `force_spawn` routes server processes through the long-running
    // spawner, URIs are host↔container-translated via path translation, and
    // trust gates spawning. The manager's backend is the window's from
    // birth, as the window's connection never changes.
    configure_lsp_servers(&mut lsp, &resources.config);
    point_lsp_at(&mut lsp, authority, bridge);
    lsp
}

/// Point a window's language servers at `authority`'s backend: on a
/// workspace server in this process, its language servers (one set for the
/// workspace, not a second one here).
fn point_lsp_at(
    lsp: &mut LspManager,
    authority: &crate::services::authority::Authority,
    #[cfg_attr(not(feature = "runtime"), allow(unused_variables))]
    bridge: &crate::services::async_bridge::AsyncBridge,
) {
    run_lsp_where_programs_run(lsp, authority);
    lsp.set_filesystem(authority.filesystem.clone());
    lsp.set_workspace_trust(authority.workspace_trust.clone());
    #[cfg(feature = "runtime")]
    lsp.attach(
        authority
            .shared_docs
            .as_ref()
            .and_then(|docs| docs.language_servers(bridge)),
    );
}

fn run_lsp_where_programs_run(
    lsp: &mut LspManager,
    authority: &crate::services::authority::Authority,
) {
    let programs = authority.programs();
    lsp.set_long_running_spawner(programs.long_running_spawner.clone());
    lsp.set_path_translation(programs.path_translation.clone());
}

impl Window {
    /// The window's connection, the one it was made with: a window never
    /// moves to another, so a file open in it is on that machine for as long
    /// as the window is there.
    pub(crate) fn connection(&self) -> &std::sync::Arc<crate::services::authority::Connection> {
        &self.connection
    }

    /// The machine the window's files are on: for a session not connected
    /// yet, which holds a local placeholder until it is, the one it will
    /// connect to.
    pub(crate) fn machine(&self) -> crate::services::authority::Machine {
        use crate::services::authority::SessionAuthoritySpec;
        match &self.authority_spec {
            SessionAuthoritySpec::RemoteAgent(_) => self.authority_spec.machine(),
            SessionAuthoritySpec::Local | SessionAuthoritySpec::Plugin(_) => {
                self.authority().machine.clone()
            }
        }
    }

    /// The programs of the window's connection run elsewhere now
    /// ([`Editor::run_programs_in`]): so do its language servers.
    pub(crate) fn programs_moved(&mut self) {
        self.authority_spec = self.connection.authority.session_spec();
        run_lsp_where_programs_run(&mut self.lsp, &self.connection.authority);
    }
}

/// Outcome of [`Window::claim_next_key`].
pub(crate) enum NextKeyClaim {
    /// A plugin callback was pending: resolve it with this payload.
    Resolve(
        fresh_core::api::JsCallbackId,
        fresh_core::api::KeyEventPayload,
    ),
    /// Key capture is active but no callback armed yet — the payload was
    /// queued for the next `AwaitNextKey`.
    Buffered,
    /// No plugin wants the key.
    NotClaimed,
}

impl Window {
    /// Claim a key for the plugin `getNextKey()` machinery, if it wants
    /// one. Pops the front-most pending callback (the caller resolves it
    /// with the payload), or buffers the payload when key capture is
    /// active but no callback is armed yet — closing the race between
    /// fast typing/paste and the plugin re-arming `getNextKey` between
    /// iterations. `NotClaimed` leaves the key to the normal pipeline.
    pub(crate) fn claim_next_key(
        &mut self,
        payload: fresh_core::api::KeyEventPayload,
    ) -> NextKeyClaim {
        if let Some(callback_id) = self.pending_next_key_callbacks.pop_front() {
            return NextKeyClaim::Resolve(callback_id, payload);
        }
        if self.key_capture_active {
            self.pending_key_capture_buffer.push_back(payload);
            return NextKeyClaim::Buffered;
        }
        NextKeyClaim::NotClaimed
    }

    /// The currently-open native context menu's shared geometry core, if
    /// any, together with a discriminant identifying which concrete menu it
    /// belongs to.
    ///
    /// Only one native context menu is ever on screen at a time (opening one
    /// dismisses the others), so this is unambiguous. The precedence order
    /// here — file-explorer, then new-tab, then tab — is the single source of
    /// truth for the generic hover / click / key / render paths, replacing
    /// the three hand-copied per-menu blocks that used to drift apart.
    pub(crate) fn open_context_menu(
        &self,
    ) -> Option<(
        crate::app::types::ContextMenuKind,
        &crate::app::types::ContextMenu,
    )> {
        use crate::app::types::ContextMenuKind;
        if let Some(m) = &self.file_explorer_context_menu {
            return Some((ContextMenuKind::FileExplorer, &m.menu));
        }
        if let Some(m) = &self.new_tab_menu {
            return Some((ContextMenuKind::NewTab, &m.menu));
        }
        if let Some(m) = &self.tab_context_menu {
            return Some((ContextMenuKind::Tab, &m.menu));
        }
        if let Some(m) = &self.close_split_menu {
            return Some((ContextMenuKind::CloseSplit, &m.menu));
        }
        None
    }

    /// The shared geometry core of the currently-open native context menu.
    pub(crate) fn context_menu_core(&self) -> Option<&crate::app::types::ContextMenu> {
        self.open_context_menu().map(|(_, core)| core)
    }

    /// Mutable access to the currently-open native context menu's shared
    /// geometry core (for highlight navigation from hover / keyboard).
    /// WHICH menu is open is [`Window::open_context_menu`]'s decision —
    /// the ONE precedence encoding; this only re-borrows that menu's
    /// field mutably (the borrow checker rules out returning `&mut`
    /// straight from the immutable walk, so the kind is resolved first
    /// and matched exhaustively — a new menu kind fails to compile here
    /// instead of silently missing from a second hand-copied ladder).
    pub(crate) fn context_menu_core_mut(&mut self) -> Option<&mut crate::app::types::ContextMenu> {
        use crate::app::types::ContextMenuKind;
        let kind = self.open_context_menu()?.0;
        match kind {
            ContextMenuKind::FileExplorer => self
                .file_explorer_context_menu
                .as_mut()
                .map(|m| &mut m.menu),
            ContextMenuKind::NewTab => self.new_tab_menu.as_mut().map(|m| &mut m.menu),
            ContextMenuKind::Tab => self.tab_context_menu.as_mut().map(|m| &mut m.menu),
            ContextMenuKind::CloseSplit => self.close_split_menu.as_mut().map(|m| &mut m.menu),
        }
    }

    /// The open native context menu's rows, in display order — the editor's
    /// own, then any plugins added (the explorer's and the tabs' menus).
    pub(crate) fn context_menu_items(&self) -> Option<Vec<crate::app::types::ContextMenuRow>> {
        use crate::app::types::{ContextMenuKind, ContextMenuRow};
        macro_rules! own {
            ($items:expr) => {
                $items
                    .iter()
                    .map(|i| ContextMenuRow {
                        label: i.label(),
                        id: i.id().to_string(),
                        destructive: i.destructive(),
                        disabled: false,
                    })
                    .collect()
            };
        }
        let (kind, _) = self.open_context_menu()?;
        Some(match kind {
            ContextMenuKind::FileExplorer => self.file_explorer_context_menu.as_ref()?.rows(),
            ContextMenuKind::NewTab => own!(self.new_tab_menu.as_ref()?.items()),
            ContextMenuKind::Tab => self.tab_context_menu.as_ref()?.rows(),
            ContextMenuKind::CloseSplit => own!(self.close_split_menu.as_ref()?.items()),
        })
    }

    /// Dismiss whichever native context menu is open (all three fields are
    /// cleared unconditionally — only one is ever set).
    pub(crate) fn close_context_menus(&mut self) {
        self.tab_context_menu = None;
        self.new_tab_menu = None;
        self.file_explorer_context_menu = None;
        self.close_split_menu = None;
    }

    /// Apply LSP folding ranges to the named buffer's `folding_ranges`
    /// store. Pure window mutation — no editor-global state touched.
    /// Used by the LSP folding-ranges response dispatcher after the
    /// editor-global URI-keyed map has been updated.
    pub fn apply_folding_ranges_response(
        &mut self,
        buffer_id: BufferId,
        lsp_ranges: Vec<lsp_types::FoldingRange>,
    ) {
        let Some(state) = self.buffers.get_mut(&buffer_id) else {
            return;
        };
        state
            .folding_ranges
            .set_from_lsp(&state.buffer, &mut state.marker_list, lsp_ranges);
    }

    /// Allocate a fresh per-window LSP request id and return it. The
    /// counter is per-window because each window's `LspManager` talks
    /// to its own server connections — no global namespace needed.
    pub fn alloc_lsp_request_id(&mut self) -> u64 {
        let id = self.next_lsp_request_id;
        self.next_lsp_request_id += 1;
        id
    }

    /// True if this window has any in-flight LSP completion or
    /// goto-definition request whose response would still be relevant.
    pub fn has_pending_lsp_requests(&self) -> bool {
        !self.pending_completion_requests.is_empty()
            || self.pending_goto_definition_request.is_some()
    }

    /// Cancel any in-flight LSP requests on this window. Called when
    /// the user does something that would make the response stale
    /// (cursor movement, text edit, scroll). Drains the pending
    /// completion id set, clears the goto-definition slot, and sends
    /// `$/cancelRequest` to the appropriate server for each.
    pub(crate) fn cancel_pending_lsp_requests(&mut self) {
        self.scheduled_completion_trigger = None;
        if !self.pending_completion_requests.is_empty() {
            let ids: Vec<u64> = self
                .pending_completion_requests
                .drain()
                .map(|(request_id, _server)| request_id)
                .collect();
            for request_id in ids {
                tracing::debug!("Canceling pending LSP completion request {}", request_id);
                self.send_lsp_cancel_request(request_id);
            }
        }
        if let Some(request_id) = self.pending_goto_definition_request.take() {
            tracing::debug!(
                "Canceling pending LSP goto-definition request {}",
                request_id
            );
            self.send_lsp_cancel_request(request_id);
        }
    }

    /// Send `$/cancelRequest` to the LSP server backing the active
    /// buffer's language, if a server is already running. Called only
    /// from cancel paths — does not spawn a server just to cancel.
    pub(crate) fn send_lsp_cancel_request(&mut self, request_id: u64) {
        let buffer_id = self.active_buffer();
        let Some(language) = self.buffers.get(&buffer_id).map(|s| s.language.clone()) else {
            return;
        };
        {
            let lsp = &mut self.lsp;
            if let Some(handle) = lsp.get_handle_mut(&language) {
                if let Err(e) = handle.cancel_request(request_id) {
                    tracing::warn!("Failed to send LSP cancel request: {}", e);
                } else {
                    tracing::debug!("Sent $/cancelRequest for request_id={}", request_id);
                }
            }
        }
    }

    /// Toggle this window's tab-bar visibility and post a status message.
    pub fn toggle_tab_bar(&mut self) {
        self.tab_bar_visible = !self.tab_bar_visible;
        let key = if self.tab_bar_visible {
            "toggle.tab_bar_shown"
        } else {
            "toggle.tab_bar_hidden"
        };
        self.set_status_message(fresh_i18n::t!(key).to_string());
    }

    /// Toggle this window's status-bar visibility and post a status message.
    pub fn toggle_status_bar(&mut self) {
        self.status_bar_visible = !self.status_bar_visible;
        let key = if self.status_bar_visible {
            "toggle.status_bar_shown"
        } else {
            "toggle.status_bar_hidden"
        };
        self.set_status_message(fresh_i18n::t!(key).to_string());
    }

    /// Toggle this window's prompt-line visibility and post a status message.
    pub fn toggle_prompt_line(&mut self) {
        self.prompt_line_visible = !self.prompt_line_visible;
        let key = if self.prompt_line_visible {
            "toggle.prompt_line_shown"
        } else {
            "toggle.prompt_line_hidden"
        };
        self.set_status_message(fresh_i18n::t!(key).to_string());
    }

    /// Toggle this window's same-buffer scroll-sync flag and post a
    /// status message announcing the new state.
    pub fn toggle_scroll_sync(&mut self) {
        self.same_buffer_scroll_sync = !self.same_buffer_scroll_sync;
        let key = if self.same_buffer_scroll_sync {
            "toggle.scroll_sync_enabled"
        } else {
            "toggle.scroll_sync_disabled"
        };
        self.set_status_message(fresh_i18n::t!(key).to_string());
    }

    /// Toggle the active buffer's `debug_highlight_mode` (shows byte
    /// positions and highlight-span info on screen). No-op if there is
    /// no active buffer.
    pub fn toggle_debug_highlights(&mut self) {
        let buffer_id = self.active_buffer();
        if let Some(state) = self.buffers.get_mut(&buffer_id) {
            state.debug_highlight_mode = !state.debug_highlight_mode;
            let key = if state.debug_highlight_mode {
                "toggle.debug_mode_on"
            } else {
                "toggle.debug_mode_off"
            };
            self.set_status_message(fresh_i18n::t!(key).to_string());
        }
    }

    /// `query` compiled under this window's search flags (`use_regex`,
    /// `whole_word`, `case_sensitive`), or a human-readable error.
    pub(crate) fn search_query(
        &self,
        query: &str,
    ) -> Result<crate::model::buffer::SearchQuery, String> {
        crate::model::buffer::SearchQuery::new(
            query,
            self.search_use_regex,
            self.search_whole_word,
            self.search_case_sensitive,
        )
        .map_err(|e| e.to_string())
    }

    /// The viewport's top byte, and the byte range of the lines it shows
    /// (at most `VISIBLE_WINDOW_SCAN_BYTES` of them): where search matches
    /// are highlighted when only the visible ones are.
    pub(crate) fn visible_search_range(&mut self) -> (usize, std::ops::Range<usize>) {
        let active_split = self.effective_active_split();
        let (top_byte, visible_height) = self
            .splits()
            .1
            .get(&active_split)
            .map(|vs| {
                (
                    vs.buffer_tab_state().viewport.top_byte(),
                    vs.buffer_tab_state().viewport.height.saturating_sub(2),
                )
            })
            .unwrap_or((0, 20));
        let buffer = &mut self.active_state_mut().buffer;
        (
            top_byte,
            visible_range(buffer, top_byte, visible_height as usize),
        )
    }

    /// True iff editing should be disabled for the active buffer
    /// (e.g. read-only virtual buffers like the help manual).
    pub fn is_editing_disabled(&self) -> bool {
        self.active_state().editing_disabled
    }

    /// Recompute the active buffer's `modified` flag from the event log's
    /// position relative to its last-saved point. Called after undo/redo
    /// to correctly report "buffer is dirty / clean" in the status bar.
    pub(super) fn update_modified_from_event_log(&mut self) {
        let buffer_id = self.active_buffer();
        let is_at_saved = self
            .event_logs
            .get(&buffer_id)
            .map(|log| log.is_at_saved_position())
            .unwrap_or(false);
        if let Some(state) = self.buffers.get_mut(&buffer_id) {
            state.buffer.set_modified(!is_at_saved);
        }
    }

    /// True iff `language` is currently user-dismissed in this window's
    /// LSP status pill.
    pub fn is_lsp_language_user_dismissed(&self, language: &str) -> bool {
        self.user_dismissed_lsp_languages.contains(language)
    }

    /// Dismiss the LSP pill for `language` in this window until the user
    /// re-enables it (or the editor restarts).
    pub fn dismiss_lsp_language(&mut self, language: &str) {
        self.user_dismissed_lsp_languages
            .insert(language.to_string());
    }

    /// Undo a previous dismissal — the pill for `language` returns to its
    /// normal style.
    pub fn undismiss_lsp_language(&mut self, language: &str) {
        self.user_dismissed_lsp_languages.remove(language);
    }

    /// True iff at least one LSP server attached to the active buffer's
    /// language advertises `codeAction/resolve`.
    pub(crate) fn server_supports_code_action_resolve(&self) -> bool {
        let Some(language) = self
            .buffers
            .get(&self.active_buffer())
            .map(|s| s.language.clone())
        else {
            return false;
        };
        {
            let lsp = &self.lsp;
            for sh in lsp.get_handles(&language) {
                if sh.capabilities.code_action_resolve {
                    return true;
                }
            }
        }
        false
    }

    /// True iff the server that `send_prepare_rename` would ask (the
    /// rename handle for the active buffer's language) advertises
    /// `renameProvider.prepareProvider`. Servers that only advertise
    /// `renameProvider: true` (e.g. pylsp) answer prepareRename with
    /// MethodNotFound, so the editor must go straight to the rename prompt.
    pub(crate) fn server_supports_prepare_rename(&self) -> bool {
        let Some(language) = self
            .buffers
            .get(&self.active_buffer())
            .map(|s| s.language.clone())
        else {
            return false;
        };
        self.lsp
            .handle_for_feature(&language, LspFeature::Rename)
            .is_some_and(|sh| sh.capabilities.rename_prepare)
    }

    /// Send `textDocument/prepareRename` for the symbol at the active
    /// cursor. No-op if the buffer has no LSP metadata, no language, or
    /// no rename-capable handle. The response is dispatched to
    /// `handle_prepare_rename_response`.
    pub(crate) fn send_prepare_rename(&mut self) {
        let cursor_pos = self.active_cursors().primary().position;
        let (line, character) = self
            .active_state()
            .buffer
            .position_to_lsp_position(cursor_pos);

        let buffer_id = self.active_buffer();
        let metadata = match self.buffer_metadata.get(&buffer_id) {
            Some(m) if m.lsp_enabled => m,
            _ => return,
        };
        let uri = match metadata.file_uri() {
            Some(u) => u.clone(),
            None => return,
        };
        let Some(language) = self.buffers.get(&buffer_id).map(|s| s.language.clone()) else {
            return;
        };

        let request_id = self.alloc_lsp_request_id();

        {
            let lsp = &mut self.lsp;
            if let Some(sh) = lsp.handle_for_feature_mut(&language, LspFeature::Rename) {
                if let Err(e) = sh.handle.prepare_rename(
                    request_id,
                    uri.as_uri().clone(),
                    line as u32,
                    character as u32,
                ) {
                    tracing::warn!("Failed to send prepareRename: {}", e);
                }
            }
        }
    }

    /// Send `completionItem/resolve` for `candidate` to **the server that
    /// offered it**, if that server advertises `completion_resolve`.
    ///
    /// Asking any other server is wrong by construction: the item's `data`
    /// is a private handle minted by its own server, so a different one
    /// answers with an error or with edits for something else entirely —
    /// and resolve is where auto-imports come from, so that lands as a
    /// wrong `use` line in the user's file. The capability question has
    /// the same shape: "some server for this language resolves" says
    /// nothing about the one that produced this candidate.
    ///
    /// No-op for candidates with no server behind them, or when that
    /// server is gone or can't resolve.
    pub(crate) fn send_completion_resolve(&mut self, candidate: &LspCompletionCandidate) {
        let Some(server) = candidate.server else {
            return;
        };
        let Some(language) = self
            .buffers
            .get(&self.active_buffer())
            .map(|s| s.language.clone())
        else {
            return;
        };
        let request_id = self.alloc_lsp_request_id();
        {
            let lsp = &mut self.lsp;
            let Some(sh) = lsp
                .get_handles_mut(&language)
                .into_iter()
                .find(|sh| sh.handle.id() == server)
            else {
                tracing::debug!("Completion's server is no longer running; not resolving");
                return;
            };
            if !sh.capabilities.completion_resolve {
                tracing::debug!(
                    "Server '{}' offered the completion but does not support resolve",
                    sh.name
                );
                return;
            }
            if let Err(e) = sh
                .handle
                .completion_resolve(request_id, candidate.item.clone())
            {
                tracing::warn!(
                    "Failed to send completionItem/resolve to '{}': {}",
                    sh.name,
                    e
                );
                return;
            }
        }
        self.pending_completion_resolve_request = Some(request_id);
    }

    /// Apply an event to a buffer + the cursors of a split inside this
    /// window. Window-level method (not Editor-level) so the borrow
    /// checker can split-borrow `self.buffers` and `self.splits`
    /// cleanly without inline `self.windows.get_mut(...)` boilerplate
    /// at the call site. No-op if the buffer or split is missing.
    pub fn apply_event_to_buffer(
        &mut self,
        buffer_id: BufferId,
        split_id: LeafId,
        event: &crate::model::event::Event,
    ) -> bool {
        self.buffers
            .with_buffer_and_split(buffer_id, split_id, |state, vs| {
                state.apply(&mut vs.cursors, event);
            })
            .is_some()
    }

    /// Same as [`apply_event_to_buffer`], which now always applies to
    /// `buffer_id`'s own cursors in the split — kept for the event-apply
    /// paths that name a buffer-group panel's keyed state.
    pub fn apply_event_to_keyed_buffer(
        &mut self,
        buffer_id: BufferId,
        split_id: LeafId,
        event: &crate::model::event::Event,
    ) {
        self.apply_event_to_buffer(buffer_id, split_id, event);
    }

    /// Scroll the named split's viewport so the buffer's primary cursor
    /// is visible. Calls into `SplitViewState::ensure_cursor_visible`
    /// with the buffer's text + marker list. No-op if buffer/split is
    /// missing.
    pub fn ensure_cursor_visible_for_split(&mut self, buffer_id: BufferId, split_id: LeafId) {
        self.buffers
            .with_buffer_and_split(buffer_id, split_id, |state, vs| {
                vs.ensure_cursor_visible(&mut state.buffer, &state.marker_list);
            });
    }

    /// Scroll a split's viewport to the given line, given a buffer to
    /// resolve the line→byte offset. No-op if buffer/split is missing.
    /// `lock_against_ensure_visible`: when true, sets the
    /// skip-ensure-visible flag so the next render's cursor-visibility
    /// pass doesn't undo this scroll. Plugin-driven jumps want true;
    /// scroll-sync-from-active-to-other-splits wants false.
    pub fn scroll_split_viewport_to(
        &mut self,
        buffer_id: BufferId,
        split_id: LeafId,
        target_line: usize,
        lock_against_ensure_visible: bool,
    ) {
        self.buffers
            .with_buffer_and_split(buffer_id, split_id, |state, vs| {
                vs.viewport.scroll_to(&mut state.buffer, target_line);
                if lock_against_ensure_visible {
                    vs.viewport.set_skip_ensure_visible();
                }
            });
    }

    /// Put `line` (0-based) in the middle of an unwrapped pane that draws
    /// plugin virtual lines, counting their rows, and hold the view there.
    /// Returns `false`, having done nothing, for any other pane: there a row
    /// is a line (or the wrap decides), and the caller centers by line.
    ///
    /// Counted in lines, a block of filler rows between the new top and
    /// `line` pushed `line` down by as many rows, off the bottom when the
    /// block was over half a screen. What goes in the middle is the line's
    /// first row: the virtual lines drawn above it, if it has any, as a top
    /// set to the line's start shows them.
    pub fn center_line_in_flat_rows(
        &mut self,
        buffer_id: BufferId,
        split_id: LeafId,
        line: usize,
    ) -> bool {
        self.buffers
            .with_buffer_and_split(buffer_id, split_id, |state, vs| {
                if vs.viewport.line_wrap_enabled || !vs.folds.is_empty() {
                    return false;
                }
                let Some(rows) = crate::view::flat_rows::FlatRows::new(state, vs.is_page_view())
                    .filter(|rows| rows.has_virtual_lines())
                else {
                    return false;
                };
                let height = vs.viewport.visible_line_count();
                let top = rows
                    .first_row(line)
                    .saturating_sub(height / 2)
                    .min(rows.max_top(height));
                let (top_line, offset) = rows.locate(top);
                vs.viewport
                    .set_top_byte(state.buffer.line_start_offset(top_line).unwrap_or(0));
                vs.viewport.set_top_view_line_offset(offset);
                vs.viewport.set_skip_ensure_visible();
                true
            })
            .unwrap_or(false)
    }

    /// Add a collapsed fold range on `buffer_id`'s marker list and on
    /// every view state hosting the buffer. Returns `true` when the
    /// buffer was found (so the caller knows to flag a render). No-op
    /// when the buffer is missing.
    pub fn add_fold(
        &mut self,
        buffer_id: BufferId,
        start: usize,
        end: usize,
        placeholder: Option<String>,
    ) -> bool {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                for vs in vs_map.values_mut() {
                    if vs.has_buffer_state(buffer_id) {
                        let buf_state = vs.ensure_buffer_state(buffer_id);
                        buf_state.folds.add(
                            &state.buffer,
                            &mut state.marker_list,
                            start,
                            end,
                            placeholder.clone(),
                        );
                    }
                }
            })
            .is_some()
    }

    /// Clear every fold range on `buffer_id` across the window's view
    /// states. Returns `true` when the buffer was found.
    pub fn clear_folds(&mut self, buffer_id: BufferId) -> bool {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                for vs in vs_map.values_mut() {
                    if vs.has_buffer_state(buffer_id) {
                        let buf_state = vs.ensure_buffer_state(buffer_id);
                        buf_state.folds.clear(&mut state.marker_list);
                    }
                }
            })
            .is_some()
    }

    /// Expand any fold on `buffer_id` whose header line the last edit took
    /// away, across every view state hosting the buffer. Returns `true` when
    /// a fold was retired, so the caller can flag a redraw.
    ///
    /// Runs from the edit path rather than the render path deliberately: the
    /// folds are view state but the edit that orphans them is buffer state,
    /// and retiring one changes what the buffer shows, so it belongs with the
    /// edit that caused it (see [`FoldManager::prune_orphaned`]).
    pub fn prune_orphaned_folds(&mut self, buffer_id: BufferId) -> bool {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                let mut pruned = false;
                for vs in vs_map.values_mut() {
                    if let Some(buf_state) = vs.buffer_state_mut(buffer_id) {
                        pruned |= buf_state
                            .folds
                            .prune_orphaned(&state.buffer, &mut state.marker_list);
                    }
                }
                pruned
            })
            .unwrap_or(false)
    }

    /// Move every supplied split's primary cursor to `position` in
    /// `buffer_id` and re-anchor the viewport to keep it visible.
    /// Caller is responsible for computing `splits` (typically by
    /// walking the split tree plus any grouped subtrees on the
    /// editor — those live outside the window). No-op for missing
    /// buffer/splits.
    pub fn set_buffer_cursor_in_splits(
        &mut self,
        buffer_id: BufferId,
        position: usize,
        splits: &[LeafId],
    ) {
        self.set_buffer_cursor_in_splits_selecting(buffer_id, position, splits, false);
    }

    /// The same, saying whether the caret takes a selection with it.
    ///
    /// `extend` is the pointer sweep over a described page
    /// (`Editor::drag_moved_the_page_selection`), which is the one caller
    /// here that is a *gesture* rather than a placement: it anchors on the
    /// press and every move after it grows the range. Everything else is a
    /// jump, and a jump collapses — see the goal-column note below, which is
    /// the same argument.
    pub fn set_buffer_cursor_in_splits_selecting(
        &mut self,
        buffer_id: BufferId,
        position: usize,
        splits: &[LeafId],
        extend: bool,
    ) {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                for leaf_id in splits {
                    let Some(view_state) = vs_map.get_mut(leaf_id) else {
                        continue;
                    };
                    let cursor = view_state.buffer_tab_state_mut().cursors.primary_mut();
                    cursor.move_to(position, extend);
                    // An absolute placement is a jump, not a vertical move,
                    // so it clears the goal column — the same thing every
                    // other jump in the editor does (`new_sticky_column:
                    // None` on a diagnostic jump, a search hit, a click).
                    // Without it the *next* Up/Down snapped the caret back
                    // to a column the reader left long ago: Tab onto the
                    // third door card seated the caret on it and one Down
                    // threw it back into the first.
                    //
                    // It is right for every caller of this function, not
                    // just the one that found it, and the loop is why: this
                    // writes *every* split showing the buffer, so each of
                    // those carets has just been teleported to a position
                    // it did not walk to. A goal column is a memory of
                    // which column the reader was aiming for while moving
                    // vertically; keeping it across a jump the reader did
                    // not make is keeping a memory of somewhere they no
                    // longer are. The four callers — `setBufferCursor`,
                    // `scrollToWidget`, a virtual buffer's
                    // `initialCursorLine`, and the focus↔caret seat — are
                    // all absolute placements, none of them a vertical
                    // motion. The same goes for virtual lines it floated on.
                    cursor.forget_goal();
                    view_state
                        .buffer_tab_state_mut()
                        .ensure_cursor_visible(&mut state.buffer, &state.marker_list);
                }
            });
    }

    /// Scroll `leaf_id`'s viewport so the byte position `top_byte` is
    /// the new top line, using `buffer_id` to resolve byte→line. Sets
    /// `skip_ensure_visible` so the next render's cursor-visibility
    /// pass doesn't undo the plugin-driven scroll. No-op for missing
    /// buffer/split.
    pub fn set_split_scroll_to_byte(
        &mut self,
        buffer_id: BufferId,
        leaf_id: LeafId,
        top_byte: usize,
    ) {
        self.buffers
            .with_buffer_and_split(buffer_id, leaf_id, |state, view_state| {
                let total_bytes = state.buffer.len();
                let clamped_byte = top_byte.min(total_bytes);
                let target_line = state
                    .buffer
                    .offset_to_position(clamped_byte)
                    .map(|p| p.line)
                    .unwrap_or(0);
                view_state
                    .viewport
                    .scroll_to(&mut state.buffer, target_line);
                view_state.viewport.set_top_byte(clamped_byte);
                view_state.viewport.set_top_view_line_offset(0);
                view_state.viewport.set_skip_ensure_visible();
            });
    }

    /// Scroll every supplied split so `line` is roughly a third
    /// from the top of the viewport, using `buffer_id` for line
    /// resolution. Used for plugin-driven "scroll buffer to line"
    /// where the caller has already collected target leaves
    /// (including those from grouped subtrees).
    pub fn scroll_buffer_to_line_in_splits(
        &mut self,
        buffer_id: BufferId,
        target_leaves: &[LeafId],
        line: usize,
    ) {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                for leaf_id in target_leaves {
                    let Some(view_state) = vs_map.get_mut(leaf_id) else {
                        continue;
                    };
                    let viewport_height =
                        view_state.buffer_tab_state_mut().viewport.height as usize;
                    let lines_above = viewport_height / 3;
                    let target = line.saturating_sub(lines_above);
                    view_state
                        .buffer_tab_state_mut()
                        .viewport
                        .scroll_to(&mut state.buffer, target);
                    view_state
                        .buffer_tab_state_mut()
                        .viewport
                        .set_skip_ensure_visible();
                }
            });
    }

    /// Apply a previously-saved cursor + scroll position to a
    /// specific buffer's keyed view state inside a specific split.
    /// Restoration must NOT go through `view_state.viewport` /
    /// `view_state.cursors` — those Deref to the split's *active*
    /// buffer's view, which for `open_file_no_focus` is still the
    /// previously-active buffer; writing through the Deref would
    /// scroll the unrelated active buffer. After restoring the
    /// fields, reconciles cursor visibility against viewport
    /// (#1689 follow-up). No-op if buffer/split is missing.
    pub fn restore_buffer_state_in_split(
        &mut self,
        buffer_id: BufferId,
        split_id: LeafId,
        file_state: &crate::workspace::SerializedFileState,
    ) {
        self.buffers
            .with_buffer_and_split(buffer_id, split_id, |buffer_state, buf_state| {
                let max_pos = buffer_state.buffer.len();
                let cursor_pos = file_state.cursor.position.min(max_pos);
                buf_state.cursors.primary_mut().position = cursor_pos;
                buf_state.cursors.primary_mut().anchor =
                    file_state.cursor.anchor.map(|a| a.min(max_pos));
                buf_state.viewport.set_top_byte(file_state.scroll.top_byte);
                buf_state.viewport.left_column = file_state.scroll.left_column;
                // The document's paragraph direction is the file's own,
                // kept here in every launch mode (`fresh FILE` included).
                if let Some(mode) = file_state
                    .paragraph_direction
                    .as_deref()
                    .and_then(fresh_core::bidi::ParagraphMode::parse)
                {
                    buffer_state.buffer_settings.paragraph_direction = mode;
                }
                crate::app::navigation::reconcile_restored_buffer_view(
                    buf_state,
                    &mut buffer_state.buffer,
                );
            });
    }

    /// Install a freshly-loaded `EditorState` for a terminal buffer:
    /// replace the slot's state, push every per-split cursor showing
    /// the buffer to end-of-buffer (scrollback start), clear the
    /// modified flag (terminals are never user-modified), disable
    /// editing (scrollback mode), and turn off line-number margins.
    /// Used by workspace restore when re-loading the on-disk
    /// rendering of a previously-running terminal.
    pub fn install_terminal_buffer_state(
        &mut self,
        buffer_id: BufferId,
        new_state: crate::state::EditorState,
    ) {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                *state = new_state;
                let total = state.buffer.total_bytes();
                for vs in vs_map.values_mut() {
                    if vs.has_buffer(buffer_id) {
                        vs.buffer_tab_state_mut().cursors.primary_mut().position = total;
                        // Disable gutter + current-line highlight for the
                        // terminal buffer's per-buffer view state so that
                        // exiting terminal mode on a restored terminal
                        // doesn't flash a line-number column. The render
                        // path overwrites the buffer's margin config from
                        // this flag every frame, so the buffer-level
                        // `configure_for_line_numbers(false)` below isn't
                        // enough on its own.
                        let buf_state = vs.ensure_buffer_state(buffer_id);
                        buf_state.show_line_numbers = false;
                        buf_state.highlight_current_line = false;
                        // Grid wrap (fresh#2649): restored scroll-back lays
                        // out at the grid width like the live view. The
                        // width is filled in by `enforce_terminal_grid_wrap`
                        // once the respawned PTY reports its size.
                        buf_state.viewport.line_wrap_enabled = true;
                        buf_state.viewport.grid_wrap = true;
                        buf_state.viewport.wrap_indent = false;
                    }
                }
                state.buffer.set_modified(false);
                state.editing_disabled = true;
                state.margins.configure_for_line_numbers(false);
            });
    }

    /// Scroll `leaf_id`'s viewport by `delta` lines (negative = up,
    /// positive = down). After scrolling, skips
    /// ensure_visible and snaps the viewport top to a fold boundary
    /// if the new top byte landed inside a collapsed fold.
    pub fn scroll_split_by_lines(&mut self, buffer_id: BufferId, leaf_id: LeafId, delta: i32) {
        self.buffers
            .with_buffer_and_split(buffer_id, leaf_id, |state, view_state| {
                scroll_view_by_lines(state, view_state, delta)
            });
        self.scroll_sync_driver = Some(leaf_id);
    }

    /// Whether `leaf_id`'s view of `buffer_id` is scrolled all the way down:
    /// one more line down would not move it. Asks the same motion the wheel
    /// makes, on a copy of the viewport, so "the end" is exactly where
    /// scrolling stops — wrapping, folds and the last-line clamp included.
    /// `false` when the split doesn't show the buffer.
    pub fn split_view_at_end(&mut self, buffer_id: BufferId, leaf_id: LeafId) -> bool {
        self.buffers
            .with_buffer_and_split(buffer_id, leaf_id, |state, view_state| {
                let saved = view_state.viewport.clone();
                scroll_view_by_lines(state, view_state, 1);
                let at_end = view_state.viewport.top_byte() == saved.top_byte()
                    && view_state.viewport.top_view_line_offset() == saved.top_view_line_offset();
                view_state.viewport = saved;
                at_end
            })
            .unwrap_or(false)
    }

    /// Scroll the Live Grep overlay's preview pane by `delta` lines
    /// (issue #2119). The preview lives in `overlay_preview_state` (not in
    /// the split tree), so it needs its own scroll path rather than going
    /// through `scroll_split_by_lines`. Returns true if a preview was present
    /// and scrolled.
    pub fn scroll_overlay_preview_by_lines(&mut self, delta: i32) -> bool {
        let (buffer_id, compose) = match self.overlay_preview_state.as_ref() {
            Some(ps) if !ps.blanked => (
                ps.buffer_id,
                ps.view_state.buffer_tab_state().is_page_view(),
            ),
            _ => return false,
        };
        // Gather buffer-derived inputs first so the mutable borrows below stay
        // disjoint (buffer store vs. overlay preview state).
        let (soft_breaks, virtual_lines) = match self.buffers.get(&buffer_id) {
            Some(s) => (
                s.collect_soft_break_positions(compose),
                s.collect_virtual_line_positions(compose),
            ),
            None => return false,
        };
        let Some(state) = self.buffers.get_mut(&buffer_id) else {
            return false;
        };
        let buffer = &mut state.buffer;
        let Some(ps) = self.overlay_preview_state.as_mut() else {
            return false;
        };
        let viewport = &mut ps.view_state.buffer_tab_state_mut().viewport;
        // The preview loads plain file buffers and exposes no fold controls,
        // so there are never collapsed regions to skip here.
        if delta < 0 {
            viewport.scroll_up(
                buffer,
                &soft_breaks,
                &virtual_lines,
                &[],
                delta.unsigned_abs() as usize,
            );
        } else {
            viewport.scroll_down(buffer, &soft_breaks, &virtual_lines, &[], delta as usize);
        }
        viewport.set_skip_ensure_visible();
        true
    }

    /// Clear LSP-related overlays (diagnostics, virtual texts,
    /// folding ranges, and folds) for `buffer_id`, used when LSP is
    /// being disabled for the buffer. Pure window-state mutation.
    pub fn clear_lsp_overlays_for_buffer(
        &mut self,
        buffer_id: BufferId,
        diagnostic_namespace: &crate::model::event::OverlayNamespace,
    ) {
        self.buffers
            .with_buffer_and_view_states(buffer_id, |state, vs_map| {
                state
                    .overlays
                    .clear_namespace(diagnostic_namespace, &mut state.marker_list);
                state.virtual_texts.clear();
                state.folding_ranges.clear(&mut state.marker_list);
                for view_state in vs_map.values_mut() {
                    if let Some(buf_state) = view_state.buffer_state_mut(buffer_id) {
                        buf_state.folds.clear(&mut state.marker_list);
                    }
                }
            });
    }

    /// This window's split tree.
    ///
    /// Panics if the layout hasn't been seeded. A window in use always
    /// has one: `set_active_window` seeds it on first dive and editor init
    /// hands the base window its initial layout. Code that has to handle a
    /// window without one asks `self.buffers`, whose accessors return
    /// `Option`.
    pub fn split_manager(&self) -> &SplitManager {
        self.splits().0
    }

    /// Mutable handle to this window's split tree. Panics as
    /// [`Self::split_manager`] does.
    pub fn split_manager_mut(&mut self) -> &mut SplitManager {
        self.splits_mut().0
    }

    /// This window's per-leaf view state map. Panics as
    /// [`Self::split_manager`] does.
    pub fn split_view_states(&self) -> &HashMap<LeafId, SplitViewState> {
        self.splits().1
    }

    /// Mutable handle to this window's per-leaf view state map. Panics as
    /// [`Self::split_manager`] does.
    pub fn split_view_states_mut(&mut self) -> &mut HashMap<LeafId, SplitViewState> {
        self.splits_mut().1
    }

    /// Both halves of the split layout at once. Panics as
    /// [`Self::split_manager`] does.
    pub fn splits(&self) -> (&SplitManager, &HashMap<LeafId, SplitViewState>) {
        let (m, vs) = self
            .buffers
            .splits()
            .expect("active window must have a populated split layout");
        (m, vs)
    }

    /// Both halves of the split layout at once, mutably. Panics as
    /// [`Self::split_manager`] does.
    pub fn splits_mut(&mut self) -> (&mut SplitManager, &mut HashMap<LeafId, SplitViewState>) {
        let (m, vs) = self
            .buffers
            .splits_mut()
            .expect("active window must have a populated split layout");
        (m, vs)
    }

    /// Construct a window.
    ///
    /// `root` is taken as-is (the caller is responsible for
    /// canonicalisation). `label` defaults to the basename of
    /// `root` when empty. `resources` is the editor-global service
    /// bundle every window holds an `Arc`-cloned reference to — see
    /// [`WindowResources`] for the rationale.
    pub fn new(
        id: WindowId,
        label: impl Into<String>,
        root: PathBuf,
        connection: std::sync::Arc<crate::services::authority::Connection>,
        resources: WindowResources,
    ) -> Self {
        let mut label = label.into();
        if label.is_empty() {
            label = root
                .file_name()
                .and_then(|n| n.to_str())
                .map(str::to_owned)
                .unwrap_or_else(|| "main".to_owned());
        }
        // Seed every poll/throttle timestamp with the *editor's* time
        // source rather than real wall-clock — otherwise tests using
        // `TestTimeSource::advance` see a misaligned baseline and
        // `elapsed_since` returns less than the configured interval
        // (broke auto-save / auto-recovery tests after these fields
        // moved off `Editor`).
        let now = resources.time_source.now();
        // Build this window's bridge and LSP manager up front so the
        // manager is wired to the window's own channel and present by
        // construction (see `build_window_lsp`). `&root`/`&resources`
        // are borrowed here, then moved into the struct below.
        let bridge = crate::services::async_bridge::AsyncBridge::new();
        let lsp = build_window_lsp(
            id.clone(),
            &root,
            &connection.authority,
            &resources,
            &bridge,
        );
        // The match toggles a search starts on, before any workspace
        // restore has a say.
        let search_defaults = resources.config.editor.search.clone();
        let authority_spec = connection.authority.session_spec();
        Self {
            id: id.clone(),
            base: false,
            label,
            // A window is created because someone is about to work in it,
            // so it starts as the most recently focused one. Without a seed
            // a brand-new workspace would rank below every restored one and
            // lose the next boot's "reopen where I was" to a workspace the
            // user left hours ago.
            last_focused_at: crate::workspace::now_millis(),
            workspace_restored: false,
            root,
            unopened_files: Vec::new(),
            following_definition: false,
            recovery_notices: Vec::new(),
            connection,
            file_explorer: None,
            plugin_state: HashMap::new(),
            authority_spec,
            remote_reconnect_error: None,
            lsp,
            panel_ids: HashMap::new(),
            buffers: WindowBuffers::new(),
            buffer_metadata: HashMap::new(),
            pending_content_load: Vec::new(),
            terminal_manager: crate::services::terminal::TerminalManager::new(
                id,
                resources.terminal_id_alloc.clone(),
                resources.graphics_host.clone(),
                resources.terminal_colors.clone(),
            ),
            terminal_buffers: HashMap::new(),
            terminal_backing_files: HashMap::new(),
            terminal_log_files: HashMap::new(),
            terminal_explicit_titles: std::collections::HashSet::new(),
            local_terminals: std::collections::HashSet::new(),
            terminal_fg_poll_at: None,
            terminal_fg_cache: HashMap::new(),
            event_logs: HashMap::new(),
            status_message: None,
            plugin_status_message: None,
            prompt: None,
            bridge,
            next_lsp_request_id: 0,
            pending_completion_requests: std::collections::HashMap::new(),
            completion_items: None,
            completion_responses: 0,
            completion_popup_lsp_items: Vec::new(),
            pending_completion_resolve_request: None,
            scheduled_completion_trigger: None,
            dabbrev_state: None,
            pending_goto_definition_request: None,
            pending_references_request: None,
            pending_references_symbol: String::new(),
            pending_implementation_request: None,
            pending_implementation_symbol: String::new(),
            pending_signature_help_request: None,
            pending_code_actions_requests: std::collections::HashSet::new(),
            pending_code_actions_server_names: std::collections::HashMap::new(),
            pending_code_actions: None,
            pending_inlay_hints_requests: std::collections::HashMap::new(),
            pending_folding_range_requests: std::collections::HashMap::new(),
            folding_ranges_in_flight: std::collections::HashMap::new(),
            folding_ranges_debounce: std::collections::HashMap::new(),
            pending_semantic_token_requests: std::collections::HashMap::new(),
            semantic_tokens_in_flight: std::collections::HashMap::new(),
            semantic_tokens_full_debounce: std::collections::HashMap::new(),
            pending_semantic_token_range_requests: std::collections::HashMap::new(),
            semantic_tokens_range_in_flight: std::collections::HashMap::new(),
            semantic_tokens_range_last_request: std::collections::HashMap::new(),
            semantic_tokens_range_applied: std::collections::HashMap::new(),
            position_history: crate::input::position_history::PositionHistory::new(),
            in_navigation: false,
            suppress_position_history_once: false,
            bookmarks: crate::app::bookmarks::BookmarkState::default(),
            closed_files: Default::default(),
            grouped_subtrees: HashMap::new(),
            composite_buffers: HashMap::new(),
            composite_view_states: HashMap::new(),
            panes: HashMap::new(),
            tab_reveal: Default::default(),
            chrome_layout: ChromeLayout::default(),
            terminal_width: 80,
            terminal_height: 24,
            dock_cols: 0,
            pane_rects: Default::default(),
            frame_fitted_terminals: Default::default(),
            preview: None,
            terminal_link_hover: None,
            seen_byte_ranges: HashMap::new(),
            previous_viewports: HashMap::new(),
            same_buffer_scroll_sync: false,
            last_horizontal_sync: None,
            scroll_sync_driver: None,
            interactive_replace_state: None,
            scroll_sync_manager: crate::view::scroll_sync::ScrollSyncManager::new(),
            file_explorer_visible: false,
            file_explorer_closed_by_user: false,
            file_explorer_sync_in_progress: false,
            file_explorer_sync_deferred: None,
            file_explorer_width: resources.config.file_explorer.width,
            file_explorer_side: resources.config.file_explorer.side,
            pending_file_explorer_show_hidden: None,
            pending_file_explorer_show_gitignored: None,
            file_explorer_decorations: HashMap::new(),
            file_explorer_decoration_cache: Default::default(),
            file_explorer_pager: Default::default(),
            file_explorer_slot_overrides: HashMap::new(),
            file_explorer_slot_override_cache: Default::default(),
            hover: crate::app::hover::HoverState::default(),
            search_state: None,
            search_namespace: crate::view::overlay::OverlayNamespace::from_string(
                "search".to_string(),
            ),
            search_current_namespace: crate::view::overlay::OverlayNamespace::from_string(
                "current-search-match".to_string(),
            ),
            pending_search_range: None,
            overlay_preview_state: None,
            goto_line_preview: None,
            pending_async_prompt_callback: None,
            pending_file_pick_callback: None,
            pending_quit_unnamed_save: Vec::new(),
            // Seeded from `editor.search` (issue #3212): the config
            // preset is what a window starts on, and a workspace that
            // saved its own choice overwrites these on restore via
            // `restore_search_options`. Case sensitivity defaults to
            // *off* — `todo` finds `TODO` until the user says otherwise.
            search_case_sensitive: search_defaults.case_sensitive,
            search_whole_word: search_defaults.whole_word,
            search_use_regex: search_defaults.regex,
            search_confirm_each: search_defaults.confirm_each,
            scheduled_diagnostic_pull: None,
            lsp_resync_backoff: LspResyncBackoff::default(),
            scheduled_inlay_hints_request: None,
            user_dismissed_lsp_languages: std::collections::HashSet::new(),
            lsp_command_present: std::collections::HashMap::new(),
            editor_mode: None,
            edit_rule_reach: Default::default(),
            prompt_histories: HashMap::new(),
            pending_close_buffer: None,
            completion_service: crate::services::completion::CompletionService::new(),
            lsp_diagnostic_namespace: crate::view::overlay::OverlayNamespace::from_string(
                "lsp-diagnostic".to_string(),
            ),
            diagnostic_result_ids: HashMap::new(),
            lsp_progress: HashMap::new(),
            lsp_server_statuses: HashMap::new(),
            lsp_request_timeouts: HashMap::new(),
            lsp_menu_contributions: HashMap::new(),
            lsp_window_messages: Vec::new(),
            lsp_log_messages: Vec::new(),
            stored_push_diagnostics: HashMap::new(),
            stored_pull_diagnostics: HashMap::new(),
            stored_diagnostics: Arc::new(HashMap::new()),
            stored_folding_ranges: Arc::new(HashMap::new()),
            explorer_watches: Default::default(),
            last_auto_revert_poll: now,
            last_file_tree_poll: now,
            git_index_resolved: false,
            watched_git_indexes: Vec::new(),
            pending_git_index_rx: None,
            ephemeral_terminals: std::collections::HashSet::new(),
            terminal_commands: std::collections::HashMap::new(),
            terminal_agent_resume: std::collections::HashMap::new(),
            program_resumed_terminals: std::collections::HashSet::new(),
            program_resume_polled_at: None,
            terminal_script_tokens: std::collections::HashMap::new(),
            exited_terminals: HashMap::new(),
            plugin_dev_workspaces: HashMap::new(),
            status_bar_values: HashMap::new(),
            mouse_state: crate::app::types::MouseState::default(),
            key_context: crate::input::keybindings::KeyContext::Normal,
            chord_state: Vec::new(),
            previous_click_time: None,
            previous_click_position: None,
            previous_click_modifiers: crossterm::event::KeyModifiers::NONE,
            click_count: 0,
            mouse_cursor_position: None,
            gpm_active: false,
            menu_bar_visible: resources.config.editor.show_menu_bar,
            menu_bar_auto_shown: false,
            tab_bar_visible: resources.config.editor.show_tab_bar,
            status_bar_visible: resources.config.editor.show_status_bar,
            prompt_line_visible: resources.config.editor.show_prompt_line,
            last_auto_recovery_save: now,
            last_persistent_auto_save: now,
            auto_save_changed_on_disk: Vec::new(),
            warning_domains: crate::app::warning_domains::WarningDomainRegistry::default(),
            tab_context_menu: None,
            new_tab_menu: None,
            file_explorer_context_menu: None,
            close_split_menu: None,
            theme_info_popup: None,
            event_debug: None,
            file_open_state: None,
            buffer_groups: HashMap::new(),
            buffer_to_group: HashMap::new(),
            next_buffer_group_id: 0,
            pending_next_key_callbacks: std::collections::VecDeque::new(),
            key_capture_active: false,
            pending_key_capture_buffer: std::collections::VecDeque::new(),
            macros: crate::app::macros::MacroState::default(),
            active_custom_contexts: std::collections::HashSet::new(),
            keyboard_capture: false,
            review_hunks: Vec::new(),
            pending_file_opens: Vec::new(),
            pending_hot_exit_recovery: false,
            wait_tracking: HashMap::new(),
            completed_waits: Vec::new(),
            line_scan: crate::app::line_scan::LineScan::default(),
            search_scan: None,
            search_overlay_top_byte: None,
            animations: crate::view::animation::AnimationRunner::default(),
            plugin_errors: Vec::new(),
            file_explorer_clipboard: None,
            resources,
        }
    }

    // ---- Resource accessors (canonical reading API) ----
    //
    // These are thin wrappers around `self.resources.X` for the most
    // commonly-read resources. Use them at sites where the borrow
    // checker is happy with a method call; fall back to direct
    // `self.resources.X` field access at sites that need to split-borrow
    // alongside other Window sub-fields.

    /// Read-only handle to editor configuration.
    ///
    /// Per-window snapshot (an `Arc<Config>` clone in `WindowResources`); after
    /// `Editor::config_mut` it stays stale until `Editor::sync_windows_config` runs.
    pub fn config(&self) -> &crate::config::Config {
        &self.resources.config
    }

    /// This window's backend (local / devcontainer / remote).
    /// Whether a terminal's `resume_requires` path is there, on this
    /// window's own machine. One `*` component matches any directory at that
    /// level (`~/.claude/projects/*/<id>.jsonl`): the agent names the folder
    /// after the cwd in ways not worth re-deriving, and the id alone is
    /// unique.
    ///
    /// `Some(false)` once the folder the path would be in (or, for a missing
    /// folder, the one above it) is readable and the path isn't there: a
    /// first run that quit at its trust prompt leaves no `projects` folder at
    /// all. `None`, can't tell, when not even that is there, and while a
    /// remote workspace still runs on its local stand-in (before reconnect),
    /// whose filesystem isn't the one the path is on.
    pub fn resume_target_exists(&self, path: &std::path::Path) -> Option<bool> {
        use crate::model::host_path::HostPath;
        let fs = &self.authority().filesystem;
        let placeholder = matches!(
            self.authority_spec,
            crate::services::authority::SessionAuthoritySpec::RemoteAgent(_)
        ) && fs.remote_connection_info().is_none();
        if placeholder {
            return None;
        }
        let exists = |p: &std::path::Path| fs.exists(HostPath::from_os_str(p.as_os_str()));
        let readable = |p: &std::path::Path| p.parent().is_some_and(&exists);
        let spelled = path.to_string_lossy();
        let Some((dir, rest)) = spelled.split_once("/*/") else {
            if exists(path) {
                return Some(true);
            }
            return readable(path).then_some(false);
        };
        let dir = std::path::Path::new(dir);
        match fs.read_dir(HostPath::from_os_str(dir.as_os_str())) {
            Ok(entries) => Some(entries.iter().any(|e| exists(&e.path.as_path().join(rest)))),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => readable(dir).then_some(false),
            Err(_) => None,
        }
    }

    /// The conversation a terminal's resume needs is known not to be there.
    pub fn resume_target_missing(&self, path: &std::path::Path) -> bool {
        self.resume_target_exists(path) == Some(false)
    }

    pub fn authority(&self) -> &crate::services::authority::Authority {
        &self.connection.authority
    }

    /// The workspace server's workspace this window's files, documents and
    /// processes are: its own, or the one a co-tenant at its root brought
    /// there. `None` for a window that is not the server's client (a
    /// remote session not yet connected).
    pub fn server_workspace(&self) -> Option<fresh_core::WindowId> {
        self.authority()
            .shared_docs
            .as_ref()
            .and_then(|d| d.workspace().cloned())
    }

    /// Allocate the next globally-unique `BufferId`.
    pub fn alloc_buffer_id(&self) -> BufferId {
        self.resources.buffer_id_alloc.next()
    }

    /// Set this window's status-bar message. Mirrors
    /// `Editor::set_status_message` — moved here so handlers on
    /// `impl Window` can post status without an `Editor` reference.
    /// Clears any plugin-supplied status (matches Editor behaviour).
    pub fn set_status_message(&mut self, message: String) {
        tracing::info!(target: "status", "{}", message);
        self.plugin_status_message = None;
        self.status_message = Some(message);
    }

    /// Clear this window's status-bar message.
    pub fn clear_status_message(&mut self) {
        self.status_message = None;
    }

    /// Resolve the effective (split, buffer) pair for the currently-
    /// focused target inside this window. Returned invariant: the split
    /// id is in `splits.1` (view_states), its buffer tab is the returned
    /// buffer id and is on screen, `self.buffers` contains the buffer id,
    /// and the split keeps a view state for the buffer.
    ///
    /// **While the active pane shows a group, the pair is one of the
    /// group's panels — never the buffer behind the group.** That buffer is
    /// not on screen, and every key, edit and command routed through this
    /// pair would land in a file nobody can see. The focused panel first;
    /// if its state is gone, any panel of the group still standing. Only
    /// when none is does this fall through, loudly, to the outer pane.
    /// Mirrors `Editor::effective_active_pair`.
    pub fn effective_active_pair(&self) -> (LeafId, BufferId) {
        let (mgr, vs_map) = self.splits();
        let active_split = mgr.active_split();
        let panel_pair = |leaf: LeafId| {
            let buffer = vs_map.get(&leaf)?.shown_buffer()?;
            self.buffers.get(&buffer)?;
            Some((leaf, buffer))
        };
        if let Some((group, panel)) = vs_map.get(&active_split).and_then(|vs| vs.shown_group()) {
            let others = self
                .grouped_subtrees
                .get(&group)
                .map(|node| node.leaf_split_ids())
                .unwrap_or_default();
            if let Some(pair) = std::iter::once(panel).chain(others).find_map(panel_pair) {
                return pair;
            }
            tracing::error!(
                ?group,
                ?panel,
                ?active_split,
                "effective_active_pair: the active pane shows a group none of whose \
                 panels has a live buffer; falling back to the pane's own buffer tab"
            );
        }
        let outer_buf = mgr
            .active_buffer_id()
            .expect("Editor always has at least one buffer");
        // Validate against `self.buffers` — the group-tab branch above
        // already does this for its return; the outer fallback used to
        // skip the check and any caller that then did
        // `self.buffers.get(&active_buf).unwrap()` would panic. Issue
        // #1939: `set_pane_buffer` writes the leaf's `buffer_id` +
        // `vs.active_buffer` without touching `vs.open_buffers`, so
        // `clean_orphaned_buffers` (which filters by `buffer_tab_ids`)
        // can remove a buffer the split manager still points at.
        // When that happens, fall back to any live buffer and warn
        // loudly — the split manager pointer is stale until something
        // repairs it, and we want the underlying state corruption
        // visible in logs even though render itself no longer crashes.
        if self.buffers.get(&outer_buf).is_some() {
            (active_split, outer_buf)
        } else if let Some(any) = self.buffers.find_id(|_, _| true) {
            tracing::warn!(
                stale_buffer_id = ?outer_buf,
                fallback_buffer_id = ?any,
                active_split = ?active_split,
                "effective_active_pair: split manager's active leaf points at \
                 a BufferId missing from window.buffers (issue #1939). Falling \
                 back to any live buffer; the split tree is in an inconsistent \
                 state and should be repaired"
            );
            (active_split, any)
        } else {
            // `self.buffers` empty: a bigger invariant violation than
            // this helper can recover from. Preserve old behaviour so
            // the panic surfaces at the next `.unwrap()` site.
            tracing::error!(
                stale_buffer_id = ?outer_buf,
                active_split = ?active_split,
                "effective_active_pair: window.buffers is empty AND the split \
                 manager has a stale active buffer — no recovery possible, \
                 next render will panic"
            );
            (active_split, outer_buf)
        }
    }

    /// The id of the buffer currently focused in this window.
    #[inline]
    pub fn active_buffer(&self) -> BufferId {
        let (_, buf) = self.effective_active_pair();
        buf
    }

    /// Where the last layout put this window's panes. See the field.
    pub fn pane_rects(&self) -> &crate::view::shell::geometry::PaneRects {
        &self.pane_rects
    }

    /// Retain `rects` as where this window's panes are. Called by every
    /// layout that placed them; see the field.
    pub(crate) fn set_pane_rects(&mut self, rects: crate::view::shell::geometry::PaneRects) {
        self.pane_rects = rects;
    }

    /// The visible leaves, each with the box the last layout gave it, in the
    /// tree's order — first child before second, so left to right and top to
    /// bottom.
    ///
    /// The shape `SplitManager::get_visible_buffers` used to answer in, which
    /// laid the grid out again to say so: only the maximized pane when one is
    /// maximized, at the whole body; a leaf the layout did not place gets a
    /// zero rectangle. Which leaves is the model's answer
    /// (`SplitManager::visible_leaves`); where they are is the retained
    /// layout's ([`Self::pane_rects`]).
    pub fn visible_panes(&self) -> Vec<(LeafId, BufferId, ratatui::layout::Rect)> {
        match self.buffers.splits() {
            Some((mgr, _)) => self.pane_rects.visible(&mgr.visible_leaves()),
            None => Vec::new(),
        }
    }

    /// Lay this window's grid out offscreen, at the body this window's
    /// chrome leaves it, and retain where its panes are.
    ///
    /// For a window the retained tree does not hold: the shell describes the
    /// active window's frame only, and the layout funnel sizes every other
    /// window's terminals too, so their panes come off one offscreen layout
    /// of the same description the frame would mount (`PaneRects::offscreen`,
    /// as the session preview does). The body is `editor_content_area`, the
    /// window's own derivation of the frame's body from its chrome flags —
    /// the box the scratch grid was laid out in, for every window.
    ///
    /// The pane *boxes* are what is read off this. The content slots come
    /// out too, but without the plugin panel interiors the editor would mount
    /// (those are the editor's, not the window's), so they are the slots of
    /// a pane showing a buffer; nothing reads a non-active window's content
    /// slots.
    pub(crate) fn layout_panes_offscreen(&mut self) {
        use crate::view::shell::splits::{PaneChrome, PaneControls, Splits};
        let Some((mgr, _)) = self.buffers.splits() else {
            self.pane_rects = Default::default();
            return;
        };
        let is_maximized = mgr.is_maximized();
        let several = mgr.visible_leaves().len() > 1;
        let splits = Splits {
            root: mgr.root().clone(),
            maximized: mgr.maximized_split().map(LeafId),
            // Geometry only: no focus is described here.
            active: None,
            chrome: self.pane_chrome(PaneChrome {
                tabs: self.tab_bar_visible,
                vscroll: self.resources.config.editor.show_vertical_scrollbar,
                hscroll: self.resources.config.editor.show_horizontal_scrollbar,
            }),
            controls: PaneControls {
                maximize: several || is_maximized,
                close: several && !is_maximized,
            },
            groups: self.pane_groups(),
            interiors: Default::default(),
            strips: Default::default(),
            hover: None,
            drop_zone: None,
            hosts: Default::default(),
            separator_auto_hide: false,
        };
        self.pane_rects =
            crate::view::shell::geometry::PaneRects::offscreen(&splits, self.editor_content_area());
    }

    /// Every pane of this window with the tab it shows — the panes *inside*
    /// a buffer group included.
    ///
    /// **A pane shows one tab: a buffer, or a group.** A pane showing a
    /// group tab still has a buffer in the split tree and a buffer tab
    /// (`Shown::Group::behind`) — the tab it showed before, kept to return
    /// to — and `SplitManager::visible_leaves` reports that buffer as
    /// if it were on screen. It is not: the pane's content is the group's
    /// grid. So such a pane is `TabTarget::Group` here and carries no buffer
    /// at all; a caller that wants the buffer a pane shows has to match, and
    /// the hidden one is not on offer (`buffer_panes`).
    ///
    /// A group's panels follow as panes of the same grid, dispatched at
    /// render time into their outer pane's interior; `visible_leaves` does
    /// not walk into them because a group's layout lives in a side map.
    pub(crate) fn panes(&self) -> Vec<(LeafId, crate::view::split::TabTarget)> {
        use crate::view::split::TabTarget;
        let Some((mgr, vs_map)) = self.buffers.splits() else {
            return Vec::new();
        };
        let mut out = Vec::new();
        let mut panels = Vec::new();
        for (leaf, buffer) in mgr.visible_leaves() {
            let group = vs_map
                .get(&leaf)
                .and_then(|vs| vs.shown_group_tab())
                .and_then(|g| Some((g, self.grouped_subtrees.get(&g)?)));
            match group {
                Some((g, node)) => {
                    out.push((leaf, TabTarget::Group(g)));
                    panels.extend(node.visible_leaves());
                }
                None => out.push((leaf, TabTarget::Buffer(buffer))),
            }
        }
        out.extend(
            panels
                .into_iter()
                .map(|(leaf, buffer)| (leaf, TabTarget::Buffer(buffer))),
        );
        out
    }

    /// The panes of this window that show a buffer, with that buffer — a
    /// pane showing a group tab is not one of them (`panes`).
    pub(crate) fn buffer_panes(&self) -> Vec<(LeafId, BufferId)> {
        self.panes()
            .into_iter()
            .filter_map(|(leaf, shows)| Some((leaf, shows.as_buffer()?)))
            .collect()
    }

    /// Each visible pane's leaf handle, for a description of this window's
    /// grid.
    ///
    /// One handle per pane for as long as the pane exists (design §3.7.1):
    /// a pane seen for the first time gets one, a pane that closed loses
    /// its. `rowless` names the panes whose content is not the buffer's this
    /// frame — a described plugin panel, a buffer group's grid — which keep
    /// their handle but not their rows: nothing draws rows for them, so
    /// nothing may answer from the rows they drew before.
    pub(crate) fn pane_hosts(
        &mut self,
        rowless: &std::collections::HashSet<LeafId>,
    ) -> HashMap<LeafId, crate::view::shell::buffer_host::PaneHandle> {
        // The panes the frame places: the grid's, and the panels of every
        // active buffer group, which are panes of the same grid mounted in
        // their outer pane's content slot (`PaneRects` keys them the same
        // way). A pane keeps its handle while it exists: the whole partition
        // stays live, a maximized sibling's hidden panes included.
        let visible: Vec<LeafId> = self.panes().into_iter().map(|(leaf, _)| leaf).collect();
        let live: Vec<LeafId> = {
            let Some((mgr, _)) = self.buffers.splits() else {
                return Default::default();
            };
            mgr.root()
                .visible_leaves()
                .into_iter()
                .map(|(l, _)| l)
                .chain(visible.iter().copied())
                .collect()
        };
        self.retain_pane_handles(|pane| live.contains(&pane));
        visible
            .into_iter()
            .map(|pane| {
                let h = self.pane_handle_for(pane).clone();
                if rowless.contains(&pane) {
                    h.clear_rows();
                }
                (pane, h)
            })
            .collect()
    }

    /// The buffer group whose tab is `leaf` (`TabTarget::Group(leaf)`).
    fn group_of_tab(&self, leaf: LeafId) -> Option<&crate::app::types::BufferGroup> {
        self.buffer_groups
            .values()
            .find(|g| g.representative_split == Some(leaf))
    }

    /// Whether `id`, a buffer a group borrowed (a file one of its panels
    /// shows), has unsaved changes. The buffers a group owns are the
    /// plugin's own content, never saved, so only borrowed ones are asked.
    fn borrowed_buffer_modified(&self, id: crate::model::event::BufferId) -> bool {
        self.buffers
            .get(&id)
            .is_some_and(|s| s.buffer.is_modified())
    }

    /// `group`'s segmented title as tab-strip pieces, each marked when it
    /// names a panel whose file has unsaved changes; `None` for a group with
    /// no segmented title.
    fn group_title_pieces(
        &self,
        group: &crate::app::types::BufferGroup,
    ) -> Option<Vec<crate::view::shell::tabs::TitlePiece>> {
        let segments = group.title.as_ref()?;
        Some(
            segments
                .iter()
                .map(|segment| crate::view::shell::tabs::TitlePiece {
                    text: segment.text.clone(),
                    names_panel: segment.panel.is_some(),
                    modified: segment
                        .panel
                        .as_ref()
                        .and_then(|panel| group.panel_buffers.get(panel))
                        .filter(|id| group.borrowed_buffers.contains(id))
                        .is_some_and(|id| self.borrowed_buffer_modified(*id)),
                })
                .collect(),
        )
    }

    /// Grouped panes' tab names, for `tab_names`.
    fn group_names(&self) -> HashMap<LeafId, String> {
        self.grouped_subtrees
            .iter()
            .filter_map(|(leaf, node)| match node {
                crate::view::split::SplitNode::Grouped { name, .. } => Some((*leaf, name.clone())),
                _ => None,
            })
            .collect()
    }

    /// The (disambiguated) names a strip of these tabs shows.
    fn tab_names(
        &self,
        targets: &[crate::view::split::TabTarget],
        group_names: &HashMap<LeafId, String>,
    ) -> HashMap<crate::view::split::TabTarget, String> {
        crate::view::ui::tabs::resolve_tab_names(
            targets,
            self.buffers.as_map(),
            &self.buffer_metadata,
            &self.composite_buffers,
            group_names,
        )
    }

    /// The tab model for a strip of `targets`.
    fn strip_tabs(
        &self,
        targets: &[crate::view::split::TabTarget],
        group_names: &HashMap<LeafId, String>,
    ) -> Vec<crate::view::shell::tabs::Tab> {
        use crate::view::shell::tabs::Tab;
        use crate::view::split::TabTarget;
        let preview = self.preview.map(|(_, b)| b);
        let names = self.tab_names(targets, group_names);
        targets
            .iter()
            .filter_map(|t| {
                let name = names.get(t)?.clone();
                let (modified, binary) = match t {
                    TabTarget::Buffer(id) => (
                        !self.composite_buffers.contains_key(id)
                            && self.buffers.get(id).is_some_and(|s| s.buffer.is_modified()),
                        self.buffer_metadata.get(id).is_some_and(|m| m.binary),
                    ),
                    // A titled group marks its pieces instead (`group_title_pieces`).
                    TabTarget::Group(leaf) => (
                        self.group_of_tab(*leaf).is_some_and(|g| {
                            g.title.is_none()
                                && g.borrowed_buffers
                                    .iter()
                                    .any(|id| self.borrowed_buffer_modified(*id))
                        }),
                        false,
                    ),
                };
                // A segmented group title marks each unsaved piece (#3691).
                let title = match t {
                    TabTarget::Group(leaf) => self
                        .group_of_tab(*leaf)
                        .and_then(|g| self.group_title_pieces(g)),
                    TabTarget::Buffer(_) => None,
                };
                Some(Tab {
                    target: *t,
                    name,
                    modified,
                    preview: matches!(t, TabTarget::Buffer(id) if Some(*id) == preview),
                    binary,
                    title,
                })
            })
            .collect()
    }

    /// Each pane's tab strip, as content — what the tab painter read off the
    /// window on its way to the cells, read once into a value the tree lays
    /// out (`shell::tabs::strip`).
    ///
    /// Only panes with a strip row: an inner leaf of a buffer group has none
    /// (`PaneChrome::resolve`), and its group's tabs are on the pane that
    /// holds the group. `hover` is the tab under the pointer, by target,
    /// pane and whether it is the close button — the frame's, or none for a
    /// grid nothing points at.
    pub(crate) fn pane_strips(
        &self,
        chrome: &HashMap<LeafId, crate::view::shell::splits::PaneChrome>,
        hover: Option<(crate::view::split::TabTarget, LeafId, bool)>,
        hover_plus: Option<LeafId>,
        glyphs: &crate::view::theme::Glyphs,
        file_icons: Option<std::rc::Rc<crate::view::shell::tabs::TabIcons>>,
    ) -> HashMap<LeafId, crate::view::shell::tabs::Strip> {
        use crate::view::shell::tabs::Strip;
        use crate::view::split::TabTarget;
        let Some((mgr, vs_map)) = self.buffers.splits() else {
            return Default::default();
        };
        let group_names = self.group_names();
        let preview_label = fresh_i18n::t!("buffer.preview_indicator").to_string();
        let active_split = mgr.active_split();
        let mut out = HashMap::new();
        for (leaf, buffer_id) in mgr.visible_leaves() {
            if !chrome.get(&leaf).is_some_and(|c| c.tabs) {
                continue;
            }
            let (targets, active) = match vs_map.get(&leaf) {
                Some(vs) => (vs.open_buffers.clone(), vs.active_target()),
                None => (
                    vec![TabTarget::Buffer(buffer_id)],
                    TabTarget::Buffer(buffer_id),
                ),
            };
            let tabs = self.strip_tabs(&targets, &group_names);
            out.insert(
                leaf,
                Strip {
                    tabs,
                    active: Some(active),
                    active_pane: leaf == active_split,
                    hover: hover.and_then(|(t, pane, close)| (pane == leaf).then_some((t, close))),
                    hover_plus: hover_plus == Some(leaf),
                    reveal: Some(self.tab_reveal_for(leaf)),
                    preview_label: preview_label.clone(),
                    glyphs: glyphs.clone(),
                    file_icons: file_icons.clone(),
                    // Set by the frame when the pane is in a corner of the
                    // first row.
                    insets: crate::view::shell::title_bar::TitleBarInsets::NONE,
                },
            );
        }
        out
    }

    /// The pane's tab-strip reveal handle, made on first sight of the pane
    /// and kept for as long as it lives. See the field.
    pub(crate) fn tab_reveal_for(&self, pane: LeafId) -> std::rc::Rc<fresh_ui::behavior::Anchor> {
        self.tab_reveal
            .borrow_mut()
            .entry(pane)
            .or_default()
            .clone()
    }

    /// Ask `pane`'s strip to show the tab it is now on.
    ///
    /// **The editor's whole say in where the strip sits.** This was
    /// `ensure_active_tab_visible`, which resolved every tab's name, measured
    /// every label, summed the widths, found the active tab's column and
    /// moved an offset the editor kept — a second measurement of the strip,
    /// run at a width the caller had to supply and get right (hence
    /// `split_tabs_width`, and its comment about mirroring the painter's
    /// show-flags). Which tab to show is a fact about the pane; where that
    /// puts the window is the window's answer, and this asks for it.
    pub(crate) fn reveal_active_tab(&self, pane: LeafId) {
        let Some((_, vs_map)) = self.buffers.splits() else {
            return;
        };
        let Some(vs) = vs_map.get(&pane) else { return };
        let active = vs.active_target();
        // **On the last tab, show the end of the strip.** The `+` follows the
        // last tab, so revealing the tab alone would leave the button one cell
        // past the window's edge — visible only after a nudge, on the very
        // strip where "new tab" is what you reach for next. Revealing the
        // button brings the tab with it: they are adjacent, and the window
        // moves the shortest distance that holds what it was asked for.
        let key = match vs.open_buffers.last() == Some(&active) {
            true => crate::view::shell::tabs::new_tab_key(pane),
            false => crate::view::shell::tabs::tab_span_key(pane, active),
        };
        self.tab_reveal_for(pane).reveal_key(key);
    }

    /// The pane's handle, made on first sight of the pane.
    pub(crate) fn pane_handle_for(
        &mut self,
        pane: LeafId,
    ) -> &crate::view::shell::buffer_host::PaneHandle {
        self.panes
            .entry(pane)
            .or_insert_with(|| crate::view::shell::buffer_host::PaneHandle::new(pane))
    }

    /// The keyboard context the pane's content resolves keys in, as the
    /// frame settled it on the pane's leaf (`PaneHandle::set_context`).
    pub(crate) fn pane_context(
        &self,
        pane: LeafId,
    ) -> Option<crate::input::keybindings::KeyContext> {
        self.panes.get(&pane).map(|h| h.context())
    }

    /// The view the pane's last text pass settled.
    pub(crate) fn pane_view(
        &self,
        pane: LeafId,
    ) -> Option<std::cell::Ref<'_, crate::view::shell::buffer_host::PaneView>> {
        self.panes.get(&pane).map(|h| h.view())
    }

    /// The caret's screen cell, from whichever pane's last text pass settled
    /// one it shows — the active pane's, when the window shows a caret at
    /// all.
    pub(crate) fn pane_caret(&self) -> Option<(u16, u16)> {
        self.panes.values().find_map(|h| {
            let v = h.view();
            let (x, y) = v.caret.filter(|_| v.caret_shown)?;
            Some((v.rect.x + x, v.rect.y + y))
        })
    }

    /// Forget the caret of every pane but `settled`: the frame's text pass
    /// placed a caret in those and in no other.
    pub(crate) fn clear_carets_except(&self, settled: &[LeafId]) {
        for (pane, h) in &self.panes {
            if !settled.contains(pane) {
                h.clear_caret();
            }
        }
    }

    /// Drop the handles of panes that no longer exist.
    ///
    /// Both of them: a pane's strip-reveal `Anchor` is made on first sight of
    /// the pane exactly as its `PaneHandle` is, so it goes when the pane does
    /// rather than sitting in the map for the window's lifetime.
    pub(crate) fn retain_pane_handles(&mut self, live: impl Fn(LeafId) -> bool) {
        self.panes.retain(|pane, _| live(*pane));
        self.tab_reveal.borrow_mut().retain(|pane, _| live(*pane));
    }

    /// Forget every pane's rows: a setting changed what a row shows, and the
    /// next frame draws new ones.
    pub(crate) fn clear_pane_rows(&self) {
        for h in self.panes.values() {
            h.clear_rows();
        }
    }

    /// `split_id`'s rows as last drawn, brought up to the buffer as it is
    /// now — the rows keyboard motion walks — and whether an edit since the
    /// frame had to be mapped through to get there.
    ///
    /// Input is handled in batches between frames, so typing and a motion
    /// that reads the rows can arrive with no frame drawn in between. The
    /// rows then name the bytes as they were before the typing: Home went to
    /// a byte of the line below and Down to the wrong column (#3642). Each
    /// row's bytes are mapped forward through the edits since (the same
    /// right-gravity shift markers take), which keeps a wrapped line's rows
    /// rather than falling back to whole-line motion. `None` — no rows, or
    /// edits that can no longer be mapped — sends the motion to the
    /// buffer-based movers.
    fn pane_view_now(
        &self,
        split_id: LeafId,
    ) -> Option<(crate::view::shell::buffer_host::PaneView, bool)> {
        let buffer = self.pane_buffer(split_id)?;
        let state = self.buffers.get(&buffer)?;
        let view = self.pane_view(split_id)?;
        let (drawn_buffer, drawn_version) = view.drawn_from?;
        if drawn_buffer != buffer {
            return None;
        }
        if drawn_version == state.buffer.version() {
            return Some((view.clone(), false));
        }
        let shifted = view.mapped(|byte| state.coord_map.map(byte, drawn_version))?;
        Some((shifted, true))
    }

    /// [`Self::pane_view_now`]'s rows alone.
    pub(crate) fn current_pane_view(
        &self,
        split_id: LeafId,
    ) -> Option<crate::view::shell::buffer_host::PaneView> {
        self.pane_view_now(split_id).map(|(view, _)| view)
    }

    /// The visual column of a byte position within its visual row, in
    /// `split_id`'s rows as last drawn.
    ///
    /// When edits since the frame were mapped through, text typed into the
    /// row has no cell yet, so the column is measured from the row's first
    /// drawn byte through the buffer as it is now (except across a tab,
    /// whose width the cells alone know).
    pub fn byte_to_visual_column(&self, split_id: LeafId, byte_pos: usize) -> Option<usize> {
        let (view, mapped) = self.pane_view_now(split_id)?;
        if mapped {
            if let Some(col) = self.column_through_typed_text(split_id, &view, byte_pos) {
                return Some(col);
            }
        }
        view.byte_to_visual_column(byte_pos)
    }

    fn column_through_typed_text(
        &self,
        split_id: LeafId,
        view: &crate::view::shell::buffer_host::PaneView,
        byte_pos: usize,
    ) -> Option<usize> {
        let row = view.rows.get(view.find_visual_row(byte_pos)?)?;
        let (first_col, first_byte) =
            row.visual_to_char
                .iter()
                .enumerate()
                .find_map(|(col, &char_idx)| {
                    row.char_source_bytes
                        .get(char_idx)
                        .copied()
                        .flatten()
                        .map(|byte| (col, byte))
                })?;
        if first_byte > byte_pos {
            return None;
        }
        let state = self.buffers.get(&self.pane_buffer(split_id)?)?;
        let bytes = state.buffer.slice_bytes(first_byte..byte_pos);
        if bytes.contains(&b'\t') || bytes.contains(&b'\n') {
            return None;
        }
        Some(
            first_col
                + crate::primitives::display_width::str_width(&String::from_utf8_lossy(&bytes)),
        )
    }

    /// Move by visual line using the pane's settled rows.
    /// Returns (new_position, new_visual_column) or None if at boundary
    pub fn move_visual_line(
        &self,
        split_id: LeafId,
        current_pos: usize,
        goal_visual_col: usize,
        direction: i8, // -1 = up, 1 = down
    ) -> Option<(usize, usize)> {
        self.current_pane_view(split_id)?
            .move_visual_line(current_pos, goal_visual_col, direction)
    }

    /// Get the start byte position of the visual row a cursor at the given
    /// byte position, aiming at `goal_col`, is on.
    /// When `allow_advance` is true and the cursor is already at the row start,
    /// moves to the previous visual row's start.
    pub fn visual_line_start(
        &self,
        split_id: LeafId,
        byte_pos: usize,
        goal_col: Option<GoalColumn>,
        allow_advance: bool,
    ) -> Option<usize> {
        self.current_pane_view(split_id)?
            .visual_line_start(byte_pos, goal_col, allow_advance)
    }

    /// Get the end byte position of the visual row a cursor at the given byte
    /// position, aiming at `goal_col`, is on, and that end's column.
    /// When `allow_advance` is true and the cursor is already at the row end,
    /// advances to the next visual row's end.
    pub fn visual_line_end(
        &self,
        split_id: LeafId,
        byte_pos: usize,
        goal_col: Option<GoalColumn>,
        allow_advance: bool,
    ) -> Option<(usize, usize)> {
        self.current_pane_view(split_id)?
            .visual_line_end(byte_pos, goal_col, allow_advance)
    }

    /// The split id whose `SplitViewState` owns the currently-focused
    /// cursors/viewport for this window.
    #[inline]
    pub fn effective_active_split(&self) -> LeafId {
        let (split, _) = self.effective_active_pair();
        split
    }

    /// Read-only handle to this window's active buffer state. Panics
    /// if the active buffer is missing — the invariants on
    /// `effective_active_pair` guarantee it's present.
    pub fn active_state(&self) -> &crate::state::EditorState {
        let buf = self.active_buffer();
        self.buffers
            .get(&buf)
            .expect("active buffer must be present in window")
    }

    /// Mutable handle to this window's active buffer state.
    pub fn active_state_mut(&mut self) -> &mut crate::state::EditorState {
        let buf = self.active_buffer();
        self.buffers
            .get_mut(&buf)
            .expect("active buffer must be present in window")
    }

    /// Mutable handle to a specific buffer's editor state, if it is loaded in this window.
    pub fn buffer_state_mut(&mut self, id: BufferId) -> Option<&mut crate::state::EditorState> {
        self.buffers.get_mut(&id)
    }

    /// Read-only handle to a specific buffer's editor state, if it is loaded in this window.
    pub fn buffer_state(&self, id: BufferId) -> Option<&crate::state::EditorState> {
        self.buffers.get(&id)
    }

    /// The view state of the buffer the user is on: the focused pane's
    /// buffer — a shown group's focused panel, not the pane showing the
    /// group.
    ///
    /// **Keyed by the pane and the buffer both** (`effective_active_pair`),
    /// so it is never the state of a buffer that is not on screen. The split
    /// manager's `active_split` is the pane *showing* a group, and its
    /// buffer tab is the one behind the group; a toggle, a scroll or a
    /// cursor read aimed there lands on a file nobody can see.
    ///
    /// Should the pane keep no state for that buffer — the split tree and
    /// the view states out of step (#1939) — it is the focused pane's own
    /// buffer tab, which is on screen: the focused pane is never one showing
    /// a group.
    pub fn focused_view(&self) -> &crate::view::split::BufferViewState {
        let (split_id, buffer_id) = self.effective_active_pair();
        let vs = self
            .splits()
            .1
            .get(&split_id)
            .expect("the focused pane has a view state");
        vs.buffer_state(buffer_id)
            .unwrap_or_else(|| vs.buffer_tab_state())
    }

    /// The same, mutably.
    pub fn focused_view_mut(&mut self) -> &mut crate::view::split::BufferViewState {
        let (split_id, buffer_id) = self.effective_active_pair();
        let vs = self
            .splits_mut()
            .1
            .get_mut(&split_id)
            .expect("the focused pane has a view state");
        if vs.has_buffer_state(buffer_id) {
            vs.buffer_state_mut(buffer_id).expect("checked just above")
        } else {
            vs.buffer_tab_state_mut()
        }
    }

    /// Read-only cursor set for the buffer the user is on (`focused_view`).
    pub fn active_cursors(&self) -> &crate::model::cursor::Cursors {
        &self.focused_view().cursors
    }

    /// Mutable cursor set for the buffer the user is on (`focused_view`).
    pub fn active_cursors_mut(&mut self) -> &mut crate::model::cursor::Cursors {
        &mut self.focused_view_mut().cursors
    }

    /// Read-only event log for the active buffer.
    pub fn active_event_log(&self) -> &crate::model::event::EventLog {
        let buf = self.active_buffer();
        self.event_logs
            .get(&buf)
            .expect("active buffer must have an event log")
    }

    /// Mutable event log for the active buffer.
    pub fn active_event_log_mut(&mut self) -> &mut crate::model::event::EventLog {
        let buf = self.active_buffer();
        self.event_logs
            .get_mut(&buf)
            .expect("active buffer must have an event log")
    }

    // ---- Preview-tab methods ----

    /// Promote a specific buffer from preview to permanent, if it is
    /// currently the preview. No-op otherwise.
    ///
    /// Escalating a preview is a commitment to the file, so this is where
    /// the `after_file_open` hook — deferred at preview-open time — finally
    /// fires. Because `self.preview` is the single source of truth, this
    /// can fire at most once per buffer: a directly-opened (already
    /// committed) buffer is never `self.preview`, and a promoted buffer is
    /// cleared from `self.preview` here so a later promote is a no-op.
    pub fn promote_buffer_from_preview(&mut self, buffer_id: BufferId) {
        if self.preview.map(|(_, id)| id) == Some(buffer_id) {
            self.preview = None;
            self.fire_deferred_after_file_open(buffer_id);
        }
    }

    /// Promote the active buffer from preview to permanent. Called on
    /// any buffer mutation so touching a preview buffer commits it.
    pub fn promote_active_buffer_from_preview(&mut self) {
        let id = self.active_buffer();
        self.promote_buffer_from_preview(id);
    }

    /// Promote the current preview, regardless of which buffer it
    /// points at. Used before layout changes (split, close-split,
    /// move-tab) where the preview invariant ("anchored to a specific
    /// split") would otherwise be broken by the operation itself.
    pub fn promote_current_preview(&mut self) {
        if let Some((_, id)) = self.preview.take() {
            self.fire_deferred_after_file_open(id);
        }
    }

    /// Promote the current preview if it belongs to a split other
    /// than `new_split`. Called from split-focus-change paths so
    /// that moving focus away from the preview's pane commits it.
    pub fn promote_preview_if_not_in_split(&mut self, new_split: LeafId) {
        if let Some((preview_split, _)) = self.preview {
            if preview_split != new_split {
                self.promote_current_preview();
            }
        }
    }

    /// Whether the given buffer is currently the preview (ephemeral) tab.
    /// Derived from `self.preview`, the single source of truth — at most one
    /// buffer is the preview editor-wide.
    pub fn is_buffer_preview(&self, buffer_id: BufferId) -> bool {
        self.preview.map(|(_, id)| id) == Some(buffer_id)
    }

    /// The (split, buffer) tuple of the current preview tab, if any.
    /// Intended for tests that verify preview anchoring semantics.
    pub fn current_preview(&self) -> Option<(LeafId, BufferId)> {
        self.preview
    }

    // ---- Terminal-buffer query helpers ----

    /// The [`TerminalBuffer`] record for a buffer, or `None` if it isn't a
    /// terminal buffer in this window. The single lookup the helpers below
    /// build on.
    pub fn terminal_buffer(&self, buffer_id: BufferId) -> Option<&TerminalBuffer> {
        self.terminal_buffers.get(&buffer_id)
    }

    pub fn terminal_buffer_mut(&mut self, buffer_id: BufferId) -> Option<&mut TerminalBuffer> {
        self.terminal_buffers.get_mut(&buffer_id)
    }

    /// Check if a buffer is a terminal buffer (in this window).
    pub fn is_terminal_buffer(&self, buffer_id: BufferId) -> bool {
        self.terminal_buffer(buffer_id).is_some()
    }

    /// Terminal buffers always line-wrap in *grid* mode (see
    /// `resolve_line_wrap_for_buffer`): exact-column rows at the PTY grid
    /// width so scroll-back lays out identically to the live grid
    /// (fresh#2649). Heal any per-buffer viewport a global line-wrap
    /// toggle (or restored state) left in another mode — cheap enough to
    /// run each frame, and a no-op when the window has no terminals.
    ///
    /// `wrap_column` (the grid width) is only *filled in* when missing —
    /// scroll-back entry (`sync_terminal_to_buffer`) sets the capture-time
    /// width, which must win over the instantaneous PTY width (a split
    /// that entered scroll-back reserves a scrollbar column, so the PTY
    /// may be resized one column narrower afterwards while the captured
    /// content still lays out at the width it was captured at).
    /// When the *pane* changes width the authority is
    /// `resize_visible_terminals`, which re-pins it to the new pane width
    /// on the same funnel that pushes the PTY size.
    pub(crate) fn enforce_terminal_grid_wrap(&mut self) {
        if self.terminal_buffers.is_empty() {
            return;
        }
        // Snapshot grid widths first — `terminal_grid_cols` borrows self
        // immutably while the healing loop needs the view states mutably.
        let cols_by_buffer: std::collections::HashMap<BufferId, Option<usize>> = self
            .terminal_buffers
            .keys()
            .map(|&b| (b, self.terminal_grid_cols(b)))
            .collect();
        let Some(vs_map) = self.buffers.split_view_states_mut() else {
            return;
        };
        for vs in vs_map.values_mut() {
            for (buffer_id, buffer_state) in vs.buffer_states_mut() {
                if let Some(cols) = cols_by_buffer.get(buffer_id) {
                    let vp = &mut buffer_state.viewport;
                    vp.line_wrap_enabled = true;
                    vp.grid_wrap = true;
                    vp.wrap_indent = false;
                    if vp.wrap_column.is_none() {
                        vp.wrap_column = *cols;
                    }
                }
            }
        }
    }

    /// Whether auto-revert (reload on external file change) applies to
    /// `buffer_id`. Auto-revert is a per-buffer property: it honours the
    /// buffer's metadata flag, and is always forced off for terminal-backed
    /// buffers. A terminal's backing file is append-streamed by the PTY
    /// reader every write; reverting it fights that stream and rebuilds the
    /// whole scrollback's visual-row index on each change (fresh#2608).
    pub fn buffer_auto_revert_enabled(&self, buffer_id: BufferId) -> bool {
        if self.is_terminal_buffer(buffer_id) {
            return false;
        }
        self.buffer_metadata
            .get(&buffer_id)
            .is_none_or(|meta| meta.auto_revert_enabled)
    }

    /// Get the terminal ID for a buffer (if it's a terminal buffer in
    /// this window).
    pub fn get_terminal_id(
        &self,
        buffer_id: BufferId,
    ) -> Option<crate::services::terminal::TerminalId> {
        self.terminal_buffer(buffer_id).map(|tb| tb.terminal_id)
    }

    /// The current tab title of the terminal with `terminal_id` in this
    /// window — the same combined foreground-process + OSC-title string that
    /// [`Self::sync_terminal_titles`] paints on the tab. `None` when no
    /// terminal buffer in this window owns that id.
    ///
    /// Computed live from the foreground-name cache + the terminal's current
    /// OSC title (via [`Self::auto_terminal_title`]), rather than the
    /// buffer's `display_name`, because `display_name` is only refreshed
    /// during render — so at `terminal_output` time it can lag a frame behind
    /// a title the program just set. An explicitly-titled tab (plugin/command
    /// named) keeps that stored name.
    ///
    /// This is the readback the `terminal_output` hook ships to plugins so
    /// they can name a workspace after whatever the terminal is running
    /// (Orchestrator's terminal-tracking workspace names).
    pub(crate) fn terminal_tab_title(
        &self,
        terminal_id: crate::services::terminal::TerminalId,
    ) -> Option<String> {
        let buffer_id = self
            .terminal_buffers
            .iter()
            .find(|(_, tb)| tb.terminal_id == terminal_id)
            .map(|(bid, _)| *bid)?;
        if self.terminal_explicit_titles.contains(&buffer_id) {
            return self
                .buffer_metadata
                .get(&buffer_id)
                .map(|meta| meta.display_name.clone());
        }
        self.auto_terminal_title(buffer_id, terminal_id)
    }

    /// The buffer a pane is showing — the main tree's leaves and a buffer
    /// group's panels alike.
    ///
    /// A pane's identity comes from its node now, but the handlers behind it
    /// still take a buffer. `split_at_position` answered both at once by
    /// scanning recorded rectangles; this answers the half a node cannot.
    pub fn pane_buffer(&self, pane: LeafId) -> Option<BufferId> {
        let (mgr, _) = self.buffers.splits()?;
        if let Some(b) = mgr.root().find(pane.into()).and_then(|n| n.buffer_id()) {
            return Some(b);
        }
        self.grouped_subtrees
            .values()
            .find_map(|g| g.find(pane.into()).and_then(|n| n.buffer_id()))
    }

    /// The buffer group each visible pane is showing, by the pane showing it.
    ///
    /// A group's layout lives in `grouped_subtrees` rather than in the split
    /// tree, and is dispatched at render time into the pane's *interior* —
    /// under its strip; the pane has no bars of its own while it shows a
    /// group (`PaneKind::hosts_group`). This is that dispatch, stated
    /// once, so the description of the grid and the painter agree about which
    /// pane holds which group.
    pub fn pane_groups(&self) -> HashMap<LeafId, crate::view::split::SplitNode> {
        let Some((mgr, vs_map)) = self.buffers.splits() else {
            return HashMap::new();
        };
        mgr.pane_groups(vs_map, &self.grouped_subtrees)
    }

    /// Which chrome each of this window's visible panes has, by leaf.
    ///
    /// **The one gathering.** `PaneChrome::resolve` is the rule; this is the
    /// only place the per-pane half of it is read out of the window, so the
    /// description of the grid and the painter that fills it cannot disagree
    /// about whether a pane has a strip. `window` is the frame-wide offer —
    /// the tab bar's visibility and the two scrollbar config flags — which the
    /// preview embed narrows before calling (it suppresses both bars).
    ///
    /// Read off `panes`, so a pane showing a group tab resolves from the
    /// group it shows and never from the buffer it showed before.
    pub fn pane_chrome(
        &self,
        window: crate::view::shell::splits::PaneChrome,
    ) -> HashMap<LeafId, crate::view::shell::splits::PaneChrome> {
        use crate::view::shell::splits::{PaneChrome, PaneKind};
        use crate::view::split::TabTarget;
        let Some((mgr, vs_map)) = self.buffers.splits() else {
            return HashMap::new();
        };
        // `editor.auto_hide_tab_bar`: a window showing one file — one pane
        // holding one tab — offers no tab bar (#3696).
        let window = PaneChrome {
            tabs: window.tabs
                && !(self.resources.config.editor.auto_hide_tab_bar && self.shows_a_single_tab()),
            ..window
        };
        // A group's panels are panes too — they sit inside their outer
        // pane's interior, which is what `inner_group_leaf` says about them.
        let outer: std::collections::HashSet<LeafId> =
            mgr.visible_leaves().into_iter().map(|(l, _)| l).collect();
        let suppress_chrome = |leaf: LeafId| vs_map.get(&leaf).is_some_and(|vs| vs.suppress_chrome);
        self.panes()
            .into_iter()
            .map(|(leaf, shows)| {
                let kind = match shows {
                    // What the pane shows is the group's grid: nothing of
                    // the buffer it showed before decides its chrome.
                    TabTarget::Group(_) => PaneKind {
                        hosts_group: true,
                        suppress_chrome: suppress_chrome(leaf),
                        ..PaneKind::default()
                    },
                    TabTarget::Buffer(buffer) => {
                        let terminal = self
                            .buffer_metadata
                            .get(&buffer)
                            .and_then(|m| m.virtual_mode())
                            .is_some_and(|m| m == "terminal");
                        PaneKind {
                            inner_group_leaf: !outer.contains(&leaf),
                            hosts_group: false,
                            suppress_chrome: suppress_chrome(leaf),
                            scrollable: self.buffers.get(&buffer).is_none_or(|s| s.scrollable),
                            terminal_live_grid: terminal
                                && !self.split_terminal_scrollback(leaf, buffer),
                        }
                    }
                };
                (leaf, PaneChrome::resolve(window, kind))
            })
            .collect()
    }

    /// The tab `pane` is on, as the strip names it.
    ///
    /// **The one answer to "what is this pane showing".** The question has
    /// several others — `SplitManager::buffer_for_split` answers with the
    /// pane's housekeeping buffer, `panes()` with the group even when the
    /// group sits in a buffer's tab — and reaching for the first of those
    /// from focus code is the bug this branch fixes. Focus and the window
    /// title ask here instead. `None` when there is no split layout, or no
    /// view state for the pane.
    ///
    /// Not what [`Self::shows_a_single_tab`] asks: that folds the pane's
    /// whole tab list rather than the one it is on.
    pub(crate) fn shown_tab(&self, pane: LeafId) -> Option<crate::view::split::TabTarget> {
        let (_, vs_map) = self.buffers.splits()?;
        Some(vs_map.get(&pane)?.active_target())
    }

    /// The name of the buffer group whose tab is `group`, if it is one.
    ///
    /// The single-leaf sibling of [`Self::group_names`], for the readers
    /// that want one group rather than the strip's whole map.
    pub(crate) fn group_name(&self, group: LeafId) -> Option<&str> {
        match self.grouped_subtrees.get(&group)? {
            crate::view::split::SplitNode::Grouped { name, .. } => Some(name),
            _ => None,
        }
    }

    /// Show `group` in `host`, focused on `panel`, and remember that choice.
    ///
    /// A group's focused panel lives in two records: the host pane's view
    /// state, which says what is on screen now, and the group's own node,
    /// which is what a tab-away/back round trip restores from. Writing only
    /// the first left them disagreeing — a *click* into a comparison's
    /// right-hand side updated the screen and not the node, so leaving the
    /// comparison and coming back silently put the cursor back on the
    /// left-hand file.
    ///
    /// Every path that *moves* the focused panel goes through here. One
    /// other place still writes both records itself: the panel-visibility
    /// change in `set_buffer_group_panel_visible` repairs them together
    /// when the remembered leaf stops being rendered, which is a different
    /// job on a different shape. Collapsing the two records into one is the
    /// change that would make disagreement unrepresentable; see the PR.
    pub(crate) fn show_group_panel(&mut self, host: LeafId, group: LeafId, panel: LeafId) {
        if let Some(vs) = self.split_view_states_mut().get_mut(&host) {
            vs.show_group(group, panel);
        }
        if let Some(crate::view::split::SplitNode::Grouped {
            active_inner_leaf, ..
        }) = self.grouped_subtrees.get_mut(&group)
        {
            *active_inner_leaf = panel;
        }
    }

    /// Whether this window shows exactly one pane with at most one tab in
    /// it, counting tabs the way the tab bar does (hidden buffers and the
    /// gone don't count).
    ///
    /// A lone *group* tab does not count: auto-hide drops the strip because
    /// a window showing one file names that file in its content, so the
    /// strip says nothing the screen does not. A buffer group's tab is the
    /// one place its panels are named — a `fresh --diff` comparison showed
    /// neither compared file anywhere else, so hiding the strip hid both
    /// (#3961).
    fn shows_a_single_tab(&self) -> bool {
        use crate::view::split::TabTarget;
        let Some((mgr, vs_map)) = self.buffers.splits() else {
            return false;
        };
        let leaves = mgr.visible_leaves();
        let [(leaf, _)] = leaves.as_slice() else {
            return false;
        };
        let Some(vs) = vs_map.get(leaf) else {
            return true;
        };
        let mut tabs = vs.open_buffers.iter().filter(|t| match t {
            TabTarget::Group(_) => true,
            TabTarget::Buffer(id) => {
                (self.buffers.get(id).is_some() || self.composite_buffers.contains_key(id))
                    && !self
                        .buffer_metadata
                        .get(id)
                        .is_some_and(|m| m.hidden_from_tabs)
            }
        });
        match tabs.next() {
            // Nothing to name.
            None => true,
            // A lone group tab is the only place its panels are named, so
            // the strip still earns its row (#3961).
            Some(TabTarget::Group(_)) => false,
            Some(TabTarget::Buffer(_)) => tabs.next().is_none(),
        }
    }

    /// The name the active pane's tab carries, for the window title.
    ///
    /// **The tab, not the buffer behind it.** `active_buffer()` routes a pane
    /// showing a buffer group to whichever panel holds the focus, so a
    /// `fresh --diff` comparison put the left-hand file alone in the title and
    /// left the right one unnamed (#3961). The pane's active tab is what the
    /// strip names, and it answers for every pane: a group's own tab with the
    /// group's name, and a group shown *in a buffer's tab* (`inTabOf`) with
    /// that buffer — which `active_buffer()` would again answer with a panel.
    ///
    /// `None` when there is no layout to read, or when the tab's own name is
    /// empty; the caller falls back to the active buffer. Plain, undecorated
    /// names: the strip's duplicate-name numbering and its per-side unsaved
    /// marks tell two tabs apart within one strip, which a window title
    /// naming a single pane has no use for.
    pub(crate) fn active_tab_name(&self) -> Option<String> {
        use crate::view::split::TabTarget;
        let (mgr, _) = self.buffers.splits()?;
        let name = match self.shown_tab(mgr.active_split())? {
            TabTarget::Group(group_leaf) => self.group_name(group_leaf)?.to_string(),
            TabTarget::Buffer(buffer_id) => {
                self.buffer_metadata.get(&buffer_id)?.display_name.clone()
            }
        };
        (!name.is_empty()).then_some(name)
    }

    /// Whether `split` is viewing terminal `buffer_id` in read-only scrollback.
    /// `false` for a live terminal split, and for any non-terminal buffer.
    /// The single read of the per-split live↔scrollback source of truth.
    pub fn split_terminal_scrollback(&self, split: LeafId, buffer_id: BufferId) -> bool {
        self.terminal_buffer(buffer_id)
            .is_some_and(|tb| tb.is_scrollback_in(split))
    }

    /// The only writer of a terminal split's live↔scrollback edge — the real
    /// transitions (Ctrl+Space, scroll-up, re-entry, process exit) all route
    /// here. `scrollback = true` drops `split` into read-only scrollback for
    /// this terminal; `false` returns it to the live PTY grid. No-op if
    /// `buffer_id` isn't a terminal buffer in this window.
    pub fn set_split_terminal_scrollback(
        &mut self,
        split: LeafId,
        buffer_id: BufferId,
        scrollback: bool,
    ) {
        if let Some(tb) = self.terminal_buffer_mut(buffer_id) {
            tb.set_scrollback_in(split, scrollback);
        }
    }

    /// Whether `split`'s scrollback visit for terminal `buffer_id` is
    /// implicit — entered by a selection gesture on the live grid rather than
    /// an explicit request. `false` for live splits, explicit scrollback, and
    /// non-terminal buffers.
    pub fn split_terminal_drag_scrollback(&self, split: LeafId, buffer_id: BufferId) -> bool {
        self.terminal_buffer(buffer_id)
            .is_some_and(|tb| tb.is_drag_scrollback_in(split))
    }

    /// Mark (or unmark) `split`'s scrollback visit for terminal `buffer_id`
    /// as implicit (drag-initiated). No-op for non-terminal buffers and, when
    /// marking, for splits not currently in scrollback.
    pub fn set_split_terminal_drag_scrollback(
        &mut self,
        split: LeafId,
        buffer_id: BufferId,
        drag: bool,
    ) {
        if let Some(tb) = self.terminal_buffer_mut(buffer_id) {
            tb.set_drag_scrollback_in(split, drag);
        }
    }

    /// Prune `split` from every terminal's scrollback set. Called when a split
    /// closes so no terminal keeps a stale (split, scrollback) edge — the
    /// per-split source of truth stays exactly the live layout.
    pub fn forget_split_terminal_modes(&mut self, split: LeafId) {
        for tb in self.terminal_buffers.values_mut() {
            tb.forget_split(split);
        }
    }

    /// Whether the focused split is a **live** terminal — i.e. keystrokes are
    /// forwarded to a PTY (the old "terminal mode").
    ///
    /// This is the focused-split projection of the per-split scrollback source
    /// of truth: [`Window::sync_terminal_mode_flags`] sets the `Terminal` key
    /// context iff the editor pane owns focus, the active buffer is a terminal,
    /// and the active split is not in that terminal's scrollback set — and drops
    /// it to `Normal` otherwise. So `key_context == Terminal` is exactly "the
    /// focused split is a live terminal." Rendering reads the per-split set
    /// directly (see `render_terminal_splits`); this accessor is for input,
    /// cursor, and status decisions that concern the focused split only.
    pub fn focused_terminal_live(&self) -> bool {
        self.key_context == crate::input::keybindings::KeyContext::Terminal
    }

    /// Clear the visual search overlays for the active buffer,
    /// preserving search state so F3/Shift+F3 still work.
    pub fn clear_search_overlays(&mut self) {
        let ns = self.search_namespace.clone();
        let state = self.active_state_mut();
        state.overlays.clear_namespace(&ns, &mut state.marker_list);
        self.clear_current_search_match();
        // Without the overlays, the stored snapshot is the match set again.
        if let Some(ss) = self.search_state.as_mut() {
            ss.overlays_track_matches = false;
        }
    }

    /// Mark `range` as the current search match, replacing any previous one.
    ///
    /// The overlay sits above the ordinary match highlight and above the
    /// selection, so the current match stands out even when Find Next has
    /// selected it. `modifier` carries the theme's text attributes for it
    /// (bold by default). An empty range just clears the mark.
    pub fn set_current_search_match(
        &mut self,
        range: std::ops::Range<usize>,
        fg: ratatui::style::Color,
        bg: ratatui::style::Color,
        modifier: ratatui::style::Modifier,
    ) {
        self.clear_current_search_match();
        if range.is_empty() {
            return;
        }
        let ns = self.search_current_namespace.clone();
        let state = self.active_state_mut();
        let overlay = crate::view::overlay::Overlay::with_namespace_fixed_end(
            &mut state.marker_list,
            range,
            crate::view::overlay::OverlayFace::Style {
                style: ratatui::style::Style::default()
                    .fg(fg)
                    .bg(bg)
                    .add_modifier(modifier),
            },
            ns,
        )
        .with_priority_value(11)
        .with_theme_key("search.current_match_bg")
        .with_above_selection();
        state.overlays.add(overlay);
    }

    /// The range of the current-search-match mark in the active buffer, if
    /// one is set.
    ///
    /// The mark's markers track edits, so once the user deletes or types over
    /// the current match the range is empty.
    pub fn current_search_match_range(&self) -> Option<std::ops::Range<usize>> {
        let ns = &self.search_current_namespace;
        let state = self.active_state();
        state
            .overlays
            .in_namespace(ns)
            .next()
            .map(|o| o.range(&state.marker_list))
    }

    /// Remove the current-search-match mark from the active buffer.
    pub fn clear_current_search_match(&mut self) {
        let ns = self.search_current_namespace.clone();
        let state = self.active_state_mut();
        state.overlays.clear_namespace(&ns, &mut state.marker_list);
    }

    /// Clear all search highlights from the active buffer and reset
    /// search state.
    pub fn clear_search_highlights(&mut self) {
        self.clear_search_overlays();
        self.search_state = None;
    }

    /// List the languages with currently-running LSP server handles in
    /// this window. Wraps `LspManager::running_servers`.
    pub fn running_lsp_servers(&self) -> Vec<String> {
        self.lsp.running_servers()
    }

    /// Number of in-flight completion requests for this window.
    pub fn pending_completion_requests_count(&self) -> usize {
        self.pending_completion_requests.len()
    }

    /// Forget the completion candidates: both the stored LSP items used
    /// for type-to-filter and the popup-row → item mapping built from
    /// them. Clearing them together keeps a dismissed popup from leaving
    /// a mapping behind that a later accept could read.
    pub fn clear_completion_items(&mut self) {
        self.completion_items = None;
        self.completion_popup_lsp_items.clear();
    }

    /// Number of stored completion items currently visible in this
    /// window's completion popup.
    pub fn completion_items_count(&self) -> usize {
        self.completion_items.as_ref().map_or(0, |v| v.len())
    }

    /// Number of initialized (handshake-complete) LSP servers for
    /// `language` in this window.
    pub fn initialized_lsp_server_count(&self, language: &str) -> usize {
        self.lsp
            .get_handles(language)
            .iter()
            .filter(|sh| sh.capabilities.initialized)
            .count()
    }

    /// Number of LSP servers for `language` whose effective capabilities
    /// currently advertise `textDocument/completion`. This reflects
    /// dynamically-registered providers (`client/registerCapability`), not
    /// only the static `initialize` result, so tests can wait for a server
    /// like jdtls to register completion before triggering it.
    pub fn completion_capable_lsp_server_count(&self, language: &str) -> usize {
        self.lsp
            .get_handles(language)
            .iter()
            .filter(|sh| sh.capabilities.completion)
            .count()
    }

    /// Shutdown the LSP server for `language` in this window (marks it
    /// disabled until manual restart). Returns true if a server was
    /// shutdown, false if no server was running for that language.
    pub fn shutdown_lsp_server(&mut self, language: &str) -> bool {
        self.lsp.shutdown_server(language)
    }

    /// Enable event-log streaming to `path` for every buffer's event
    /// log in this window.
    pub fn enable_event_streaming<P: AsRef<std::path::Path>>(
        &mut self,
        path: P,
    ) -> anyhow::Result<()> {
        for event_log in self.event_logs.values_mut() {
            event_log.enable_streaming(&path)?;
        }
        Ok(())
    }

    /// Log a keystroke against the active buffer's event log. No-op if
    /// the active buffer has no log entry.
    pub fn log_keystroke(&mut self, key_code: &str, modifiers: &str) {
        let buffer_id = self.active_buffer();
        if let Some(event_log) = self.event_logs.get_mut(&buffer_id) {
            event_log.log_keystroke(key_code, modifiers);
        }
    }

    /// How long an LSP `$/progress` token may go without an update before we
    /// stop animating the status-bar spinner (prevents a stalled server that
    /// never sent `End` from forcing 10 Hz redraws forever).
    pub(crate) const LSP_PROGRESS_STALE_AFTER: std::time::Duration =
        std::time::Duration::from_secs(30);

    /// Check if LSP has any active (non-stale) progress tasks (e.g., indexing)
    /// in this window.
    pub fn has_active_lsp_progress(&self) -> bool {
        self.lsp_progress
            .values()
            .any(crate::app::LspProgressInfo::is_fresh)
    }

    /// Drop LSP progress tokens that have gone stale without an `End`
    /// notification. Returns `true` if any were removed (so the caller can
    /// trigger one final repaint to clear the spinner).
    pub fn prune_stale_lsp_progress(&mut self) -> bool {
        let before = self.lsp_progress.len();
        self.lsp_progress.retain(|_, info| info.is_fresh());
        self.lsp_progress.len() != before
    }

    /// Snapshot of the current LSP progress entries for this window:
    /// `(token, title, message)` tuples.
    pub fn get_lsp_progress(&self) -> Vec<(String, String, Option<String>)> {
        self.lsp_progress
            .iter()
            .map(|(token, info)| (token.clone(), info.title.clone(), info.message.clone()))
            .collect()
    }

    /// Check if any LSP server for `language` is running in this
    /// window. Includes servers registered under another language whose
    /// scope accepts `language` (universal servers).
    pub fn is_lsp_server_ready(&self, language: &str) -> bool {
        use crate::services::async_bridge::LspServerStatus;
        self.lsp_server_statuses
            .iter()
            .any(|((lang, server_name), status)| {
                if !matches!(status, LspServerStatus::Running) {
                    return false;
                }
                if lang == language {
                    return true;
                }
                self.lsp
                    .server_scope(lang, server_name)
                    .map(|scope| scope.accepts(language))
                    .unwrap_or(false)
            })
    }

    /// If the active leaf carries `SplitRole::UtilityDock`, move the
    /// active leaf back to the user's last regular editor leaf (or any
    /// non-dock leaf as a fallback). Called from the file-open path so
    /// that opening a file while a utility panel holds focus doesn't
    /// turn the dock into a tab strip for ordinary files.
    pub fn redirect_active_split_away_from_dock_if_needed(&mut self) {
        use crate::view::split::SplitRole;
        let Some((mgr, _)) = self.buffers.splits() else {
            return;
        };
        let active = mgr.active_split();
        if mgr.leaf_role(active) != Some(SplitRole::UtilityDock) {
            return;
        }
        let is_editor_leaf = |leaf| mgr.leaf_role(leaf) != Some(SplitRole::UtilityDock);
        let target = mgr.last_focused_where(is_editor_leaf).or_else(|| {
            mgr.root()
                .leaf_split_ids()
                .into_iter()
                .find(|leaf| is_editor_leaf(*leaf))
        });
        let Some(target) = target else {
            return;
        };
        if target == active {
            return;
        }
        self.split_manager_mut().set_active_split(target);
    }

    /// Restore per-file state (cursors, scroll, etc.) for a buffer in a
    /// specific split, lazily loaded from disk via
    /// `PersistedFileWorkspace::load`. No-op if there's no saved state
    /// for this path.
    pub fn restore_global_file_state(
        &mut self,
        buffer_id: BufferId,
        path: &std::path::Path,
        split_id: LeafId,
    ) {
        use crate::workspace::PersistedFileWorkspace;

        let file_state = match PersistedFileWorkspace::load(
            &self.machine(),
            path,
            &self.config().editor.ephemeral_file_patterns,
        ) {
            Some(state) => state,
            None => return,
        };

        self.restore_buffer_state_in_split(buffer_id, split_id, &file_state);
    }

    /// Snapshot the per-file session state to persist when a buffer is
    /// closed. Walks this window's splits to find one that has the buffer;
    /// `None` if no split contains it or the buffer isn't a real on-disk
    /// file.
    ///
    /// Pure snapshot: the disk write (`PersistedFileWorkspace::save`) is the
    /// caller's job, off the editor thread — the split is what keeps
    /// buffer-close from doing filesystem I/O inline.
    pub fn file_state_on_close_snapshot(
        &self,
        buffer_id: BufferId,
    ) -> Option<(std::path::PathBuf, crate::workspace::SerializedFileState)> {
        use crate::workspace::{SerializedCursor, SerializedFileState, SerializedScroll};

        let abs_path = self
            .buffer_metadata
            .get(&buffer_id)?
            .file_path()?
            .to_path_buf();

        let view_state = self.splits().1.values().find(|vs| vs.has_buffer(buffer_id));

        let view_state = view_state?;
        let buf_state = view_state.buffer_state(buffer_id)?;

        let primary_cursor = buf_state.cursors.primary();
        let file_state = SerializedFileState {
            cursor: SerializedCursor {
                position: primary_cursor.position,
                anchor: primary_cursor.anchor,
                sticky_column: primary_cursor.sticky_column.map_or(0, GoalColumn::column),
            },
            additional_cursors: buf_state
                .cursors
                .iter()
                .skip(1)
                .map(|(_, cursor)| SerializedCursor {
                    position: cursor.position,
                    anchor: cursor.anchor,
                    sticky_column: cursor.sticky_column.map_or(0, GoalColumn::column),
                })
                .collect(),
            scroll: SerializedScroll {
                top_byte: buf_state.viewport.top_byte(),
                top_view_line_offset: buf_state.viewport.top_view_line_offset(),
                left_column: buf_state.viewport.left_column,
            },
            view_mode: Default::default(),
            compose_width: None,
            // Per-buffer line-number / line-wrap / virtual-space /
            // indentation-guide / fold-indicator overrides are workspace-scoped,
            // not part of the cross-project global per-file state.
            line_numbers: None,
            line_wrap: None,
            virtual_space: None,
            indentation_guide: None,
            fold_indicators: None,
            use_tabs: None,
            whitespace_indicators: None,
            tab_indicators: None,
            highlight_current_line: None,
            highlight_occurrences: None,
            // Paragraph direction belongs to the document, not the
            // workspace: kept with the file.
            paragraph_direction: self.buffers.get(&buffer_id).and_then(|state| {
                paragraph_direction_kept(state.buffer_settings.paragraph_direction)
            }),
            plugin_state: std::collections::HashMap::new(),
            folds: Vec::new(),
        };

        Some((abs_path, file_state))
    }

    /// Remove a pending semantic-token request from this window's tracking maps.
    pub(crate) fn take_pending_semantic_token_request(
        &mut self,
        request_id: u64,
    ) -> Option<crate::app::SemanticTokenFullRequest> {
        if let Some(request) = self.pending_semantic_token_requests.remove(&request_id) {
            self.semantic_tokens_in_flight.remove(&request.buffer_id);
            Some(request)
        } else {
            None
        }
    }

    /// Remove a pending semantic-token range request from this window's tracking maps.
    pub(crate) fn take_pending_semantic_token_range_request(
        &mut self,
        request_id: u64,
    ) -> Option<crate::app::SemanticTokenRangeRequest> {
        if let Some(request) = self
            .pending_semantic_token_range_requests
            .remove(&request_id)
        {
            self.semantic_tokens_range_in_flight
                .remove(&request.buffer_id);
            Some(request)
        } else {
            None
        }
    }

    /// Calculate the maximum allowed scroll position so the last line
    /// is always at the bottom unless the buffer is smaller than the
    /// viewport. Pure function on `Buffer`; lives on `Window` so the
    /// scrollbar helpers (also on `Window`) can reach it.
    pub fn calculate_max_scroll_position(
        buffer: &mut crate::model::buffer::Buffer,
        viewport_height: usize,
    ) -> usize {
        if viewport_height == 0 {
            return 0;
        }

        let buffer_len = buffer.len();
        if buffer_len == 0 {
            return 0;
        }

        let mut line_count = 0;
        let mut iter = buffer.line_iterator(0, 80);
        while iter.next_line().is_some() {
            line_count += 1;
        }

        if line_count <= viewport_height {
            return 0;
        }

        let scrollable_lines = line_count.saturating_sub(viewport_height);

        let mut iter = buffer.line_iterator(0, 80);
        let mut current_line = 0;
        let mut max_byte_pos = 0;

        while current_line < scrollable_lines {
            if let Some((pos, _content)) = iter.next_line() {
                max_byte_pos = pos;
                current_line += 1;
            } else {
                break;
            }
        }

        max_byte_pos
    }

    /// If a per-edit diagnostic-pull debounce has fired, send a fresh
    /// `textDocument/diagnostic` request to the language server for the
    /// scheduled buffer. Returns false because the new diagnostics arrive
    /// asynchronously — the response handler will trigger any redraw.
    pub fn check_diagnostic_pull_timer(&mut self) -> bool {
        let Some((buffer_id, trigger_time)) = self.scheduled_diagnostic_pull else {
            return false;
        };

        if std::time::Instant::now() < trigger_time {
            return false;
        }

        self.scheduled_diagnostic_pull = None;

        let Some(metadata) = self.buffer_metadata.get(&buffer_id) else {
            return false;
        };
        let Some(uri) = metadata.file_uri().cloned() else {
            return false;
        };
        let Some(language) = self.buffers.get(&buffer_id).map(|s| s.language.clone()) else {
            return false;
        };

        self.pull_diagnostics_for_uri(&language, &uri);

        false
    }

    /// Send a `textDocument/diagnostic` pull request for `uri` to **every**
    /// diagnostic-capable server for `language`, each with its own last
    /// `result_id`.
    ///
    /// `Diagnostics` is a merged feature, so when several servers pull-serve
    /// the same language (e.g. `ruff` + `ty` for Python) each one must be
    /// re-pulled — pulling only the first-listed server leaves the others'
    /// diagnostics (type errors, in the reported case) stale until restart
    /// (sinelaw/fresh#2615). Servers that never advertised `diagnosticProvider`
    /// drop the request on the async side, so fanning out to every eligible
    /// handle is safe.
    pub(crate) fn pull_diagnostics_for_uri(
        &mut self,
        language: &str,
        uri: &crate::app::types::LspUri,
    ) {
        // Snapshot the eligible servers first so we can read
        // `diagnostic_result_ids` and bump request ids without holding the
        // `&mut self.lsp` borrow that `handles_for_feature_mut` needs.
        let servers: Vec<ServerKey> = self
            .lsp
            .handles_for_feature(language, crate::types::LspFeature::Diagnostics)
            .into_iter()
            .map(|sh| sh.key())
            .collect();
        if servers.is_empty() {
            return;
        }

        let mut plan: Vec<(ServerKey, u64, Option<String>)> = Vec::with_capacity(servers.len());
        for server in servers {
            let previous_result_id = self
                .diagnostic_result_ids
                .get(uri.as_str())
                .and_then(|m| m.get(&server))
                .cloned();
            let request_id = self.next_lsp_request_id;
            self.next_lsp_request_id += 1;
            plan.push((server, request_id, previous_result_id));
        }

        let lsp = &mut self.lsp;
        for sh in lsp.handles_for_feature_mut(language, crate::types::LspFeature::Diagnostics) {
            let key = sh.key();
            let Some((_, request_id, previous_result_id)) =
                plan.iter().find(|(server, _, _)| *server == key)
            else {
                continue;
            };
            if let Err(e) = sh.handle.document_diagnostic(
                *request_id,
                uri.as_uri().clone(),
                previous_result_id.clone(),
            ) {
                tracing::debug!(
                    "Failed to pull diagnostics for {} from '{}': {}",
                    uri.as_str(),
                    sh.name,
                    e
                );
            } else {
                tracing::debug!(
                    "Pulling diagnostics for {} from '{}' (request_id={})",
                    uri.as_str(),
                    sh.name,
                    request_id
                );
            }
        }
    }

    /// Open a local file in this window (always uses local filesystem,
    /// not remote). Used for opening files like the warning log when
    /// the editor is connected to a remote server. Returns the buffer
    /// id and switches the active buffer to it (via
    /// [`Window::set_active_buffer`], so no plugin hook fires — the
    /// Editor caller is responsible for re-firing
    /// `buffer_activated` if the hook is required).
    pub fn open_local_file(&mut self, path: &std::path::Path) -> anyhow::Result<BufferId> {
        // Resolve relative paths against this window's root.
        let resolved_path = if path.is_relative() {
            self.root.join(path)
        } else {
            path.to_path_buf()
        };

        // Save user-visible path for language detection before canonicalizing.
        let display_path = resolved_path.clone();

        // Canonicalize the path.
        let canonical_path = resolved_path
            .canonical()
            .unwrap_or_else(|_| resolved_path.clone());
        let path = canonical_path.as_path();

        // Check if already open.
        let already_open = self
            .buffers
            .iter()
            .find(|(_, state)| state.buffer.file_path() == Some(path))
            .map(|(id, _)| *id);

        if let Some(id) = already_open {
            self.set_active_buffer(id);
            return Ok(id);
        }

        // Create new buffer.
        let buffer_id = self.alloc_buffer_id();

        // Load from canonical path (for I/O and dedup), detect language from
        // display path (for glob pattern matching against user-visible names).
        let buffer = crate::model::buffer::Buffer::load_from_file_for_editing(
            &canonical_path,
            self.config().editor.large_file_threshold_bytes as usize,
            std::sync::Arc::clone(&self.resources.local_filesystem),
        )?;
        let first_line = buffer.first_line_lossy();
        let detected =
            crate::primitives::detected_language::DetectedLanguage::from_path_with_fallback(
                &display_path,
                first_line.as_deref(),
                &self.resources.grammar_registry,
                &self.config().languages,
                self.config().default_language.as_deref(),
                buffer.filesystem().as_ref(),
            );
        let state = crate::state::EditorState::from_buffer_with_language(buffer, detected);

        // A log of the editor's own, which the server does not have.
        self.buffers.insert(buffer_id, state, Backing::ReadOnlyFile);
        self.event_logs
            .insert(buffer_id, crate::model::event::EventLog::new());

        // Create metadata.
        let metadata = crate::app::types::BufferMetadata::with_file(
            &*std::sync::Arc::clone(&self.authority().filesystem),
            path.to_path_buf(),
            &display_path,
            &self.root,
            self.authority().programs().path_translation.as_ref(),
            self.config().editor.auto_read_only,
        );
        self.buffer_metadata.insert(buffer_id, metadata);

        // Add to preferred split's tabs (avoids labeled splits like sidebars).
        let target_split = self.preferred_split_for_file();
        let line_wrap = self.resolve_line_wrap_for_buffer(buffer_id);
        let wrap_column = self.resolve_wrap_column_for_buffer(buffer_id);
        // Snapshot config values before taking the mutable view-states borrow
        // so the closure body doesn't have to re-borrow `self`.
        let cfg = self.config().editor.clone();
        if let Some(view_state) = self.split_view_states_mut().get_mut(&target_split) {
            view_state.add_buffer(buffer_id);
            let buf_state = view_state.ensure_buffer_state(buffer_id);
            buf_state.apply_config_defaults(crate::view::split::ViewConfigDefaults {
                line_numbers: cfg.line_numbers,
                highlight_current_line: cfg.highlight_current_line,
                line_wrap,
                wrap_indent: cfg.wrap_indent,
                wrap_column,
                rulers: cfg.rulers,
                scroll_offset: cfg.scroll_offset,
            });
        }

        self.set_active_buffer(buffer_id);

        let display_name = path.display().to_string();
        self.set_status_message(fresh_i18n::t!("buffer.opened", name = display_name).to_string());

        Ok(buffer_id)
    }

    /// Mark a buffer in this window as read-only (or writable), keeping
    /// the per-buffer metadata `read_only` flag and the editor state's
    /// `editing_disabled` flag in sync. A file that is no document of the
    /// workspace server's stays read-only: nothing could save it.
    pub fn mark_buffer_read_only(&mut self, buffer_id: BufferId, read_only: bool) {
        let read_only = read_only || self.is_file_without_document(buffer_id);
        if let Some(metadata) = self.buffer_metadata.get_mut(&buffer_id) {
            metadata.read_only = read_only;
        }
        if let Some(state) = self.buffers.get_mut(&buffer_id) {
            state.editing_disabled = read_only;
        }
    }

    /// Clear all warning indicators for this window (general + LSP) and
    /// post a "Warnings cleared" status message.
    pub fn clear_warnings(&mut self) {
        self.warning_domains.general.clear();
        self.warning_domains.lsp.clear();
        self.set_status_message("Warnings cleared".to_string());
    }

    /// Recompute the LSP warning-domain level for this window from its
    /// `lsp_server_statuses` map. Called whenever a server transitions
    /// state.
    pub fn update_lsp_warning_domain(&mut self) {
        // Clone to release the immutable borrow before mutating warning_domains.
        let statuses = self.lsp_server_statuses.clone();
        self.warning_domains.lsp.update_from_statuses(&statuses);
    }

    /// Check if semantic highlight debounce timer has expired for any
    /// buffer in this window. Returns true if a redraw is needed because
    /// the debounce period has elapsed and semantic highlights need to
    /// be recomputed.
    pub fn check_semantic_highlight_timer(&self) -> bool {
        self.buffers.any_needs_semantic_redraw()
    }

    /// If an active search has placed the cursor inside a match, return that
    /// match's byte range.  Used by Ctrl-D ("Add cursor at next match") so a
    /// substring search drives the selection — instead of expanding to the
    /// whole word — when the user presses Ctrl-D right after searching
    /// (issue #1697).
    pub fn search_match_at_primary_cursor(&self) -> Option<std::ops::Range<usize>> {
        let search_state = self.search_state.as_ref()?;
        let pos = self.active_cursors().primary().position;
        let idx = match search_state.matches.binary_search(&pos) {
            Ok(i) => i,
            Err(0) => return None,
            Err(i) => i - 1,
        };
        let start = search_state.matches[idx];
        let len = *search_state.match_lengths.get(idx)?;
        if pos < start + len {
            Some(start..start + len)
        } else {
            None
        }
    }

    /// Whether the status bar's `{search_nav}` arrows are shown this frame:
    /// while a search is active for the active buffer. O(1), read per frame.
    ///
    /// Hidden:
    /// - in a buffer other than the one searched. `search_state` belongs to
    ///   the window and survives a tab switch, so the buffer it was
    ///   collected from (`collected_from.0`) is what says whether it is this
    ///   one. Only the buffer, not the version it carries alongside: an edit
    ///   does not end the search, it makes Find Next search again
    ///   (`find_match_in_direction`), which is exactly what an arrow click
    ///   should still offer.
    /// - during an interactive query replace. The y/n/a/c prompt is modal
    ///   over the keyboard (`QueryReplaceConfirmInputHandler`), so a click
    ///   on the bar is the one way to run Find Next there — and it would
    ///   move the cursor and the match mark off the match
    ///   `InteractiveReplaceState::current_match_pos` still names, which is
    ///   the one the next `y` replaces. The prompt would then be asking
    ///   about a match that is no longer the one on screen.
    /// - while a large-file search is still scanning: there is nothing to
    ///   step through until it finishes.
    pub fn search_nav_shown(&self) -> bool {
        self.search_state
            .as_ref()
            .is_some_and(|s| s.collected_from.0 == self.active_buffer())
            && self.interactive_replace_state.is_none()
            && self.search_scan.is_none()
    }

    /// Update search highlights in the visible viewport for the active
    /// buffer. Caller passes theme colors as parameters because `theme`
    /// is editor-global (not yet on `Window.resources`).
    pub fn update_search_highlights(
        &mut self,
        query: &str,
        search_fg: ratatui::style::Color,
        search_bg: ratatui::style::Color,
    ) {
        if query.is_empty() {
            self.clear_search_highlights();
            return;
        }
        // Share the one search-query builder so highlight anchoring (`^`/`$`
        // line-matching) stays consistent with the actual search results.
        let Ok(search_query) = self.search_query(query) else {
            self.clear_search_highlights();
            return;
        };
        let ns = self.search_namespace.clone();
        let (_, mut visible) = self.visible_search_range();
        // A search scoped to a selection acts only on the matches inside it, so
        // only those light up, and above the selection, whose background would
        // hide them otherwise.
        let scoped = self.pending_search_range.is_some();
        if let Some(scope) = self.pending_search_range.as_ref() {
            visible = visible.start.max(scope.start)..visible.end.min(scope.end);
            visible.end = visible.end.max(visible.start);
        }

        let state = self.active_state_mut();
        state.overlays.clear_namespace(&ns, &mut state.marker_list);
        let found = state
            .buffer
            .find_regex_matches(&search_query, visible, usize::MAX)
            .unwrap_or_default();
        for (pos, len) in found {
            let mut overlay = crate::view::overlay::Overlay::search_match(
                &mut state.marker_list,
                pos..pos + len,
                ns.clone(),
                search_fg,
                search_bg,
            );
            // Only with a background of its own: one without, drawn above,
            // would let the selection color cover the current match too.
            if scoped && search_bg != ratatui::style::Color::Reset {
                overlay = overlay.with_above_selection();
            }
            state.overlays.add(overlay);
        }
    }

    /// Re-evaluate committed search highlights around an edited region.
    ///
    /// Search-match overlays are anchored by markers that merely *track*
    /// byte positions through edits; they never re-check whether the text
    /// they cover still matches the query. So editing inside a highlighted
    /// match (or typing against its boundary, which can break a `\b`
    /// whole-word rule) would leave a stale highlight on text that no
    /// longer matches. This recomputes matches on just the line(s) touched
    /// by the edit and swaps the search overlays in that span, so highlights
    /// drop and appear exactly where the text starts/stops matching.
    ///
    /// `edit_start` / `edit_new_len` are in post-edit byte coordinates (for
    /// a deletion, `edit_new_len` is 0). Bounded to the affected lines to
    /// keep it viewport-localized rather than a full-buffer rescan.
    pub fn reevaluate_search_overlays_around(
        &mut self,
        edit_start: usize,
        edit_new_len: usize,
        search_fg: ratatui::style::Color,
        search_bg: ratatui::style::Color,
    ) {
        // The query as it was searched for: a flag toggled since must not
        // change what the search's highlights match.
        let search_query = match self.search_state.as_ref() {
            Some(ss) if !ss.query.is_empty() => ss.search_query.clone(),
            _ => return,
        };
        let ns = self.search_namespace.clone();

        let state = self.active_state_mut();
        let buf_len = state.buffer.len();
        let edit_start = edit_start.min(buf_len);
        let edit_end = edit_start.saturating_add(edit_new_len).min(buf_len);

        // Expand the edited span to the line(s) it touches, so word-boundary
        // context on either side of the edit is included — but no further
        // than the viewport would read: a line can be the whole file.
        const CAP: usize = VISIBLE_WINDOW_SCAN_BYTES;
        let win_start = state
            .buffer
            .prev_line_start_within(edit_start, CAP)
            .unwrap_or(edit_start.saturating_sub(CAP));
        let win_end = state
            .buffer
            .next_line_start_within(edit_end, CAP)
            .unwrap_or_else(|| edit_end.saturating_add(CAP).min(buf_len));

        // Widen again over any match reaching past those lines: the swap
        // below drops every overlay it touches, and the rescan can only
        // re-add what it sees whole.
        let span =
            state
                .overlays
                .namespace_replacement_span(&ns, win_start..win_end, &state.marker_list);
        let start_line = state.buffer.get_line_number(span.start.min(buf_len));
        let end_line = state.buffer.get_line_number(span.end.min(buf_len));
        let win_start = state.buffer.line_start_offset(start_line).unwrap_or(0);
        let win_end = state
            .buffer
            .line_start_offset(end_line + 1)
            .unwrap_or(buf_len)
            .min(buf_len);

        let found = state
            .buffer
            .find_regex_matches(&search_query, win_start..win_end, usize::MAX)
            .unwrap_or_default();

        let mut new_overlays = Vec::new();
        let mut new_ranges = Vec::new();
        for (pos, len) in found {
            new_ranges.push(pos..pos + len);
            new_overlays.push(crate::view::overlay::Overlay::search_match(
                &mut state.marker_list,
                pos..pos + len,
                ns.clone(),
                search_fg,
                search_bg,
            ));
        }

        state.overlays.replace_range_in_namespace(
            &ns,
            &(win_start..win_end),
            new_overlays,
            &mut state.marker_list,
        );

        // The current-match mark follows the same rule: once the edit leaves
        // it on text that is no longer a match, it goes. An empty mark (the
        // current match was deleted) stays, since find-next reads it.
        if let Some(mark) = self.current_search_match_range() {
            let in_window = mark.start < win_end && mark.end > win_start;
            if !mark.is_empty() && in_window && !new_ranges.contains(&mark) {
                self.clear_current_search_match();
            }
        }
    }

    // ---- File-explorer leaf delegators ----

    /// Extend the file-explorer selection upward.
    pub fn file_explorer_extend_selection_up(&mut self) {
        if let Some(explorer) = self.file_explorer.as_mut() {
            explorer.extend_selection_up();
        }
    }

    /// Extend the file-explorer selection downward.
    pub fn file_explorer_extend_selection_down(&mut self) {
        if let Some(explorer) = self.file_explorer.as_mut() {
            explorer.extend_selection_down();
        }
    }

    /// Toggle the selection state of the focused file-explorer entry.
    pub fn file_explorer_toggle_select(&mut self) {
        if let Some(explorer) = self.file_explorer.as_mut() {
            explorer.toggle_select();
        }
    }

    /// Select every visible entry in the file explorer.
    pub fn file_explorer_select_all(&mut self) {
        if let Some(explorer) = self.file_explorer.as_mut() {
            explorer.select_all();
        }
    }

    /// Push a character onto the file-explorer search filter.
    pub fn file_explorer_search_push_char(&mut self, c: char) {
        if let Some(explorer) = self.file_explorer.as_mut() {
            explorer.search_push_char(c);
        }
    }

    /// Pop the last character from the file-explorer search filter.
    pub fn file_explorer_search_pop_char(&mut self) {
        if let Some(explorer) = self.file_explorer.as_mut() {
            explorer.search_pop_char();
        }
    }

    // ---- LSP scheduling helpers ----

    /// Schedule a folding-range refresh for a buffer (debounced). The
    /// debounce window timestamp is stored on the window's per-buffer
    /// folding-ranges debounce map.
    pub fn schedule_folding_ranges_refresh(&mut self, buffer_id: BufferId) {
        const FOLDING_RANGES_DEBOUNCE_MS: u64 = 300;
        let next_time = std::time::Instant::now()
            + std::time::Duration::from_millis(FOLDING_RANGES_DEBOUNCE_MS);
        self.folding_ranges_debounce.insert(buffer_id, next_time);
    }

    /// Schedule a full semantic-tokens refresh for a buffer (debounced).
    /// No-op when `enable_semantic_tokens_full` is off in the active
    /// config.
    pub fn schedule_semantic_tokens_full_refresh(&mut self, buffer_id: BufferId) {
        const SEMANTIC_TOKENS_FULL_DEBOUNCE_MS: u64 = 500;
        if !self.resources.config.editor.enable_semantic_tokens_full {
            return;
        }
        let next_time = std::time::Instant::now()
            + std::time::Duration::from_millis(SEMANTIC_TOKENS_FULL_DEBOUNCE_MS);
        self.semantic_tokens_full_debounce
            .insert(buffer_id, next_time);
    }

    /// Forget that `buffer_id`'s semantic tokens are up to date, so the next
    /// full / range request is actually sent even though the buffer has not
    /// changed. Used when the server sends `workspace/semanticTokens/refresh`
    /// or (re)starts. The displayed highlights are kept until the new
    /// response replaces them.
    ///
    /// Requests already in flight are cancelled and forgotten (a late
    /// response is then ignored as unknown): they were computed before
    /// whatever prompted the refresh, and letting them land would mark the
    /// buffer fresh again. `forget_result_id` drops the delta baseline — see
    /// `EditorState::mark_semantic_tokens_stale`.
    pub(crate) fn invalidate_semantic_tokens(
        &mut self,
        buffer_id: BufferId,
        forget_result_id: bool,
    ) {
        let Some(state) = self.buffers.get_mut(&buffer_id) else {
            return;
        };
        state.mark_semantic_tokens_stale(forget_result_id);
        let language = state.language.clone();

        let mut superseded = Vec::new();
        if let Some((request_id, _, _)) = self.semantic_tokens_in_flight.remove(&buffer_id) {
            self.pending_semantic_token_requests.remove(&request_id);
            superseded.push(request_id);
        }
        if let Some((request_id, _, _, _)) = self.semantic_tokens_range_in_flight.remove(&buffer_id)
        {
            self.pending_semantic_token_range_requests
                .remove(&request_id);
            superseded.push(request_id);
        }
        if !superseded.is_empty() {
            if let Some(sh) = self
                .lsp
                .handle_for_feature_mut(&language, LspFeature::SemanticTokens)
            {
                for request_id in superseded {
                    if let Err(e) = sh.handle.cancel_request(request_id) {
                        tracing::debug!("Failed to cancel semantic token request: {}", e);
                    }
                }
            }
        }
        self.semantic_tokens_range_applied.remove(&buffer_id);
        self.semantic_tokens_range_last_request.remove(&buffer_id);
    }

    /// Forward incremental LSP `didChange` notifications for `buffer_id`
    /// to every server registered for the buffer's language. Sends
    /// `didOpen` first when a server hasn't yet seen this buffer, and
    /// reschedules diagnostic / inlay-hint pulls.
    ///
    /// Pure per-window operation: every piece of state it touches
    /// (`buffer_metadata`, `buffers`, the LSP manager, debounce maps)
    /// lives on `Window`. Editor-side wrappers exist only as forwarding
    /// shims for legacy call sites.
    pub(crate) fn send_lsp_changes_for_buffer(
        &mut self,
        buffer_id: BufferId,
        changes: Vec<lsp_types::TextDocumentContentChangeEvent>,
    ) {
        let _sent = self.send_lsp_changes_inner(buffer_id, changes, None);
    }

    /// Whether a `didChange` for this buffer could reach a server at all.
    ///
    /// The side-effect-free head of [`Self::send_lsp_changes_inner`]'s guard:
    /// the metadata exists, LSP is enabled for the buffer, it has a URI to be
    /// named by, and its state is still around. It deliberately stops short of
    /// `try_spawn`, which can start a server — this only answers "would that
    /// call have anywhere to go", never causes one.
    ///
    /// It exists so the caller can ask *before* deriving the change set.
    /// Building one converts byte offsets to LSP's UTF-16 positions, which
    /// costs a read of the line up to the cursor — 18 MB per keystroke on a
    /// file that is one long line, measured — and the empty fallback below is
    /// worse still, since it snapshots the whole document. Both were being
    /// paid on every edit and then dropped here.
    pub(crate) fn lsp_change_could_be_sent(&self, buffer_id: BufferId) -> bool {
        let Some(metadata) = self.buffer_metadata.get(&buffer_id) else {
            return false;
        };
        metadata.lsp_enabled
            && metadata.file_uri().is_some()
            && self.buffers.get(&buffer_id).is_some()
    }

    /// `resync_only` (the ids of the servers being repaired) restricts the
    /// send to those of them whose copy of the document is known to have
    /// diverged, so a repair pass cannot disturb servers that are still in
    /// sync (#3038), nor one still waiting out its backoff (#3794).
    fn send_lsp_changes_inner(
        &mut self,
        buffer_id: BufferId,
        changes: Vec<lsp_types::TextDocumentContentChangeEvent>,
        resync_only: Option<&[u64]>,
    ) -> bool {
        const INLAY_HINTS_DEBOUNCE_MS: u64 = 500;

        if changes.is_empty() {
            return false;
        }
        // The workspace server tells its servers of its document's edits, but
        // the diagnostics and hints of the edited text are asked for here, as
        // below; the send itself goes on for the servers this editor is the
        // one to tell ([`ServerHandle::told_from_here`], #3970).
        let workspace_synced = self.lsp_synced_by_server(buffer_id);
        if workspace_synced {
            self.scheduled_diagnostic_pull = Some((
                buffer_id,
                std::time::Instant::now() + std::time::Duration::from_millis(1000),
            ));
            if self.resources.config.editor.enable_inlay_hints {
                self.scheduled_inlay_hints_request = Some((
                    buffer_id,
                    std::time::Instant::now()
                        + std::time::Duration::from_millis(INLAY_HINTS_DEBOUNCE_MS),
                ));
            }
            let has_own = self
                .buffers
                .get(&buffer_id)
                .is_some_and(|state| self.lsp.has_own_handles(&state.language));
            if !has_own {
                return false;
            }
        }

        let metadata = match self.buffer_metadata.get(&buffer_id) {
            Some(m) => m,
            None => {
                tracing::debug!(
                    "send_lsp_changes_for_buffer: no metadata for buffer {:?}",
                    buffer_id
                );
                return false;
            }
        };

        if !metadata.lsp_enabled {
            tracing::debug!("send_lsp_changes_for_buffer: LSP disabled for this buffer");
            return false;
        }

        let uri = match metadata.file_uri() {
            Some(u) => u.clone(),
            None => {
                tracing::debug!(
                    "send_lsp_changes_for_buffer: no URI for buffer (not a file or URI creation failed)"
                );
                return false;
            }
        };
        let file_path = metadata.file_path().cloned();
        // Keyed the way the LSP handle keys its own document tables, so the
        // desync lookup below matches regardless of how the buffer was opened.
        let path_for_resync = std::path::PathBuf::from(uri.as_uri().path().as_str());

        let language = match self.buffers.get(&buffer_id).map(|s| s.language.clone()) {
            Some(l) => l,
            None => {
                tracing::debug!(
                    "send_lsp_changes_for_buffer: no buffer state for {:?}",
                    buffer_id
                );
                return false;
            }
        };

        tracing::trace!(
            "send_lsp_changes_for_buffer: sending {} changes to {} in single didChange notification",
            changes.len(),
            uri.as_str()
        );

        use crate::services::lsp::manager::LspSpawnResult;
        let lsp = &mut self.lsp;

        if lsp.try_spawn(&language, file_path.as_deref()) != LspSpawnResult::Spawned {
            // Every edit of a buffer with no server lands here: `trace` (#3899).
            tracing::trace!(
                "send_lsp_changes_for_buffer: LSP not running for {} (auto_start disabled)",
                language
            );
            return false;
        }

        let handles_needing_open: Vec<_> = {
            let Some(metadata) = self.buffer_metadata.get(&buffer_id) else {
                return false;
            };
            lsp.get_handles(&language)
                .into_iter()
                // A workspace server's own servers are opened with the
                // document there, not from here (#3970).
                .filter(|sh| sh.told_from_here(workspace_synced))
                .filter(|sh| !metadata.lsp_opened_with.contains(&sh.handle.id()))
                .map(|sh| (sh.name.clone(), sh.handle.id()))
                .collect()
        };

        if !handles_needing_open.is_empty() {
            let text = match self
                .buffers
                .get(&buffer_id)
                .and_then(|s| s.buffer.to_string())
            {
                Some(t) => t,
                None => {
                    tracing::debug!(
                        "send_lsp_changes_for_buffer: buffer text not available for didOpen"
                    );
                    return false;
                }
            };

            let lsp = &mut self.lsp;
            let mut opened: Vec<u64> = Vec::new();
            for sh in lsp.get_handles_mut(&language) {
                if handles_needing_open
                    .iter()
                    .any(|(_, id)| *id == sh.handle.id())
                {
                    if let Err(e) =
                        sh.handle
                            .did_open(uri.as_uri().clone(), text.clone(), language.clone())
                    {
                        tracing::warn!(
                            "Failed to send didOpen to '{}' before didChange: {}",
                            sh.name,
                            e
                        );
                    } else {
                        tracing::debug!(
                            "Sent didOpen for {} to LSP handle '{}' before didChange",
                            uri.as_str(),
                            sh.name
                        );
                        opened.push(sh.handle.id());
                    }
                }
            }

            // Only a didOpen that was actually queued may be recorded as sent.
            // Marking a dropped one would leave the buffer permanently invisible
            // to that server: the task discards every later didChange for a
            // document it never opened, and nothing would ever retry the open.
            if let Some(metadata) = self.buffer_metadata.get_mut(&buffer_id) {
                for handle_id in &opened {
                    metadata.lsp_opened_with.insert(*handle_id);
                }
            }

            // didOpen already contains the full current buffer content, so we must
            // NOT also send didChange (which carries pre-edit incremental changes).
            // Sending both would corrupt the server's view of the document.
            return false;
        }

        // A server that fell behind far enough for a `didChange` to be dropped
        // holds a document that no longer matches this buffer. What each server
        // should be sent is decided by `sync_policy`; assembling the whole
        // buffer is only worth it if some server is actually going to be sent
        // it (#3038).
        use crate::services::lsp::sync_policy::ChangeToSend;
        let change_to_send = |sh: &crate::services::lsp::manager::ServerHandle, text_available| {
            sh.change_to_send(&path_for_resync, text_available, resync_only.is_some())
        };
        let targeted = |sh: &crate::services::lsp::manager::ServerHandle| {
            sh.told_from_here(workspace_synced)
                && resync_only.is_none_or(|ids| ids.contains(&sh.handle.id()))
        };
        let resync_text = self
            .lsp
            .get_handles(&language)
            .iter()
            .filter(|sh| targeted(sh))
            .any(|sh| change_to_send(sh, true) == ChangeToSend::FullText)
            .then(|| {
                self.buffers
                    .get(&buffer_id)
                    .and_then(|s| s.buffer.to_string())
            })
            .flatten();

        let lsp = &mut self.lsp;
        let mut any_sent = false;
        for sh in lsp.get_handles_mut(&language) {
            if !targeted(sh) {
                continue;
            }
            let outgoing = match change_to_send(sh, resync_text.is_some()) {
                ChangeToSend::FullText => {
                    if sh.handle.needs_full_resync(&path_for_resync) {
                        tracing::info!(
                            "Resending full text of {} to '{}' after a dropped notification",
                            uri.as_str(),
                            sh.name
                        );
                    }
                    vec![lsp_types::TextDocumentContentChangeEvent {
                        range: None,
                        range_length: None,
                        text: resync_text.clone().unwrap_or_default(),
                    }]
                }
                ChangeToSend::Incremental => changes.clone(),
                ChangeToSend::Skip => continue,
            };
            if let Err(e) = sh.handle.did_change(uri.as_uri().clone(), outgoing) {
                tracing::warn!("Failed to send didChange to '{}': {}", sh.name, e);
            } else {
                any_sent = true;
            }
        }

        // Re-derive the merged diagnostics at the buffer's current version so
        // hover, the diagnostics panel, and plugin snapshots track the text
        // between server re-publishes. A server (e.g. rust-analyzer's cargo
        // checkOnSave) only re-publishes on save; the diagnostic overlays ride
        // their markers in the meantime, and this keeps the raw readers aligned
        // with them by mapping the anchors forward through `CoordMap` — no
        // dependency on the LSP change payload, so it covers every edit kind
        // including bulk edits and undo/redo (#2602).
        self.recompute_merged_diagnostics(uri.as_str());

        if any_sent {
            tracing::trace!("Successfully sent batched didChange to LSP");

            if let Some(state) = self.buffers.get(&buffer_id) {
                if let Some(path) = state.buffer.file_path() {
                    crate::services::lsp::diagnostics::invalidate_cache_for_file(
                        &path.to_string_lossy(),
                    );
                }
            }

            self.scheduled_diagnostic_pull = Some((
                buffer_id,
                std::time::Instant::now() + std::time::Duration::from_millis(1000),
            ));

            if self.resources.config.editor.enable_inlay_hints {
                self.scheduled_inlay_hints_request = Some((
                    buffer_id,
                    std::time::Instant::now()
                        + std::time::Duration::from_millis(INLAY_HINTS_DEBOUNCE_MS),
                ));
            }
        }

        any_sent
    }

    /// Tell every server that had this buffer open that the document is gone.
    ///
    /// Without this the server keeps serving a document the editor has thrown
    /// away — including any unsaved edits the user discarded by closing it —
    /// and the task's version record keeps the path, so reopening the file
    /// sends a `didOpen` the task discards as a duplicate and the stale copy
    /// survives the reopen. `didClose` is what makes the task forget the
    /// version, so the next open is accepted (#3038).
    ///
    /// `workspace_synced` is whether a workspace server was keeping this
    /// buffer's document in step ([`ServerHandle::told_from_here`]), which
    /// the caller has to answer before it releases the document there — by
    /// the time this runs, the buffer is no longer one of that server's.
    /// Closing its servers from here takes the document away from every
    /// other client still editing it: the client forgets the version, and
    /// every later change for it is discarded as a document that was never
    /// opened (#3970).
    pub(crate) fn notify_lsp_buffer_closed(&mut self, buffer_id: BufferId, workspace_synced: bool) {
        let Some(metadata) = self.buffer_metadata.get(&buffer_id) else {
            return;
        };
        if metadata.lsp_opened_with.is_empty() {
            return;
        }
        let Some(uri) = metadata.file_uri().cloned() else {
            return;
        };
        let opened_with: Vec<u64> = metadata.lsp_opened_with.iter().copied().collect();

        for sh in self.lsp.all_handles_mut() {
            if !sh.told_from_here(workspace_synced) {
                continue;
            }
            if !opened_with.contains(&sh.handle.id()) {
                continue;
            }
            if let Err(e) = sh.handle.did_close(uri.as_uri().clone()) {
                // The handle records the document for a retry from the repair
                // pass, so a refused close is not the end of it.
                tracing::warn!("Failed to send didClose to '{}': {}", sh.name, e);
            }
        }
    }

    /// Re-send the full text of any document whose `didChange` stream was
    /// broken by a dropped notification, once the server's command queue has
    /// room again.
    ///
    /// [`Window::send_lsp_changes_for_buffer`] already promotes the next edit
    /// to a full-text replacement, but a user who stops typing after the burst
    /// would otherwise leave the server stuck on a document it can never be
    /// corrected on. Returns whether anything was resent (#3038).
    ///
    /// Cheap on the healthy path: no server has desynced documents, so this is
    /// one lock and an `is_empty` check per handle.
    pub(crate) fn resync_desynced_lsp_documents(&mut self) -> bool {
        // A save the server never saw leaves it having skipped whatever it
        // only runs on save. The handle kept the text as it was at save time,
        // so this needs nothing from the buffer.
        let mut acted = self
            .lsp
            .all_handles()
            .iter()
            .fold(false, |acted, sh| acted | sh.handle.retry_pending_saves());

        // Only servers with room for the notification are worth doing work
        // for; the rest are still backed up and would reject it, so they are
        // left for a later tick rather than rebuilding the payload every frame.
        // A server still waiting out its backoff is left alone; the others
        // are repaired regardless.
        let now = std::time::Instant::now();
        let mut desynced_servers: Vec<u64> = Vec::new();
        let mut stale: Vec<(u64, std::path::PathBuf)> = Vec::new();
        for sh in self.lsp.all_handles() {
            let id = sh.handle.id();
            let paths = sh.handle.desynced_documents();
            if paths.is_empty() {
                continue;
            }
            desynced_servers.push(id);
            if sh.handle.has_command_capacity() && self.lsp_resync_backoff.ready(id, now) {
                stale.extend(paths.into_iter().map(|path| (id, path)));
            }
        }
        self.lsp_resync_backoff.retain(&desynced_servers);
        if stale.is_empty() {
            return acted;
        }
        let repairing: Vec<u64> = stale.iter().map(|(id, _)| *id).collect();

        let buffer_for_path = |path: &std::path::Path| {
            self.buffer_metadata.iter().find_map(|(id, meta)| {
                meta.file_uri()
                    .filter(|u| std::path::Path::new(u.as_uri().path().as_str()) == path)
                    .map(|_| *id)
            })
        };

        // A diverged document with no buffer left open cannot be repaired —
        // there is no text to rebuild it from, and it would otherwise be
        // retried on every tick for the life of the process. Closing it is the
        // repair: the server drops its stale copy, and because the task also
        // forgets the document's version, a later reopen is accepted as a
        // fresh didOpen carrying the full text.
        let orphaned: Vec<(u64, std::path::PathBuf)> = stale
            .iter()
            .filter(|(_, path)| buffer_for_path(path).is_none())
            .cloned()
            .collect();
        for (handle_id, path) in orphaned {
            let Some(uri) = crate::services::lsp::manager::path_to_uri(
                self.authority().filesystem.style(),
                &path,
            ) else {
                continue;
            };
            if let Some(sh) = self
                .lsp
                .all_handles_mut()
                .into_iter()
                .find(|sh| sh.handle.id() == handle_id)
            {
                match sh.handle.did_close(uri) {
                    Ok(()) => {
                        tracing::info!(
                            "Closing {} on '{}': its copy diverged and the buffer is gone",
                            path.display(),
                            sh.name
                        );
                        acted = true;
                    }
                    Err(e) => tracing::warn!("Failed to send didClose to '{}': {}", sh.name, e),
                }
            }
        }

        // The send needs a non-empty change list to do anything; the payload
        // is discarded in favour of the full text as soon as the policy sees
        // the handle is desynced, so its contents don't matter beyond being a
        // well-formed no-op edit at the buffer start.
        let mut buffers: Vec<BufferId> = Vec::new();
        for (_, path) in &stale {
            if let Some(id) = buffer_for_path(path) {
                if !buffers.contains(&id) {
                    buffers.push(id);
                }
            }
        }

        for buffer_id in buffers {
            let start = lsp_types::Position::new(0, 0);
            acted |= self.send_lsp_changes_inner(
                buffer_id,
                vec![lsp_types::TextDocumentContentChangeEvent {
                    range: Some(lsp_types::Range::new(start, start)),
                    range_length: None,
                    text: String::new(),
                }],
                Some(&repairing),
            );
        }

        // A server whose documents are still flagged was attempted and
        // refused; it waits longer before each further attempt instead of
        // being retried every frame. One that took them starts afresh.
        for sh in self.lsp.all_handles() {
            let id = sh.handle.id();
            if repairing.contains(&id) {
                let still_stale = !sh.handle.desynced_documents().is_empty();
                self.lsp_resync_backoff.record(id, still_stale, now);
            }
        }
        acted
    }

    /// The open buffer showing `uri`, if any. Diagnostics are keyed by URI but
    /// only an open buffer has a `CoordMap`/marker tree to map positions with.
    fn buffer_id_for_uri(&self, uri: &str) -> Option<BufferId> {
        self.buffer_metadata
            .iter()
            .find_map(|(id, meta)| meta.file_uri().filter(|u| u.as_str() == uri).map(|_| *id))
    }

    /// Rebuild `stored_diagnostics[uri]` from the anchored push/pull stores,
    /// mapping every diagnostic forward to the buffer's current version via
    /// `CoordMap` (the same shift the overlays' markers apply). This is the
    /// single materialisation point for the merged view: it runs on every
    /// publish/pull and on every edit, so the raw readers (hover, panel, plugin
    /// snapshots) never observe a stale position. Overlays are left to ride
    /// their markers and are only rebuilt on a real publish (#2602).
    ///
    /// Returns the merged diagnostics (current positions) for the caller to
    /// apply as overlays; empty when the URI has none.
    pub(crate) fn recompute_merged_diagnostics(&mut self, uri: &str) -> Vec<lsp_types::Diagnostic> {
        let state = self
            .buffer_id_for_uri(uri)
            .and_then(|id| self.buffers.get(&id));

        let mut merged = Vec::new();
        if let Some(server_map) = self.stored_push_diagnostics.get(uri) {
            for entries in server_map.values() {
                merged.extend(entries.iter().map(|e| e.at_current_version(state)));
            }
        }
        if let Some(server_map) = self.stored_pull_diagnostics.get(uri) {
            for entries in server_map.values() {
                merged.extend(entries.iter().map(|e| e.at_current_version(state)));
            }
        }

        let store = Arc::make_mut(&mut self.stored_diagnostics);
        if merged.is_empty() {
            store.remove(uri);
        } else {
            store.insert(uri.to_string(), merged.clone());
        }
        merged
    }

    /// Adjust cursors in other splits that share the same buffer after
    /// an edit. The split that originated the event already had its
    /// cursors moved by `BufferState::apply`; this method walks every
    /// other split displaying the same buffer and shifts their cursors by
    /// the edit deltas so they keep pointing at the same text instead of
    /// dangling past freshly-deleted bytes.
    ///
    /// Every edit shape funnels through the same `adjust_for_edit` loop,
    /// `BulkEdit` included. `BulkEdit` used to *assign* the originating
    /// split's new cursor position to every other split, which teleported
    /// a second view of the file to wherever the edit happened. Any
    /// multi-event editing action (transpose, move-line, toggle-comment,
    /// …) takes the bulk path even with a single cursor, so editing in
    /// one pane dragged every other pane along (issue #2878).
    pub fn adjust_other_split_cursors_for_event(&mut self, event: &Event) {
        let current_buffer_id = self.active_buffer();
        let buffer_len = self
            .buffers
            .get(&current_buffer_id)
            .map(|s| s.buffer.len())
            .unwrap_or(0);
        let Some((mgr, vs_map)) = self.buffers.splits_mut() else {
            return;
        };
        let current_split_id = mgr.active_split();
        let splits_for_buffer = mgr.splits_for_buffer(current_buffer_id);

        let adjustments: Vec<(usize, usize, usize)> = match event {
            Event::Insert { position, text, .. } => {
                vec![(*position, 0, text.len())]
            }
            Event::Delete { range, .. } => {
                vec![(range.start, range.len(), 0)]
            }
            // `edits` is sorted descending by position, which is safe to
            // replay in order: each adjustment leaves a cursor at or after
            // the edit it just shifted for, so the comparison against the
            // next (lower) edit position still reflects pre-edit order.
            Event::BulkEdit { edits, .. } => edits.clone(),
            Event::Batch { events, .. } => events
                .iter()
                .filter_map(|e| match e {
                    Event::Insert { position, text, .. } => Some((*position, 0, text.len())),
                    Event::Delete { range, .. } => Some((range.start, range.len(), 0)),
                    _ => None,
                })
                .collect(),
            _ => Vec::new(),
        };

        if adjustments.is_empty() {
            return;
        }

        for split_id in splits_for_buffer {
            if split_id == current_split_id {
                continue;
            }
            if let Some(view_state) = vs_map.get_mut(&split_id) {
                for (edit_pos, old_len, new_len) in &adjustments {
                    view_state
                        .buffer_tab_state_mut()
                        .cursors
                        .adjust_for_edit(*edit_pos, *old_len, *new_len);
                }
                // A cursor can still sit past the end when the edit shrank
                // the tail out from under it; clamp so no view holds an
                // out-of-bounds position.
                view_state.buffer_tab_state_mut().cursors.map(|cursor| {
                    cursor.position = cursor.position.min(buffer_len);
                    cursor.anchor = cursor.anchor.map(|a| a.min(buffer_len));
                });
            }
        }
    }

    /// The buffer a leaf currently shows.
    ///
    /// `SplitManager::buffer_for_split` only knows the leaves in the main
    /// split tree, so it answers `None` for a grouped buffer's inner panel
    /// (a Review Diff pane, say) — the leaf still owns a `SplitViewState`,
    /// it just isn't a node of the tree. Fall back to that view state's own
    /// active buffer, which is what `effective_active_pair` treats as
    /// authoritative for those leaves.
    pub(crate) fn buffer_for_leaf(&self, leaf_id: LeafId) -> Option<BufferId> {
        let (mgr, vs_map) = self.buffers.splits()?;
        mgr.buffer_for_split(leaf_id)
            .or_else(|| vs_map.get(&leaf_id).and_then(|vs| vs.shown_buffer()))
    }

    /// Handle scroll events using the focused split's viewport.
    ///
    /// View events (like `Scroll`) target SplitViewState rather than
    /// EditorState so scroll limits are correct when view transforms
    /// inject extra rows.
    pub(crate) fn handle_scroll_event(&mut self, line_offset: isize) {
        // Guard before resolving the split: `effective_active_pair` asserts
        // a populated split layout, which this entry point never did.
        if self.buffers.splits().is_none() {
            return;
        }
        // The *effective* active split, not the split manager's: when the
        // focus sits on an inner panel of a grouped buffer, the tree's
        // active leaf is the group host and scrolling it moves a viewport
        // the user isn't looking at while the panel stays put.
        self.handle_scroll_event_for_split(self.effective_active_split(), line_offset);
    }

    /// Body of [`Self::handle_scroll_event`], for a caller that already
    /// resolved which leaf it means to scroll.
    pub(crate) fn handle_scroll_event_for_split(
        &mut self,
        active_split: LeafId,
        line_offset: isize,
    ) {
        if self.buffers.splits().is_none() {
            return;
        }

        if let Some(group) = self
            .scroll_sync_manager
            .find_group_for_split(active_split.into())
        {
            let left = group.left_split;
            let right = group.right_split;
            if let Some(vs_map) = self.buffers.split_view_states_mut() {
                if let Some(vs) = vs_map.get_mut(&LeafId(left)) {
                    vs.buffer_tab_state_mut().viewport.set_skip_ensure_visible();
                }
                if let Some(vs) = vs_map.get_mut(&LeafId(right)) {
                    vs.buffer_tab_state_mut().viewport.set_skip_ensure_visible();
                }
            }
        }

        let (mgr, vs_map) = self.buffers.splits().expect("splits checked above");
        let sync_group = vs_map.get(&active_split).and_then(|vs| vs.sync_group);
        let splits_to_scroll = if let Some(group_id) = sync_group {
            mgr.get_splits_in_group(group_id, vs_map)
        } else {
            vec![active_split]
        };

        for split_id in splits_to_scroll {
            let Some(buffer_id) = self.buffer_for_leaf(split_id) else {
                continue;
            };

            // The wheel's path: rows counted as the pane draws them.
            let delta = line_offset.clamp(i32::MIN as isize, i32::MAX as isize) as i32;
            self.buffers
                .with_buffer_and_split(buffer_id, split_id, |state, view_state| {
                    scroll_view_by_lines(state, view_state, delta);
                });
        }
    }

    /// Handle a `Recenter` event using the active split's viewport.
    pub(crate) fn handle_recenter_event(&mut self) {
        if self.buffers.splits().is_none() {
            return;
        }
        // The pane the user is in — a shown group's focused panel. The split
        // manager's active leaf is the pane *showing* the group, and its
        // buffer is the one behind it: recentering that moved a file nobody
        // could see and left the panel where it was.
        let active_split = self.effective_active_split();
        let (mgr, vs_map) = self.buffers.splits().expect("splits checked above");

        let sync_group = vs_map.get(&active_split).and_then(|vs| vs.sync_group);
        let splits_to_recenter = if let Some(group_id) = sync_group {
            mgr.get_splits_in_group(group_id, vs_map)
        } else {
            vec![active_split]
        };

        for split_id in splits_to_recenter {
            let Some(buffer_id) = self.buffer_for_leaf(split_id) else {
                continue;
            };

            self.buffers
                .with_buffer_and_split(buffer_id, split_id, |state, view_state| {
                    let buffer = &mut state.buffer;
                    let cursor_pos = view_state.cursors.primary().position;
                    // `center_on_position` counts real visual rows, so a
                    // recenter in a wrapped document doesn't under-scroll
                    // and leave the cursor below the viewport (each logical
                    // line above the cursor can span many rows). It knows
                    // nothing of decorations (a picture's rows, compose's
                    // joins), so it is an estimate: the frame's row pass,
                    // which counts what is drawn, keeps the cursor's row
                    // centred while the cursor stays there.
                    view_state.viewport.center_on_position(buffer, cursor_pos);
                    view_state.viewport.center_while_head_at(cursor_pos);
                });
        }
    }

    /// Atomically update both sides of the pane-buffer invariant for a
    /// given leaf split: the split tree's stored buffer AND the matching
    /// view state's buffer tab (`SplitViewState::set_buffer_tab`), which
    /// goes behind the group when the pane shows one.
    ///
    /// This is the one place that's allowed to change "which buffer is
    /// shown in pane `leaf`". The two stores can never drift if every
    /// caller goes through here (issue #1620).
    ///
    /// If the leaf has no `SplitViewState` yet (e.g. mid-session-restore,
    /// when the SVS is registered later), the tree is still updated and
    /// the SVS sync is skipped — the caller is responsible for ensuring
    /// the SVS exists by the time any input is routed.
    ///
    /// Because this is the one write, it is also where the file explorer
    /// learns that the user is looking at a different file — a tab switch, a
    /// jump-to-definition, a plugin opening a file into the pane, all of them
    /// land here and none has to remember to say so. Only a write to the
    /// *focused* pane counts: filling a background split, or a dock leaf,
    /// changes nothing about where the user is. What happens next, the
    /// `file_explorer.follow_active_buffer` setting included, is
    /// [`Window::follow_path_in_explorer`]'s to decide.
    pub fn set_pane_buffer(&mut self, leaf: LeafId, buffer_id: BufferId) {
        let (mgr, vs_map) = self.splits_mut();
        mgr.set_split_buffer(leaf, buffer_id);
        if let Some(view_state) = vs_map.get_mut(&leaf) {
            view_state.set_buffer_tab(buffer_id);
            view_state.add_buffer(buffer_id);
        }
        if leaf == self.effective_active_split() {
            self.follow_file_explorer_to_active_file();
        }
    }
}

/// Byte ranges the renderer hides for `buffer_id`'s collapsed folds, in the
/// form the viewport scroll primitives consume. A scroll that counts these
/// lines spends its budget on rows nobody sees, so the viewport stalls while
/// the cursor runs ahead into the hidden region.
fn collapsed_hidden_ranges(
    view: &crate::view::split::BufferViewState,
    state: &crate::state::EditorState,
) -> Vec<(usize, usize)> {
    state
        .fold_ranges(&view.folds)
        .into_iter()
        .map(|r| (r.start, r.end))
        .collect()
}

/// The rows to scroll `view_state`'s pane by when it is unwrapped, unfolded
/// and draws virtual lines: a comparison's filler rows. Walking line starts
/// (`Viewport::scroll_up` / `scroll_down`) steps over a line's virtual rows in
/// one go, so a block of fillers dozens deep went by in a single wheel notch,
/// and the last page was clamped short of them. `None` for any other pane,
/// whose rows the line walk or the wrap index count.
fn flat_scroll_rows<'a>(
    view_state: &crate::view::split::BufferViewState,
    state: &'a crate::state::EditorState,
) -> Option<crate::view::flat_rows::FlatRows<'a>> {
    if view_state.viewport.line_wrap_enabled || !view_state.folds.is_empty() {
        return None;
    }
    crate::view::flat_rows::FlatRows::new(state, view_state.is_page_view())
        .filter(|rows| rows.has_virtual_lines())
}

/// The wrap-index geometry for a split, when one is already built for it.
///
/// `None` means the byte-walking scroll path must be used — before the first
/// render there is nothing to read row positions from, and building an index
/// here would trade a cheap walk for an O(buffer) pass.
fn wrap_scroll_geometry(
    view_state: &crate::view::split::BufferViewState,
    state: &crate::state::EditorState,
) -> Option<crate::view::wrap_index::WrapIndexGeometry> {
    if !view_state.viewport.line_wrap_enabled || state.wrap_indices.is_empty() {
        return None;
    }
    let inputs = state.pipeline_inputs();
    let geometry = crate::view::ui::split_rendering::wrap_index_geometry_for(
        &view_state.viewport,
        state,
        view_state.viewport.line_wrap_enabled,
        &view_state.view_mode,
        crate::view::wrap_index::fold_signature(&state.fold_ranges(&view_state.folds)),
    );
    state
        .wrap_indices
        .get(&geometry)
        .is_some_and(|index| index.is_built_for(&geometry, inputs))
        .then_some(geometry)
}

// Label-defaulting unit tests (`empty_label_defaults_to_root_basename`,
// `explicit_label_is_kept`, `empty_label_with_rootless_path_falls_back_to_main`)
// were removed when `Window::new` started taking a `WindowResources`
// argument — stubbing every editor-global service for a 3-line label
// assertion isn't worth the maintenance, and the same behaviour is
// already exercised by every `EditorTestHarness::create` path that
// names a window.

/// Per-server backoff for the LSP resync pass
/// ([`Window::resync_desynced_lsp_documents`]): the earliest time of each
/// server's next repair attempt and the delay that set it (#3794).
#[derive(Debug, Default)]
struct LspResyncBackoff {
    by_server: std::collections::HashMap<u64, (std::time::Instant, std::time::Duration)>,
}

impl LspResyncBackoff {
    const FIRST: std::time::Duration = std::time::Duration::from_millis(100);
    const MAX: std::time::Duration = std::time::Duration::from_secs(5);

    /// Whether server `id` may be sent a repair at `now`.
    fn ready(&self, id: u64, now: std::time::Instant) -> bool {
        self.by_server
            .get(&id)
            .is_none_or(|(not_before, _)| now >= *not_before)
    }

    /// Record a repair attempt on server `id` at `now`: a refused one
    /// (`still_stale`) doubles its delay, an accepted one clears it.
    fn record(&mut self, id: u64, still_stale: bool, now: std::time::Instant) {
        if !still_stale {
            self.by_server.remove(&id);
            return;
        }
        let delay = self
            .by_server
            .get(&id)
            .map_or(Self::FIRST, |(_, d)| (*d * 2).min(Self::MAX));
        self.by_server.insert(id, (now + delay, delay));
    }

    /// Forget every server not in `desynced` (in sync again, or gone).
    fn retain(&mut self, desynced: &[u64]) {
        self.by_server.retain(|id, _| desynced.contains(id));
    }
}

#[cfg(test)]
mod lsp_resync_backoff_tests {
    use super::LspResyncBackoff;
    use std::time::{Duration, Instant};

    /// #3794: one server that keeps refusing repairs backs off on its own;
    /// another server is still repaired straight away.
    #[test]
    fn backoff_is_per_server() {
        let now = Instant::now();
        let mut backoff = LspResyncBackoff::default();
        for _ in 0..5 {
            backoff.record(1, true, now);
        }
        assert!(!backoff.ready(1, now + Duration::from_millis(500)));
        assert!(backoff.ready(2, now), "a stuck server delays only itself");
        backoff.record(2, true, now);
        assert!(backoff.ready(2, now + LspResyncBackoff::FIRST));
        assert!(backoff.ready(1, now + LspResyncBackoff::MAX));

        backoff.record(1, false, now);
        assert!(backoff.ready(1, now), "an accepted repair clears it");
        backoff.retain(&[]);
        assert!(backoff.ready(2, now), "a server back in sync is forgotten");
    }
}

#[cfg(test)]
mod exited_terminal_tests {
    use super::ExitedTerminal;
    use crate::services::terminal::TerminalId;

    fn record(command: Option<&[&str]>, resume: Option<&[&str]>) -> ExitedTerminal {
        let argv = |a: &[&str]| a.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        ExitedTerminal {
            terminal_id: TerminalId(0),
            exit_code: Some(0),
            cols: 80,
            rows: 24,
            cwd: None,
            backing_path: None,
            log_path: None,
            command: command.map(argv),
            agent_resume: resume.map(|r| crate::workspace::AgentResume {
                argv: argv(r),
                requires: None,
                relaunch: None,
            }),
            ephemeral: true,
            script_access: false,
            title: None,
            auto_title: None,
            held_by_trust: false,
            nothing_to_resume: false,
        }
    }

    /// An agent that quit before it had a conversation is offered a
    /// restart, not a resume that could only fail.
    #[test]
    fn an_agent_with_no_conversation_has_nothing_to_resume() {
        let mut e = record(
            Some(&["claude", "--session-id", "x"]),
            Some(&["claude", "--resume", "x"]),
        );
        assert!(e.resumes_agent());
        e.nothing_to_resume = true;
        assert!(!e.resumes_agent());
        assert_eq!(e.program_name(), Some("claude"));
    }

    /// The status-bar indicator names the program that died. The resume argv
    /// wins over the launch command — that's the process a restart will
    /// actually run, so it's the one the user is being offered.
    #[test]
    fn program_name_prefers_the_resume_argv() {
        let e = record(
            Some(&["/opt/bin/claude", "--session-id", "x"]),
            Some(&["/opt/bin/claude", "--resume", "x"]),
        );
        assert_eq!(e.program_name(), Some("claude"));
        assert!(e.resumes_agent());
    }

    /// With no resume spec the launch command names the indicator, and the
    /// wording drops to "restart" rather than "resume".
    #[test]
    fn program_name_falls_back_to_the_launch_command() {
        let e = record(Some(&["npm", "run", "dev"]), None);
        assert_eq!(e.program_name(), Some("npm"));
        assert!(!e.resumes_agent());
    }

    /// A plain shell has no program to name — the indicator says "terminal".
    #[test]
    fn a_plain_shell_has_no_program_name() {
        assert_eq!(record(None, None).program_name(), None);
    }

    /// An empty resume vector is the "plain shell" restore marker, not a
    /// rejoinable agent — treating it as one would render "Resume" for a
    /// terminal that has nothing to resume.
    #[test]
    fn an_empty_resume_argv_is_not_an_agent() {
        let e = record(Some(&["bash"]), Some(&[]));
        assert!(!e.resumes_agent());
        assert_eq!(e.program_name(), Some("bash"));
    }
}

/// A document's paragraph direction as its saved file state holds it:
/// none for `auto`, the default.
pub(crate) fn paragraph_direction_kept(mode: fresh_core::bidi::ParagraphMode) -> Option<String> {
    (mode != fresh_core::bidi::ParagraphMode::Auto).then(|| mode.name().to_string())
}
