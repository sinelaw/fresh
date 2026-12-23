//! Hook System: Event subscription and notification for plugins
//!
//! Hooks allow plugins to subscribe to editor events and react to them.

use anyhow::Result;
use std::collections::HashMap;
use std::path::PathBuf;

use crate::action::Action;
use crate::{BufferId, CursorId, SplitId};

/// A buffer named together with the window it belongs to.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
pub struct BufferRef {
    pub window_id: crate::WindowId,
    pub buffer_id: BufferId,
}

/// Arguments passed to hook callbacks.
///
/// A `window_id` next to a `buffer_id` is the window (`WindowId`) the
/// buffer belongs to; a buffer lives in one window, so hold the pair together.
#[derive(Debug, Clone, serde::Serialize)]
#[serde(untagged)]
pub enum HookArgs {
    /// Before a file is opened
    BeforeFileOpen { path: PathBuf },

    /// After a file is successfully opened
    AfterFileOpen {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        path: PathBuf,
    },

    /// Before a buffer is saved to disk
    BeforeFileSave {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        path: PathBuf,
    },

    /// After a buffer is successfully saved
    AfterFileSave {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        path: PathBuf,
    },

    /// A buffer was reloaded from disk — auto-revert picked up an external
    /// change (e.g. `git checkout <ref> -- <file>` run in another terminal)
    /// or the user ran an explicit revert. Fires after the new content is
    /// live. Reloads don't go through `AfterFileSave`, so plugins that
    /// surface disk-derived state (git gutter, etc.) must subscribe to this
    /// too or their decorations go stale on every external reset.
    AfterFileRevert { buffer_id: BufferId, path: PathBuf },

    /// The file explorer mutated the filesystem (paste, duplicate, ...)
    /// without going through a buffer save. Plugins that surface
    /// filesystem-derived state (git status decorations, etc.) use this
    /// to re-scan after explorer-driven changes that wouldn't otherwise
    /// fire `BeforeFileSave`/`AfterFileSave`. `path` is one of the
    /// affected paths; for batch operations (multi-paste) the hook
    /// fires once per refresh, not once per file.
    AfterFileExplorerChange { path: PathBuf },

    /// A buffer was closed
    BufferClosed {
        buffer_id: BufferId,
        window_id: crate::WindowId,
    },

    /// A buffer group was closed, by its plugin, by the user closing its
    /// tab, or because a buffer it showed was closed
    BufferGroupClosed {
        group_id: u64,
        window_id: crate::WindowId,
    },

    /// Before text is inserted
    BeforeInsert {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        position: usize,
        text: String,
    },

    /// After text was inserted
    AfterInsert {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        position: usize,
        text: String,
        /// Byte position where the affected range starts
        affected_start: usize,
        /// Byte position where the affected range ends (after the inserted text)
        affected_end: usize,
        /// Line number where insertion occurred (0-indexed)
        start_line: usize,
        /// Line number where insertion ended (0-indexed)
        end_line: usize,
        /// Number of lines added by this insertion
        lines_added: usize,
    },

    /// Before text is deleted
    BeforeDelete {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        start: usize,
        end: usize,
    },

    /// After text was deleted
    AfterDelete {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        start: usize,
        end: usize,
        deleted_text: String,
        /// Byte position where the deletion occurred
        affected_start: usize,
        /// Length of the deleted content in bytes
        deleted_len: usize,
        /// Line number where deletion started (0-indexed)
        start_line: usize,
        /// Line number where deletion ended (0-indexed, in original buffer)
        end_line: usize,
        /// Number of lines removed by this deletion
        lines_removed: usize,
    },

    /// A buffer's content changed: after any edit at all, whoever made it —
    /// typing, a bulk edit (multi-cursor typing, a replace, the undo or redo
    /// of either) that fires no `AfterInsert` / `AfterDelete`, an LSP code
    /// action or rename, a plugin's own `insertText` / `replaceRange` /
    /// `replaceInBuffer`, the on-save formatter.
    ///
    /// Carries no positions; it tells a plugin to re-read the buffer, not
    /// what moved. It is coalesced: a buffer whose content moved several
    /// times before the editor next looked is reported once, so this is
    /// "something changed, read it again" and never a count of edits.
    ///
    /// Your own edits are included. A handler that edits the buffer it was
    /// told about is called again, so guard it with a flag of your own
    /// rather than expecting to be skipped.
    BufferModified {
        buffer_id: BufferId,
        window_id: crate::WindowId,
    },

    /// Cursor moved to a new position
    CursorMoved {
        buffer_id: BufferId,
        window_id: crate::WindowId,
        cursor_id: CursorId,
        old_position: usize,
        new_position: usize,
        /// Line number at new position (1-indexed)
        line: usize,
        /// Text properties at the new cursor position
        text_properties: Vec<std::collections::HashMap<String, serde_json::Value>>,
    },

    /// Buffer became active
    BufferActivated {
        buffer_id: BufferId,
        window_id: crate::WindowId,
    },

    /// Buffer was deactivated
    BufferDeactivated {
        buffer_id: BufferId,
        window_id: crate::WindowId,
    },

    /// LSP diagnostics were updated for a file
    DiagnosticsUpdated {
        /// The URI of the file that was updated
        uri: String,
        /// Number of diagnostics in the update
        count: usize,
    },

    /// Before a command/action is executed
    PreCommand { action: Action },

    /// After a command/action was executed
    PostCommand { action: Action },

    /// Editor has been idle for N milliseconds (no input)
    Idle { milliseconds: u64 },

    /// Editor is initializing
    EditorInitialized {},

    /// All plugin packages + init.ts have been loaded. Fires after the
    /// plugin discovery loop and before session restore — the lifecycle
    /// hook for code that wants to configure a plugin via its
    /// getPluginApi(...) surface. See design §3.3 (phase 2).
    PluginsLoaded {},

    /// Editor has completed startup: plugins are loaded, session is
    /// restored, and the active buffer exists. Design §3.3 (phase 3).
    Ready {},

    /// The editor's active authority changed (e.g. local → container,
    /// container → local). Fires after the new authority is in place
    /// and the plugin state snapshot has been refreshed, so handlers
    /// can read the new label via `editor.getAuthorityLabel()`.
    /// Plugins use this to re-register state-dependent commands
    /// that should only appear in one authority mode (e.g. dev
    /// container `Detach` only when attached). In production a
    /// transition triggers a full editor restart that re-runs plugin
    /// init from scratch; this hook lets plugins react inline
    /// without that, which keeps the harness in sync too.
    AuthorityChanged { label: String },

    /// The workspace trust level changed (e.g. Restricted → Trusted) via the
    /// trust modal, the status-bar trust pill, or a plugin-dispatched trust
    /// action. Fires after the new level is live and persisted *and* the
    /// plugin state snapshot has been refreshed, so handlers can read it via
    /// `editor.workspaceTrustLevel()` (or the `level` payload). Plugins use
    /// this to re-trigger trust-gated work inline — env-manager re-runs its
    /// activation flow the moment a folder is trusted, instead of waiting for
    /// the next window switch or editor restart. Deliberately a lightweight
    /// hook, *not* an editor rebuild (which would reset other sessions).
    TrustChanged { level: String },

    /// The effective configuration changed: the user saved from the
    /// Settings UI, or the config was reloaded from disk. Fires after
    /// the new config is live *and* the plugin state snapshot has been
    /// refreshed, so a handler that re-reads `editor.getConfig()` /
    /// `editor.getPluginConfig()` sees the new values, not the old ones.
    ///
    /// Deliberately payload-free. Config is a pull API — the host says
    /// "something changed" and each plugin re-reads exactly the keys it
    /// cares about. Naming the changed keys here would have to lie for
    /// the reload-from-disk path, which replaces the whole tree without
    /// computing a diff.
    ///
    /// Does *not* fire for `editor.setSetting(...)`, a plugin's own
    /// write into its session-scoped runtime layer: a plugin that
    /// re-configures itself from this handler would otherwise wake
    /// itself (and every other plugin) right back up.
    ConfigChanged {},

    /// The editor-wide input mode changed (`setInputMode`): a modal-editing
    /// personality such as vi was turned on or off, or moved between its
    /// sub-modes. For a plugin whose window-scoped mode should step aside
    /// while one is on, since a window's editor mode outranks the input
    /// mode.
    InputModeChanged {
        /// The new input mode, or `None` when it was cleared.
        mode: Option<String>,
    },

    /// Rendering is starting for a buffer (called once per buffer before render_line hooks)
    RenderStart { buffer_id: BufferId },

    /// A line is being rendered (called during the rendering pass)
    RenderLine {
        buffer_id: BufferId,
        line_number: usize,
        byte_start: usize,
        byte_end: usize,
        content: String,
    },

    /// Lines have changed and need processing (batched for efficiency)
    LinesChanged {
        buffer_id: BufferId,
        lines: Vec<LineInfo>,
        /// Buffer version (`buffer.version()`) at which these line byte ranges
        /// were captured. Because this hook fires fire-and-forget, the plugin
        /// processes it after later edits may have landed; passing the epoch
        /// lets the editor remap any stale coordinate the plugin echoes back
        /// (see `coordMap`-backed decoration commands). Surfaced to JS as
        /// `data.epoch`.
        epoch: u64,
        /// Whether any split is showing this buffer in compose/preview mode,
        /// read from the live view states while this batch was being built.
        ///
        /// A decoration plugin must gate on *this*, never on the same flag
        /// read back from `getBufferInfo()`. The editor marks every line in
        /// this batch as seen the moment it hands the batch over, so the batch
        /// is the only offer those lines ever get; `getBufferInfo()`, however,
        /// is served from `state_snapshot`, which is refreshed at editor-thread
        /// checkpoints and so can still describe the buffer as it was *before*
        /// the commands that turned compose on. A plugin gating on the snapshot
        /// drops its own first paint whenever it happens to read inside that
        /// window, and the document then stays literal until an edit or a
        /// scroll produces another batch (issue #2968). This field is derived
        /// from the same live state, in the same frame, as `lines`, so it
        /// cannot disagree with them.
        is_composing_in_any_split: bool,
        /// The text width of the pane composing this buffer, the narrowest
        /// when more than one does; `None` when none does. Read from the same
        /// live view states, so a layout measured from it fits the pane it is
        /// drawn in. `getViewport()` is the focused pane's, which, with the
        /// source and its rendered view side by side, is the source.
        composing_pane_width: Option<u16>,
    },

    /// Prompt input changed (user typed/edited)
    PromptChanged { prompt_type: String, input: String },

    /// Prompt was confirmed (user pressed Enter)
    PromptConfirmed {
        prompt_type: String,
        input: String,
        selected_index: Option<usize>,
    },

    /// Prompt was cancelled (user pressed Escape/Ctrl+G)
    PromptCancelled { prompt_type: String, input: String },

    /// Prompt suggestion selection changed (user navigated with Up/Down)
    PromptSelectionChanged {
        prompt_type: String,
        selected_index: usize,
    },

    /// Request keyboard shortcuts data (key, action) for the help buffer
    KeyboardShortcuts { bindings: Vec<(String, String)> },

    /// LSP find references response received
    LspReferences {
        /// The symbol name being queried
        symbol: String,
        /// The locations where the symbol is referenced
        locations: Vec<LspLocation>,
    },

    /// LSP go-to-implementation response received
    LspImplementation {
        /// The symbol name being queried
        symbol: String,
        /// The locations where the symbol is implemented
        locations: Vec<LspLocation>,
    },

    /// An LSP navigation (go-to-definition, …) resolved to a non-`file://`
    /// URI whose scheme a plugin claimed via `registerLspUriScheme`. The
    /// plugin is expected to fetch the synthetic document and open it (e.g.
    /// slangd's `slang-synth://` builtin modules via
    /// `slangd --print-builtin-module`). Fired only when the scheme is
    /// registered, so the core never shows its "external location" fallback
    /// for a URI a plugin is handling.
    LspOpenExternalUri {
        /// The full target URI (e.g. `slang-synth://core/core.builtin`).
        uri: String,
        /// The URI scheme (e.g. `slang-synth`), matched against the registry.
        scheme: String,
        /// Target line, 0-indexed as it came from the server (LSP convention).
        line: u32,
        /// Target character, 0-indexed (LSP convention).
        character: u32,
        /// The language of the buffer the navigation started from.
        language: String,
        /// The server that produced the target (e.g. `slangd`).
        server_name: String,
    },

    /// Mouse click event
    MouseClick {
        /// Column (x coordinate) in screen cells
        column: u16,
        /// Row (y coordinate) in screen cells
        row: u16,
        /// Mouse button: "left", "right", "middle"
        button: String,
        /// Modifier keys held, joined by `+` in the order ctrl, alt, shift
        /// (`"ctrl"`, `"ctrl+shift"`); empty for none.
        modifiers: String,
        /// Content area X offset
        content_x: u16,
        /// Content area Y offset
        content_y: u16,
        /// Buffer under the click (None when the click is outside any
        /// buffer panel).
        buffer_id: Option<u64>,
        /// 0-indexed buffer row (line number) of the click, accounting
        /// for scroll. None when the click is outside any buffer.
        buffer_row: Option<u32>,
        /// 0-indexed byte column inside the buffer row. None when the
        /// click is outside any buffer.
        buffer_col: Option<u32>,
    },

    /// Mouse move/hover event
    MouseMove {
        /// Column (x coordinate) in screen cells
        column: u16,
        /// Row (y coordinate) in screen cells
        row: u16,
        /// Content area X offset
        content_x: u16,
        /// Content area Y offset
        content_y: u16,
    },

    /// LSP server request (server -> client)
    LspServerRequest {
        /// The language/server that sent the request
        language: String,
        /// The JSON-RPC method name
        method: String,
        /// The server command used to spawn this LSP
        server_command: String,
        /// The request parameters as a JSON string
        params: Option<String>,
    },

    /// LSP server notification (server -> client) with a method the editor
    /// does not handle itself, e.g. `textDocument/clangd.fileStatus` or
    /// `$/memoryUsage`. Fired as the `lsp/custom_notification` hook.
    LspCustomNotification {
        /// The language of the server that sent the notification
        language: String,
        /// The name of the server that sent it (disambiguates multiple
        /// servers configured for one language)
        server_name: String,
        /// The JSON-RPC method name
        method: String,
        /// The notification parameters as a JSON value (not a string);
        /// `null` when the server sent none
        params: Option<serde_json::Value>,
    },

    /// Viewport changed (scrolled or resized)
    ViewportChanged {
        split_id: SplitId,
        buffer_id: BufferId,
        window_id: crate::WindowId,
        top_byte: usize,
        top_line: Option<usize>,
        width: u16,
        height: u16,
    },

    /// LSP server failed to start or crashed
    LspServerError {
        /// The language that failed
        language: String,
        /// The server command that failed
        server_command: String,
        /// Error type: "not_found", "spawn_failed", "timeout", "crash"
        error_type: String,
        /// Human-readable error message
        message: String,
    },

    /// User clicked the LSP status indicator
    LspStatusClicked {
        /// The language of the current buffer
        language: String,
        /// Whether there's an active error
        has_error: bool,
        /// Commands of configured servers whose binaries are not on `$PATH`
        /// (or absolute-path equivalents). Empty when every configured
        /// server is installed. Plugins can inspect this to show tailored
        /// install hints without waiting for a failed spawn.
        missing_servers: Vec<String>,
        /// Whether the user previously dismissed the LSP pill for this
        /// language (via the popup's "Disable" action). Plugins seeing
        /// this as `true` should offer "Enable" / "Install" rather than
        /// "Start".
        user_dismissed: bool,
    },

    /// User selected an action from an action popup
    ActionPopupResult {
        /// The popup ID
        popup_id: String,
        /// The action ID selected, or "dismissed"
        action_id: String,
    },

    /// The user answered a `showConfirm` dialog.
    ConfirmResult {
        /// The dialog's id.
        id: String,
        /// The chosen button's id; empty when the dialog went away
        /// unanswered (another prompt replaced it).
        button_id: String,
    },

    /// User clicked a plugin-registered status-bar token. Fires
    /// regardless of which plugin registered it; subscribers filter
    /// by `plugin_name` + `token_name`. Plugins typically use this
    /// to re-open a deferred prompt or surface the relevant
    /// settings UI for what the token represents (e.g., trust chip
    /// click → trust elevation popup, env pill click → env activate
    /// popup).
    StatusBarTokenClicked {
        /// Plugin that originally called `RegisterStatusBarElement`.
        plugin_name: String,
        /// Token name within that plugin's namespace.
        token_name: String,
    },

    /// Background process output (streaming)
    ProcessOutput {
        /// The process ID
        process_id: u64,
        /// The output data
        data: String,
    },

    /// A new editor session was created. Fires after the session is
    /// added to `Editor.sessions`, before any UI retarget. Plugins
    /// (like Orchestrator) use this to reconcile their per-session
    /// bookkeeping with the editor.
    WindowCreated {
        /// The new window's id.
        id: crate::WindowId,
        /// Resolved label (basename fallback applied).
        label: String,
        /// Absolute project root.
        root: String,
    },

    /// The user typed into a window's content — a key that reached one of its
    /// buffers or its terminal, as opposed to chrome (the dock, a prompt, the
    /// file tree). Switching to a window or looking at it does not fire this;
    /// it is "the user did something here", which is what the Orchestrator
    /// dates a workspace by. Throttled: at most once per window per
    /// half-minute, so a handler can afford to persist on every call.
    WindowInteraction {
        /// The window the key went to.
        window_id: crate::WindowId,
    },

    /// An editor session was closed and its state dropped. The id
    /// is still valid in the payload but is no longer present in
    /// `editor.listWindows()`.
    WindowClosed { id: crate::WindowId },

    /// What the workspace server told its clients: a workspace added,
    /// changed (`workspace.changed`) or removed, the dock's folders
    /// (`orchestrator.folders`). `event` is the server's event as sent
    /// (its kind in `ev`).
    WorkspaceServerEvent { event: serde_json::Value },

    /// The active session changed. Fires after the editor's UI has
    /// retargeted (file tree, working_dir, snapshot). Plugins
    /// observing for "the editor's project root just changed" use
    /// this rather than polling.
    ActiveWindowChanged {
        /// The previously active session id, or `None` only on
        /// first switch from the initial base session — currently
        /// always `Some` since the base session always exists.
        previous_id: Option<crate::WindowId>,
        /// The newly active session id. Always present in the
        /// `sessions` list.
        active_id: crate::WindowId,
    },

    /// Which chrome region holds the keyboard changed: `"editor"` (a pane),
    /// `"explorer"` (the file tree), `"dock"`, or `"section"` (a sidebar
    /// section — `plugin` and `panel_id` name it). The answer to "does the
    /// pane have the keyboard?" a plugin used to have to guess from its own
    /// focus events (sinelaw/fresh#3326, G).
    ChromeFocusChanged {
        /// The active window.
        window_id: crate::WindowId,
        region: String,
        plugin: Option<String>,
        panel_id: Option<u64>,
    },

    /// What the user is looking at changed: the active buffer of the active
    /// window is a different `(window, buffer)` than it was. One hook for
    /// the twelve plugins that want exactly this and used to approximate it
    /// with `buffer_activated` alone — which fires for every reason below
    /// too, and keeps firing. Fires after `active_window_changed` and
    /// `buffer_activated` for the same change.
    ActiveBufferChanged {
        /// The window now active.
        window_id: crate::WindowId,
        /// The buffer now active in it.
        buffer_id: BufferId,
        /// What was active before, or `None` on the first announcement.
        previous: Option<BufferRef>,
        /// Why: `"window"` — a window switch; `"buffer"` — a tab, split or
        /// open changed the buffer within the same window; `"open"` — the
        /// same buffer was re-pointed at another file in place.
        reason: String,
    },

    /// PTY terminal received output bytes from the spawned process.
    /// Fires for every async batch the editor reads off the PTY, so it
    /// is hot — consumers should be cheap. The payload includes only a
    /// snapshot of the last visible (cursor) row so plugins can detect
    /// prompt patterns (`(Y/n)`, `Press enter`, `> `) without an extra
    /// readback API. Plugins that need full output should tail the
    /// terminal's backing file via the existing buffer.
    TerminalOutput {
        /// Stable terminal session id (matches `TerminalId.0`).
        terminal_id: u64,
        /// Editor window that owns this terminal (its `WindowId`).
        /// Lets a plugin attribute output to a *session* — Orchestrator
        /// keys activity off the window, so output from ANY terminal in
        /// the window (not just the one the plugin spawned) counts. Fires
        /// on every PTY read, so in-place redraws and carriage-return
        /// progress bars register as activity too, not just newlines.
        window_id: crate::WindowId,
        /// Snapshot of the cursor row's text content. May be empty
        /// (just-resized terminal, cleared screen). Trailing whitespace
        /// is preserved because prompt detection often depends on it
        /// (e.g. `"... (Y/n): "` ends in a space).
        last_line: String,
        /// The terminal's current tab title — the same combined
        /// foreground-process + OSC-title string shown on the terminal's
        /// tab (see `Window::sync_terminal_titles`). Empty when the
        /// terminal has no meaningful title yet (the default
        /// `*Terminal N*`). Lets a plugin name a workspace after whatever
        /// the terminal is running, tracking the tab, without re-reading
        /// the PTY. Explicit (plugin-set) tab titles are surfaced too.
        terminal_title: String,
        /// The program's most recent out-of-band activity signal, sniffed
        /// from the raw PTY stream: `Some(true)` while a command / task is
        /// running (OSC 133 command markers, OSC 9;4 progress),
        /// `Some(false)` when it has finished, `None` when the program never
        /// emitted such a marker. Lets a plugin drive a workspace's
        /// working/idle indicator off an explicit signal instead of guessing
        /// from output timing.
        osc_activity: Option<bool>,
    },

    /// PTY terminal's spawned process has ended. Fires once per
    /// terminal lifetime, after the editor has flushed any final
    /// scrollback to the backing file.
    TerminalExited {
        /// Stable terminal session id (matches `TerminalId.0`).
        terminal_id: u64,
        /// Editor window that owned this terminal (its `WindowId`).
        window_id: crate::WindowId,
        /// Process exit code if known. `None` when the platform did
        /// not report a status (signal, detach, kill before wait).
        /// Plugins that can't distinguish should treat `None` as
        /// "errored, cause unknown" rather than "ready".
        exit_code: Option<i32>,
    },

    /// A path under a `watchPath`-registered watcher changed.
    /// Plugins (Orchestrator's collision radar, etc.) use this to
    /// build path → modifying-session-set matrices. Fires once per
    /// raw `notify` event — no debouncing in core; plugins coalesce
    /// per their policy.
    PathChanged {
        /// Watch handle that delivered this event. Maps back to
        /// the `watchPath()` call that registered it; lets plugins
        /// route events to per-watcher state.
        handle: u64,
        /// Absolute path the kernel reported as changed.
        path: String,
        /// `"modify"` | `"create"` | `"delete"` | `"rename"` |
        /// `"other"`. Conservative bucketing of `notify::EventKind`
        /// — plugins that need finer detail can switch on more
        /// specific strings the editor learns to emit later.
        kind: String,
    },

    /// Buffer language was changed (e.g. via "Set Language" command or Save-As)
    LanguageChanged {
        buffer_id: BufferId,
        /// The new language identifier (e.g., "markdown", "rust", "text")
        language: String,
    },

    /// Request to inspect a theme key in the theme editor
    ThemeInspectKey {
        /// The name of the current theme
        theme_name: String,
        /// The theme key to inspect (e.g. "editor.bg")
        key: String,
    },

    /// Mouse scroll event (wheel up/down)
    MouseScroll {
        buffer_id: BufferId,
        /// Scroll delta: negative = up, positive = down (typically ±3)
        delta: i32,
        /// Mouse column (0-based, terminal origin top-left)
        col: u16,
        /// Mouse row (0-based, terminal origin top-left)
        row: u16,
    },

    /// Terminal was resized
    Resize { width: u16, height: u16 },

    /// Terminal focus was gained (e.g. user switched back to the editor)
    FocusGained {},

    /// Whether pictures are drawn in pixels (`editor.terminalDrawsPixels()`)
    /// changed: the terminal answered how it draws images, a session's
    /// client in use changed, or `terminal.graphics` was changed.
    TerminalGraphicsChanged {},

    /// A widget mounted via `MountWidgetPanel` emitted a semantic event.
    /// Plugins subscribe via `editor.on("widget_event", "<handler>")`
    /// and dispatch on `(panel_id, widget_key, event_type)`.
    ///
    /// `event_type` is one of: `"activate"`, `"toggle"`, `"change"`,
    /// `"submit"`, `"hover"`, `"dismiss"`, `"focus"`. `payload` is
    /// event-specific JSON (e.g. `{ "value": "search text" }` for
    /// `change`, `{ "previous": "<old key>" }` for `focus`).
    ///
    /// At v1 only widgets that have user-driven behaviour fire this
    /// hook. The HintBar widget is read-only and does not emit events.
    WidgetEvent {
        /// The window that was active when the widget fired. A panel
        /// scoped to a buffer or window belongs to this one.
        window_id: crate::WindowId,
        /// The plugin-allocated panel ID from the original
        /// `MountWidgetPanel`.
        panel_id: u64,
        /// The stable `key` of the widget node that fired the event,
        /// or empty when the event originates from the panel root.
        widget_key: String,
        /// The kind of event — see variants above.
        event_type: String,
        /// Event-specific JSON payload.
        #[serde(default)]
        payload: serde_json::Value,
        /// The key of the widget that holds the panel's focus *now*, after
        /// whatever the event did (`""` when nothing is focused). The
        /// host's fact — a plugin reads it here instead of mirroring focus
        /// from `focus` events and guessing at the moves it was not told of.
        #[serde(default)]
        focus_key: String,
    },
}

/// A line's role in an embedded-language region — the classification the
/// highlighting engine already makes per line while parsing (see
/// `docs/internal/embedded-language-highlighting.md`). Markdown fenced code
/// blocks, Typst raw blocks and Vue `<script>`/`<style>` blocks are the
/// current hosts.
///
/// This is the *only* answer to "am I inside a fence" that a plugin can trust:
/// it is not derivable from a line's own text (a bare ``` is an opener or a
/// closer depending on every fence above it), and a plugin cannot read the
/// buffer above its batch synchronously.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum RegionLine {
    /// The region's opening delimiter (Markdown: ```` ```rust ````). Its
    /// info string, if any, is in the line's own `content`.
    Open,
    /// A content line strictly inside the region.
    Body,
    /// The region's closing delimiter.
    Close,
}

/// A line's role in a table the buffer's grammar recognizes.
///
/// Companion to [`RegionLine`], and the same idea one step generalized:
/// a per-line structural classification the highlighting engine already
/// makes while parsing, exported so a decoration plugin needs no block
/// model of its own. `open`/`body`/`close` is the wrong vocabulary for a
/// table — a table has a header row, a delimiter row and data rows, and
/// its *last* line is not a delimiter of any kind — so this is a
/// separate type rather than a reuse of that one.
///
/// Unlike region membership, "is this a table row" *is* derivable from a
/// line's own text, which is why absence here is recoverable: a consumer
/// may fall back to its own text rule (see `markdown_compose`). What is
/// not derivable line-locally is everything else in this struct — where
/// the table starts and ends — because that needs the neighbouring lines,
/// and a `lines_changed` batch holds only the lines a scroll or an edit
/// touched.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum TableRole {
    /// The column-name row, above the delimiter row.
    Header,
    /// The `|---|---|` row separating the header from the body.
    Delimiter,
    /// A data row.
    Row,
}

/// Where a line sits in its table. See [`TableRole`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
pub struct TableLine {
    pub role: TableRole,
    /// The first data row — the one directly below the delimiter row.
    /// Only ever true for [`TableRole::Row`].
    pub first_row: bool,
    /// The table's final line. Reported only when the engine could see
    /// the line *after* the table; when it could not, this stays false,
    /// which is the conservative answer (no closing edge drawn) rather
    /// than a confidently wrong one.
    pub last: bool,
}

/// The kind of a block the buffer's grammar keeps open across lines (see
/// [`BlockLine`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "lowercase")]
pub enum BlockKind {
    /// A formula: Typst's `$ … $`.
    Math,
    /// Code: a call's argument list (`#figure(` … `)`), content blocks
    /// among the arguments included (`caption: [ … ]`), or a code block
    /// (`#{` … `}`).
    Code,
}

/// A line's role in a block that runs over several lines: a Typst formula
/// or a call whose arguments do.
///
/// The third of the per-line classifications the highlighting engine makes
/// while parsing (with [`RegionLine`] and [`TableLine`]), for the same
/// reason: whether a line is inside a `#figure(` opened ten lines up is not
/// in the line's own text, and a plugin sees only the lines of its batch.
/// `role` is the line's place in the block: `open` where it starts, `close`
/// where it ends, `body` in between. A block that opens and closes on one
/// line gives that line none; a line where one block ends and the next
/// starts (`) #g(`) is the new block's `open` line. Where blocks nest, the
/// outermost is reported.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
pub struct BlockLine {
    pub kind: BlockKind,
    pub role: RegionLine,
}

/// Information about a single line for the LinesChanged hook
#[derive(Debug, Clone, serde::Serialize)]
pub struct LineInfo {
    /// Line number (0-based)
    pub line_number: usize,
    /// Byte offset where the line starts in the buffer
    pub byte_start: usize,
    /// Byte offset where the line ends (exclusive)
    pub byte_end: usize,
    /// The content of the line
    pub content: String,
    /// This line's role in an embedded-language region, when the buffer's
    /// grammar hosts them and the engine could resolve the line's region
    /// state. Absent both for ordinary lines and when the state is
    /// *unknown* — see `TextMateEngine::region_lines_in` for when that
    /// happens — so consumers must treat absence as "no framing decision",
    /// never as "outside a region".
    #[serde(skip_serializing_if = "Option::is_none")]
    pub region: Option<RegionLine>,
    /// This line's place in a table, when the buffer's grammar scopes
    /// tables and the engine could resolve the line's table state.
    /// Absent for ordinary lines and when the state is *unknown* — see
    /// `TextMateEngine::structure_lines_in`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub table: Option<TableLine>,
    /// This line's place in a block that runs over several lines (a Typst
    /// formula or call), when the buffer's grammar keeps such blocks and the
    /// engine could resolve the line's state. Absent for ordinary lines and
    /// when the state is *unknown*, like `region`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub block: Option<BlockLine>,
}

/// Location information for LSP references
#[derive(Debug, Clone, serde::Serialize)]
pub struct LspLocation {
    /// File path
    pub file: String,
    /// Line number (1-based)
    pub line: u32,
    /// Column number (1-based)
    pub column: u32,
}

/// Type for hook callbacks
pub type HookCallback = Box<dyn Fn(&HookArgs) -> bool + Send + Sync>;

/// Registry for managing hooks
pub struct HookRegistry {
    /// Map from hook name to list of callbacks
    hooks: HashMap<String, Vec<HookCallback>>,
}

impl HookRegistry {
    /// Create a new hook registry
    pub fn new() -> Self {
        Self {
            hooks: HashMap::new(),
        }
    }

    /// Add a hook callback for a specific hook name
    pub fn add_hook(&mut self, name: &str, callback: HookCallback) {
        self.hooks
            .entry(name.to_string())
            .or_default()
            .push(callback);
    }

    /// Remove all hooks for a specific name
    pub fn remove_hooks(&mut self, name: &str) {
        self.hooks.remove(name);
    }

    /// Run all hooks for a specific name
    pub fn run_hooks(&self, name: &str, args: &HookArgs) -> bool {
        if let Some(hooks) = self.hooks.get(name) {
            for callback in hooks {
                if !callback(args) {
                    return false;
                }
            }
        }
        true
    }

    /// Get count of registered callbacks for a hook
    pub fn hook_count(&self, name: &str) -> usize {
        self.hooks.get(name).map(|v| v.len()).unwrap_or(0)
    }

    /// Get all registered hook names
    pub fn hook_names(&self) -> Vec<String> {
        self.hooks.keys().cloned().collect()
    }
}

impl Default for HookRegistry {
    fn default() -> Self {
        Self::new()
    }
}

/// Convert HookArgs to a serde_json::Value for plugin communication.
///
/// `HookArgs` is `#[serde(untagged)]`, so each variant serializes as its
/// fields only — no discriminant wrapper. Empty struct variants (`{}`) produce
/// an empty JSON object rather than `null`.
pub fn hook_args_to_json(args: &HookArgs) -> Result<serde_json::Value> {
    Ok(serde_json::to_value(args)?)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;

    fn noop_true() -> HookCallback {
        Box::new(|_| true)
    }

    /// Adding, listing, counting, and removing hooks behave consistently:
    /// counts match the number added, names reflect the keys, and removal
    /// purges all callbacks for that key.
    #[test]
    fn add_count_list_remove_round_trip() {
        let mut reg = HookRegistry::new();
        assert_eq!(reg.hook_count("a"), 0);
        assert!(reg.hook_names().is_empty());

        reg.add_hook("a", noop_true());
        reg.add_hook("a", noop_true());
        reg.add_hook("b", noop_true());

        assert_eq!(reg.hook_count("a"), 2);
        assert_eq!(reg.hook_count("b"), 1);
        assert_eq!(reg.hook_count("missing"), 0);

        let mut names = reg.hook_names();
        names.sort();
        assert_eq!(names, vec!["a".to_string(), "b".to_string()]);

        reg.remove_hooks("a");
        assert_eq!(reg.hook_count("a"), 0);
        assert_eq!(reg.hook_count("b"), 1);
        assert_eq!(reg.hook_names(), vec!["b".to_string()]);
    }

    /// `run_hooks` returns true iff every callback returned true, short-circuits
    /// on the first `false`, and returns true for hook names with no callbacks.
    #[test]
    fn run_hooks_all_true_and_short_circuits_on_false() {
        let mut reg = HookRegistry::new();
        let args = HookArgs::EditorInitialized {};

        // Unknown hook: treated as "no callbacks" → true.
        assert!(reg.run_hooks("unknown", &args));

        // All-true chain returns true and calls every callback.
        let calls = Arc::new(AtomicUsize::new(0));
        for _ in 0..3 {
            let c = calls.clone();
            reg.add_hook(
                "all_true",
                Box::new(move |_| {
                    c.fetch_add(1, Ordering::SeqCst);
                    true
                }),
            );
        }
        assert!(reg.run_hooks("all_true", &args));
        assert_eq!(calls.load(Ordering::SeqCst), 3);

        // Short-circuits on the first `false` — the second callback must not run.
        let calls = Arc::new(AtomicUsize::new(0));
        let c1 = calls.clone();
        reg.add_hook(
            "short",
            Box::new(move |_| {
                c1.fetch_add(1, Ordering::SeqCst);
                false
            }),
        );
        let c2 = calls.clone();
        reg.add_hook(
            "short",
            Box::new(move |_| {
                c2.fetch_add(1, Ordering::SeqCst);
                true
            }),
        );
        assert!(!reg.run_hooks("short", &args));
        assert_eq!(calls.load(Ordering::SeqCst), 1);
    }

    /// `hook_args_to_json` produces an object with the expected field for
    /// a representative variant — ensuring the function actually serializes
    /// the payload instead of returning a default (null) value.
    #[test]
    fn hook_args_to_json_serializes_payload_fields() {
        let json = hook_args_to_json(&HookArgs::DiagnosticsUpdated {
            uri: "file:///x.rs".into(),
            count: 7,
        })
        .unwrap();
        assert_eq!(json["uri"], "file:///x.rs");
        assert_eq!(json["count"], 7);
    }

    /// Custom LSP notification params reach plugins as a JSON object (so
    /// `payload.params.status` works), not as a pre-serialized string like
    /// `LspServerRequest` uses; absent params become `null`.
    #[test]
    fn hook_args_to_json_lsp_custom_notification_params_are_an_object() {
        let json = hook_args_to_json(&HookArgs::LspCustomNotification {
            language: "cpp".into(),
            server_name: "clangd".into(),
            method: "textDocument/clangd.fileStatus".into(),
            params: Some(serde_json::json!({"uri": "file:///a.cpp", "status": "ready"})),
        })
        .unwrap();
        assert_eq!(json["language"], "cpp");
        assert_eq!(json["server_name"], "clangd");
        assert_eq!(json["method"], "textDocument/clangd.fileStatus");
        assert_eq!(json["params"]["status"], "ready");

        let json = hook_args_to_json(&HookArgs::LspCustomNotification {
            language: "cpp".into(),
            server_name: "clangd".into(),
            method: "$/memoryUsage".into(),
            params: None,
        })
        .unwrap();
        assert!(json["params"].is_null());
    }

    #[test]
    fn hook_args_to_json_empty_variants_produce_empty_object() {
        for args in [
            HookArgs::EditorInitialized {},
            HookArgs::PluginsLoaded {},
            HookArgs::Ready {},
            HookArgs::FocusGained {},
            HookArgs::TerminalGraphicsChanged {},
            HookArgs::ConfigChanged {},
        ] {
            let json = hook_args_to_json(&args).unwrap();
            assert_eq!(
                json,
                serde_json::json!({}),
                "variant should serialize as {{}}"
            );
        }
    }

    #[test]
    fn hook_args_to_json_terminal_output_fields_are_flat() {
        let json = hook_args_to_json(&HookArgs::TerminalOutput {
            terminal_id: 7,
            window_id: crate::WindowId::from_string("ws-2"),
            last_line: "Do you want me to attempt a fix? (Y/n): ".into(),
            terminal_title: "bash \u{2014} root@host: ~/proj".into(),
            osc_activity: Some(true),
        })
        .unwrap();
        assert_eq!(json["terminal_id"], 7);
        assert_eq!(json["window_id"], "ws-2");
        assert_eq!(
            json["last_line"],
            "Do you want me to attempt a fix? (Y/n): "
        );
        assert_eq!(json["terminal_title"], "bash \u{2014} root@host: ~/proj");
        assert_eq!(json["osc_activity"], true);
    }

    #[test]
    fn hook_args_to_json_terminal_exited_serializes_exit_code() {
        let json_some = hook_args_to_json(&HookArgs::TerminalExited {
            terminal_id: 3,
            window_id: crate::WindowId::from_string("ws-1"),
            exit_code: Some(0),
        })
        .unwrap();
        assert_eq!(json_some["terminal_id"], 3);
        assert_eq!(json_some["window_id"], "ws-1");
        assert_eq!(json_some["exit_code"], 0);

        let json_err = hook_args_to_json(&HookArgs::TerminalExited {
            terminal_id: 4,
            window_id: crate::WindowId::from_string("ws-1"),
            exit_code: Some(2),
        })
        .unwrap();
        assert_eq!(json_err["exit_code"], 2);

        let json_none = hook_args_to_json(&HookArgs::TerminalExited {
            terminal_id: 5,
            window_id: crate::WindowId::from_string("ws-1"),
            exit_code: None,
        })
        .unwrap();
        assert!(
            json_none["exit_code"].is_null(),
            "exit_code: None should serialize as JSON null, not omitted: got {json_none}"
        );
    }

    #[test]
    fn hook_args_to_json_delete_fields_are_flat() {
        let json = hook_args_to_json(&HookArgs::BeforeDelete {
            buffer_id: crate::BufferId(1),
            window_id: crate::WindowId::from_string("ws-1"),
            start: 10,
            end: 20,
        })
        .unwrap();
        assert_eq!(json["start"], 10);
        assert_eq!(json["end"], 20);
        assert!(json.get("range").is_none(), "range must not be nested");
    }
}
