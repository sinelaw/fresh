mod action_dispatch;
mod action_events;
mod active_focus;
mod agent_resume;
mod agent_scripts;
mod async_dispatch;
mod async_messages;
pub(crate) mod board_motion;
mod bookmark_actions;
mod bookmarks;
pub mod buffer_capabilities;
mod buffer_close;
mod buffer_config_resolve;
mod buffer_edits;
mod buffer_groups;
pub(crate) mod buffer_images;
mod buffer_management;
mod calibration_actions;
pub mod calibration_wizard;
pub(crate) mod chrome;
pub(crate) mod click_geometry;
mod click_handlers;
mod clipboard;
mod closed_files;
mod composite_buffer_actions;
pub(crate) mod composite_nav;
pub mod confirm_dialog;
mod dabbrev_actions;
mod diagnostic_jumps;
#[cfg(feature = "plugins")]
pub(crate) mod diff_baselines;
mod editor_accessors;
mod editor_init;
mod event_apply;
pub mod event_debug;
mod event_debug_actions;
mod file_explorer;
pub mod file_open;
mod file_open_input;
mod file_open_orchestrators;
mod file_open_queue;
mod file_operations;
mod focus_announcer;
pub(crate) mod git_index;
pub(crate) mod help;
mod help_actions;
mod hover;
mod input;
mod input_dispatch;
mod input_helpers;
pub mod keybinding_editor;
mod keybinding_editor_actions;
mod lifecycle;
mod line_scan;
mod lsp_actions;
mod lsp_event_notify;
mod lsp_requests;
mod lsp_status;
mod macro_actions;
mod macro_codegen;
mod macros;
mod menu_actions;
mod menu_context;
mod mouse_input;
mod navigation;
mod on_save_actions;
mod open_buffer_search;
mod overlay;
pub(crate) mod page_reader;
pub(crate) mod pane_mirror;
mod path_utils;
#[cfg(feature = "plugins")]
mod plugin_buffer_guard;
#[cfg(feature = "plugins")]
mod plugin_commands;
#[cfg(feature = "plugins")]
mod plugin_dispatch;
pub(crate) mod plugin_global_state;
#[cfg(feature = "plugins")]
mod plugin_key_hold;
#[cfg(feature = "plugins")]
mod plugin_offloop;
#[cfg(feature = "plugins")]
pub(crate) mod plugin_timers;
mod popup_actions;
pub(crate) mod popup_dialogs;
mod popup_overlay_actions;
mod program_resume;
mod prompt_actions;
mod prompt_lifecycle;
mod recovery_actions;
pub(crate) mod render;
#[cfg(feature = "plugins")]
mod rendered_rows;
mod scan_orchestrators;
mod scroll_sync;
mod scrollbar_facts;
mod scrollbar_input;
mod scrollbar_math;
mod search_ops;
mod search_scan;
#[cfg(feature = "plugins")]
mod server_search;
mod settings_actions;
mod settings_prompts;
pub(crate) mod shared_docs;
mod shell_command;
pub(crate) mod shell_host;
pub(crate) mod shell_style;
pub(crate) mod sidebar;
mod typeset;
use fresh_core::smart_home;
mod split_actions;
mod stdin_stream;
mod tab_drag;
pub(crate) mod terminal;
pub(crate) mod terminal_images;
pub(crate) mod tree_move_preview;
mod workspace_registry;
pub use terminal::PluginTerminalSpec;
mod terminal_input;
mod terminal_link;
mod terminal_mouse;
mod text_ops;
mod theme_inspect;
pub use theme_inspect::CellsProvenance;
pub(crate) mod panel_drag;
pub(crate) mod panel_host;
mod toggle_actions;
pub mod types;
mod ui_tree_dump;
mod undo_actions;
mod view_actions;
mod virtual_buffers;
pub mod warning_domains;
mod widget_runtime;
pub mod window;
mod window_actions;
pub mod window_resources;
pub mod workspace;

use crate::app::board_motion::BoardMotions as _;
use crate::app::tree_move_preview::TreeMovePreviews as _;
use anyhow::Result as AnyhowResult;
use fresh_i18n::t;

/// Shared per-tick housekeeping: process async messages, check timers, auto-save, etc.
/// Returns true if a render is needed. The `clear_terminal` callback handles full-redraw
/// requests (terminal clears the screen; GUI can ignore or handle differently).
/// Used by both the terminal event loop and the GUI event loop.
pub fn editor_tick(
    editor: &mut Editor,
    mut clear_terminal: impl FnMut() -> AnyhowResult<()>,
) -> AnyhowResult<bool> {
    let mut needs_render = false;

    // Run the paste-deadline check *before* draining async messages
    // so a deadline-fired fallback and a real result that came in
    // the same tick are both handled in a single pass (the first to
    // touch `paste_pending` wins; the other is silently dropped).
    if editor.check_paste_deadline() {
        needs_render = true;
    }

    let async_messages = {
        let _s = tracing::info_span!("process_async_messages").entered();
        editor.process_async_messages_budgeted()
    };
    if async_messages {
        needs_render = true;
    }
    if editor.pump_workspace_server_events() {
        needs_render = true;
    }
    // Keep the status-bar remote indicator in sync with a background
    // reconnect that never routes through an input event or async message.
    if editor.poll_remote_connection_changes() {
        needs_render = true;
    }
    let pending_file_opens = {
        let _s = tracing::info_span!("process_pending_file_opens").entered();
        editor.process_pending_file_opens()
    };
    if pending_file_opens {
        needs_render = true;
    }
    if editor.process_line_scan() {
        needs_render = true;
    }
    // Repair any LSP document whose change stream was broken while its server
    // was not draining commands, so diagnostics recover without needing the
    // user to type again (#3038).
    // A terminal program that began a synchronized update and went quiet
    // (or died) before ending it: show what it held back once the update
    // times out, as kitty does.
    for window in editor.windows.values() {
        if window.expire_terminal_syncs() {
            needs_render = true;
        }
    }
    for window in editor.windows.values_mut() {
        if window.resync_desynced_lsp_documents() {
            needs_render = true;
        }
        if window.prune_stale_lsp_progress() {
            needs_render = true;
        }
    }
    let search_scan = {
        let _s = tracing::info_span!("process_search_scan").entered();
        editor.process_search_scan()
    };
    if search_scan {
        needs_render = true;
    }
    if editor.process_open_buffer_searches() {
        needs_render = true;
    }
    #[cfg(feature = "plugins")]
    if editor.process_server_searches() {
        needs_render = true;
    }
    let search_overlay_refresh = {
        let _s = tracing::info_span!("check_search_overlay_refresh").entered();
        editor.check_search_overlay_refresh()
    };
    if search_overlay_refresh {
        needs_render = true;
    }
    if editor.check_mouse_hover_timer() {
        needs_render = true;
    }
    if editor.check_hover_dismiss_timer() {
        needs_render = true;
    }
    // A drop's move preview, in the explorer and in plugin trees: a frame per
    // character while it types, and what follows it (the explorer's
    // confirmation, the plugin's `movepreviewend`) once it has played out.
    if editor.step_explorer_move_preview() {
        needs_render = true;
    }
    if editor.step_tree_move_previews() {
        needs_render = true;
    }
    // A board's card sliding into place, and the gaps around it.
    if editor.step_board_motion() {
        needs_render = true;
    }
    // Hide the dock's keyboard-flashed overlay scrollbar once its deadline
    // passes: the main loop's idle poll runs this tick within ~50ms of
    // expiry, so the bar vanishes without another input event.
    if editor.check_dock_scrollbar_flash_expiry() {
        needs_render = true;
    }
    // A plugin's element on the status bar comes back once the message it
    // made room for is old.
    if editor.check_status_message_age() {
        needs_render = true;
    }
    if editor.active_window().check_semantic_highlight_timer() {
        needs_render = true;
    }
    if editor.check_completion_trigger_timer() {
        needs_render = true;
    }
    // Plugin `setInterval` / `setTimeout` fires from the tick rather than
    // from a promise chain the plugin has to keep alive itself, so a throw in
    // one handler costs one tick instead of ending the schedule, and unload
    // can cancel it.
    #[cfg(feature = "plugins")]
    if editor.check_plugin_timers() {
        needs_render = true;
    }
    editor.active_window_mut().check_diagnostic_pull_timer();
    editor.check_inlay_hints_timer();
    if editor.check_warning_log() {
        needs_render = true;
    }
    if editor.poll_stdin_streaming() {
        needs_render = true;
    }

    editor.check_program_resume_records();

    if let Err(e) = editor.auto_recovery_save_dirty_buffers() {
        tracing::debug!("Auto-recovery-save error: {}", e);
    }
    if let Err(e) = editor.auto_save_persistent_buffers() {
        tracing::debug!("Auto-save (disk) error: {}", e);
    }

    if editor.take_full_redraw_request() {
        clear_terminal()?;
        needs_render = true;
    }

    Ok(needs_render)
}

pub(crate) use editor_init::{
    declared_defaults, grants_trust, json_pointer_for_dot_path, lay_session_settings,
    pointer_is_a_real_setting, with_setting, RuntimeSettings,
};
pub(crate) use file_explorer::admit_explorer_paths;

/// Status-bar token `token_name` of plugin `plugin_name` (`title`, as
/// Settings names it) added to `registry` under its key
/// (`plugin_name:token_name`), as every client registers one; refused when
/// a name is empty or the key is taken.
pub(crate) fn register_status_token(
    registry: &mut HashMap<String, String>,
    plugin_name: &str,
    token_name: &str,
    title: &str,
) -> Result<(), String> {
    if plugin_name.is_empty() {
        return Err("Plugin name cannot be empty".to_string());
    }
    if token_name.is_empty() {
        return Err("Token name cannot be empty".to_string());
    }
    let key = format!("{}:{}", plugin_name, token_name);
    if registry.contains_key(&key) {
        return Err(format!("Token '{}' already registered", key));
    }
    registry.insert(key, title.to_string());
    Ok(())
}
pub(crate) use path_utils::{normalize_path, resolve_prompt_path, ExplorerRoot};
pub(crate) use toggle_actions::persist_config_pointer_in;
pub use toggle_actions::persist_locale;

use self::types::{LspMenuItem, LspMessageEntry, LspProgressInfo, DEFAULT_BACKGROUND_FILE};
use crate::config::Config;
use crate::config_io::DirectoryContext;
use crate::input::buffer_mode::ModeRegistry;
use crate::input::command_registry::CommandRegistry;
use crate::input::keybindings::{Action, KeyContext, KeybindingResolver};
use crate::input::quick_open::{
    BufferProvider, CommandProvider, FileProvider, GotoLineProvider, QuickOpenRegistry,
};
use crate::model::cursor::Cursors;
use crate::model::cursor::GoalColumn;
use crate::model::event::{Event, EventLog, LeafId};
use crate::model::filesystem::Canonical;
use crate::model::filesystem::FileSystem;
use crate::services::async_bridge::AsyncBridge;
use crate::services::fs::FsManager;
use crate::services::plugins::PluginManager;
use crate::services::recovery::{RecoveryConfig, RecoveryService};
use crate::services::time_source::{RealTimeSource, SharedTimeSource};
use crate::state::EditorState;
use crate::types::LspServerConfig;
use crate::view::file_tree::{FileTree, FileTreeView};
use crate::view::prompt::PromptType;
use crate::view::split::{SplitManager, SplitViewState};
use crossterm::event::KeyCode;
use ratatui::Frame;
use std::collections::HashMap;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, RwLock};
use std::time::Instant;

// Re-export BufferId from event module for backward compatibility
pub use self::types::{BufferKind, BufferMetadata, HoverTarget};
pub use self::warning_domains::{
    GeneralWarningDomain, LspWarningDomain, WarningDomain, WarningDomainRegistry, WarningLevel,
};
pub use crate::model::event::BufferId;

/// Decode a wire-side LSP URI to a host path. Thin wrapper over
/// [`LspUri::to_host_path`](crate::app::types::LspUri::to_host_path)
/// that produces a `Result` for call sites that prefer the
/// error-string form. Editor code that owns a raw `lsp_types::Uri`
/// from a third-party type (e.g. `lsp_types::Location.uri`) wraps it
/// via [`LspUri::from_wire`](crate::app::types::LspUri::from_wire)
/// and then calls this — that's the only path from a wire URI to a
/// host `PathBuf`, by construction.
fn lsp_uri_to_host_path(
    uri: &crate::app::types::LspUri,
    translation: Option<&crate::services::authority::PathTranslation>,
) -> Result<PathBuf, String> {
    uri.to_host_path(translation)
        .ok_or_else(|| "URI is not a file path".to_string())
}

/// A pending grammar registration waiting for reload_grammars() to apply
#[derive(Clone, Debug)]
pub struct PendingGrammar {
    /// Language identifier (e.g., "elixir")
    pub language: String,
    /// Path to the grammar file (.sublime-syntax or .tmLanguage)
    pub grammar_path: String,
    /// File extensions to associate with this grammar
    pub extensions: Vec<String>,
}

/// What a still-being-built workspace shows in place of its contents.
///
/// See [`Editor::preparing_windows`]. The window is real; this is only
/// the copy on its placeholder page, so the plugin driving the build can
/// narrate it ("Adding worktree…", then "Starting agent…") without the
/// host knowing anything about worktrees.
#[derive(Clone, Debug)]
pub struct PreparingWindow {
    /// Progress line under the workspace name, e.g. `Adding worktree…`.
    pub message: String,
    /// Name to show on the page, when it should differ from the window's
    /// own label — the Orchestrator's resolved display name, so renaming a
    /// workspace mid-build renames the page too. Empty falls back to the
    /// window label.
    pub label: String,
    /// The build failed and `message` is the reason. Renders in the error
    /// colour with a retry hint instead of the "any moment now" one — the
    /// same distinction a disconnected remote session draws.
    pub failed: bool,
}

/// Track an in-flight semantic token range request.
#[derive(Clone, Debug)]
pub(crate) struct SemanticTokenRangeRequest {
    pub(crate) buffer_id: BufferId,
    pub(crate) version: u64,
    pub(crate) range: Range<usize>,
    pub(crate) start_line: usize,
    pub(crate) end_line: usize,
}

#[derive(Clone, Copy, Debug)]
pub(crate) enum SemanticTokensFullRequestKind {
    Full,
    FullDelta,
}

#[derive(Clone, Debug)]
pub(crate) struct SemanticTokenFullRequest {
    pub(crate) buffer_id: BufferId,
    pub(crate) version: u64,
    pub(crate) kind: SemanticTokensFullRequestKind,
}

#[derive(Clone, Debug)]
pub(crate) struct FoldingRangeRequest {
    pub(crate) buffer_id: BufferId,
    pub(crate) version: u64,
}

#[derive(Clone, Debug)]
pub(crate) struct InlayHintsRequest {
    pub(crate) buffer_id: BufferId,
    pub(crate) version: u64,
}

/// State for the dabbrev cycling session (Alt+/ style).
///
/// When the user presses Alt+/ repeatedly, we cycle through candidates
/// in proximity order without showing a popup. The session is reset when
/// any other action is taken (typing, moving, etc.).
#[derive(Debug, Clone)]
pub struct DabbrevCycleState {
    /// The original prefix the user typed before the first expansion.
    pub original_prefix: String,
    /// Byte position where the prefix starts.
    pub word_start: usize,
    /// The list of candidates (ordered by proximity).
    pub candidates: Vec<String>,
    /// Current index into `candidates`.
    pub index: usize,
}

/// Snapshot of cursor and viewport state used to restore the original position
/// when a goto-line preview is abandoned (cancel, or the user edits the input
/// so it no longer targets a line).
///
/// Shared between Quick Open's `:N` syntax and the standalone `Goto Line`
/// prompt — both flows save a snapshot on the first preview jump and restore
/// it if the user cancels or clears the target.
///
/// `last_jump_position` is the byte offset the most recent preview jump put the
/// cursor at; the restore path only applies the snapshot when the cursor is
/// still exactly there. If anything else moved the cursor (mouse click, an
/// async buffer edit shifting positions via `adjust_for_edit`, …) the snapshot
/// is considered stale and simply dropped. This is the single staleness check
/// that replaces per-site invalidation across many call paths.
#[derive(Debug, Clone)]
pub(crate) struct GotoLinePreviewSnapshot {
    pub buffer_id: BufferId,
    pub split_id: LeafId,
    pub cursor_id: crate::model::event::CursorId,
    pub position: usize,
    pub anchor: Option<usize>,
    pub sticky_column: Option<GoalColumn>,
    pub viewport_top_byte: usize,
    pub viewport_top_view_line_offset: usize,
    pub viewport_left_column: usize,
    pub last_jump_position: usize,
}

/// How long the editor thread may spend dispatching plugin commands in one
/// tick. This is a pathology guard, not a frame pacer: a normal burst — a
/// plugin load, a large file firing hooks, a hundred queued commands —
/// should clear in one or two passes rather than being spread over many
/// frames, so the limit sits at the same order as the per-handler watchdog
/// (50ms). Only a genuinely pathological flood gets deferred, in arrival
/// order, at one budget per frame.
#[cfg(feature = "plugins")]
pub(crate) const PLUGIN_COMMAND_FRAME_BUDGET: std::time::Duration =
    std::time::Duration::from_millis(50);

/// Minimum dispatches per drain pass, regardless of the deadline. Without a
/// floor, one dispatch costing more than the whole budget collapses the
/// drain to a single item per frame — a startup batch then trickles for
/// seconds and sustained load can outgrow the backlog. Eight items bounds
/// the extra frame cost at eight times the worst handler, which the 50ms
/// watchdog keeps honest.
pub(crate) const DRAIN_MIN_PER_PASS: usize = 8;

/// A single plugin command handler taking longer than this on the editor
/// thread is over budget: the work belongs in `plugin_offloop`. Logged at
/// DEBUG naming the offending variant — a handler can cross 50ms on a loaded
/// machine or a cold cache without anything being wrong, so this is a lead to
/// follow when profiling, not a complaint aimed at the user. See
/// `dispatch_plugin_command_measured` for why an overrun is a diagnostic
/// rather than a failure, and which test does fail.
#[cfg(feature = "plugins")]
pub(crate) const PLUGIN_COMMAND_HANDLER_LIMIT: std::time::Duration =
    std::time::Duration::from_millis(50);

/// An overrun this far past `PLUGIN_COMMAND_HANDLER_LIMIT` is a visible stall
/// — ten frames' worth of editor thread — and no amount of machine noise
/// explains it. Logged at WARN, so the noisy-but-harmless case stays at DEBUG
/// while the genuinely broken handler still gets named by default.
#[cfg(feature = "plugins")]
pub(crate) const PLUGIN_COMMAND_HANDLER_HARD_LIMIT: std::time::Duration =
    std::time::Duration::from_millis(500);

/// Counters for work whose cost must not grow with a buffer's content.
///
/// A frame and a tick are supposed to cost what is on screen, not what is
/// in the buffer. That contract had no way to fail: the per-tick copy of
/// every text property of every buffer went unnoticed until it was timed
/// by hand, on a review diff carrying a property per line. Timings can't
/// hold the line in CI — they vary with machine and build profile — but
/// these counters are exact, so a test can assert the shape directly (see
/// `plugin_snapshot_scaling`).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PerfCounters {
    /// Buffers whose text-property set was shared into the plugin state
    /// snapshot — one refcount bump each, so this tracks the number of
    /// buffers and never their contents.
    pub text_property_shares: u64,
    /// Text properties *copied* into the snapshot. Zero by construction:
    /// the snapshot holds shared handles. A copy reappearing here is the
    /// per-tick cost returning, which is what `plugin_snapshot_scaling`
    /// watches for.
    pub text_properties_copied: u64,
    /// Rows shipped into a plugin's panel by `SetPanelContent`. Laying
    /// out a big panel — a review diff of a hundred commits, say — costs
    /// about a second, and the panel it lands in is already on screen, so
    /// a needless one is a visible stale-then-jump rather than invisible
    /// waste. Counted in rows rather than calls because that is what
    /// separates re-emitting a whole diff stream from repainting the
    /// one-row sticky header above it.
    ///
    /// A row is a line of the entries' text, not an entry: an entry can
    /// carry one row or a whole file's diff (the review stream ships
    /// git's output verbatim, in blocks), and it is the rows that cost.
    pub panel_content_rows: u64,
    /// Rebuilds of the plugin state snapshot. An idle loop pass must not add
    /// one; see `Editor::refresh_plugin_state_snapshot`.
    pub plugin_snapshot_rebuilds: u64,
    /// Workspace environment detections (`detect_env`), each a probe per
    /// marker on the authority's filesystem.
    pub env_detections: u64,
}

/// `detect_env`'s answer for one root, detector set and filesystem. Probed
/// on a worker thread: the filesystem may be remote, or hung.
#[cfg(feature = "plugins")]
pub(crate) struct DetectedEnvCache {
    pub(crate) root: std::path::PathBuf,
    pub(crate) detectors: Vec<crate::config::EnvDetector>,
    pub(crate) fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync>,
    /// The published answer; empty when nothing is detected.
    pub(crate) answer: String,
    /// `answer` may no longer match the root; the next rebuild re-probes.
    pub(crate) stale: bool,
    /// A probe in flight, reporting `(answer, incomplete)`.
    pub(crate) probe: Option<std::sync::mpsc::Receiver<(String, bool)>>,
    /// While stale without a watch event (an incomplete answer, an unwatched
    /// root), the earliest time to probe again.
    pub(crate) reprobe_at: Option<std::time::Instant>,
    /// Watch on a local root that marks `answer` stale.
    pub(crate) watch: Option<u64>,
}

/// A machine a plugin opened with `openMachine`.
///
/// An `AuthorityPayload` can only describe a local filesystem, so a remote
/// machine is reached by borrowing the connection of a window attached to it.
#[cfg_attr(not(feature = "plugins"), allow(dead_code))]
pub(crate) enum OpenMachineKind {
    /// Built from a plugin payload; a reference into the connection registry.
    Owned(Arc<crate::services::authority::Connection>),
    /// A window's own connection, resolved on each use so the handle sees reconnects.
    Window(fresh_core::WindowId),
}

#[cfg_attr(not(feature = "plugins"), allow(dead_code))]
pub(crate) struct OpenMachine {
    pub(crate) kind: OpenMachineKind,
    /// Set when the handle is closed. Off-loop work still running against the
    /// machine (a walk streaming batches) checks it and stops.
    pub(crate) cancel: Arc<std::sync::atomic::AtomicBool>,
}

impl OpenMachine {
    #[cfg(feature = "plugins")]
    pub(crate) fn new(kind: OpenMachineKind) -> Self {
        Self {
            kind,
            cancel: Arc::new(std::sync::atomic::AtomicBool::new(false)),
        }
    }
}

/// Opens a file in the app the system uses for its type. The editor's is
/// [`default_system_opener`]; tests substitute one that launches nothing.
pub type SystemOpener =
    std::sync::Arc<dyn Fn(&std::path::Path) -> Result<(), String> + Send + Sync>;

/// Runs the system's launcher for `path` and waits for it to finish, which
/// is what says whether the file opened: an error is a launcher that could
/// not be started or that failed. Some launchers stay until the app they
/// started closes, so this is called off the editor thread.
///
/// The launcher is started here, not through the window's `ProcessSpawner`:
/// it has to run on the machine the user sees, whatever window the file is
/// in, and only files on this computer reach it (`files_are_on_this_computer`).
pub fn default_system_opener() -> SystemOpener {
    std::sync::Arc::new(|path: &std::path::Path| {
        #[cfg(feature = "runtime")]
        {
            open::that(path).map_err(|e| {
                tracing::warn!("opening {} in the system's app failed: {e}", path.display());
                open_failure_reason(&e)
            })
        }
        #[cfg(not(feature = "runtime"))]
        {
            let _ = path;
            Err("not available in this build".to_string())
        }
    })
}

/// Why the system's launcher did not open a file, in the words of someone
/// who asked for it to be opened: the launcher's own message (its command
/// line and exit status) goes to the log.
#[cfg_attr(not(feature = "runtime"), allow(dead_code))]
fn open_failure_reason(e: &std::io::Error) -> String {
    match e.kind() {
        // None of the system's launchers (xdg-open, gio…) is installed.
        std::io::ErrorKind::NotFound => {
            "this computer has no program for opening files".to_string()
        }
        std::io::ErrorKind::PermissionDenied => {
            "the program for opening files may not be run".to_string()
        }
        // The launcher ran and gave up: nothing opens this kind of file.
        _ => "no program on this computer is set to open this kind of file".to_string(),
    }
}

#[cfg(test)]
mod open_failure_tests {
    use super::open_failure_reason;
    use std::io::{Error, ErrorKind};

    #[test]
    fn a_launcher_that_gave_up_reads_as_no_program_for_the_file() {
        let e = Error::other(
            "Launcher \"gio\" \"open\" \"/x/paper.pdf\" failed with ExitStatus(unix_wait_status(512))",
        );
        let reason = open_failure_reason(&e);
        assert_eq!(
            reason,
            "no program on this computer is set to open this kind of file"
        );
        assert!(!reason.contains("gio"), "{reason}");
    }

    #[test]
    fn no_launcher_reads_as_no_program_for_opening_files() {
        let e = Error::new(
            ErrorKind::NotFound,
            "No such file or directory (os error 2)",
        );
        assert_eq!(
            open_failure_reason(&e),
            "this computer has no program for opening files"
        );
    }
}

/// How long a status message counts as new: a plugin's element on the bar
/// gives it room this long (`Editor::status_message_age`).
pub(crate) const STATUS_MESSAGE_NEW_FOR: std::time::Duration = std::time::Duration::from_secs(4);

/// The status message on the bar, and since when (`Editor::status_message_age`).
#[derive(Debug, Clone)]
pub(crate) struct StatusMessageAge {
    text: String,
    since: std::time::Instant,
    /// The bar has been drawn again since it went old.
    aged: bool,
}

impl Editor {
    /// Note the message the bar is about to show: whether it is new.
    pub(crate) fn note_status_message(&mut self, text: &str) -> bool {
        let now = self.time_source.now();
        match &self.status_message_age {
            Some(a) if a.text == text => {}
            _ => {
                self.status_message_age = (!text.is_empty()).then(|| StatusMessageAge {
                    text: text.to_string(),
                    since: now,
                    aged: false,
                })
            }
        }
        self.status_message_age
            .as_ref()
            .is_some_and(|a| now.duration_since(a.since) < STATUS_MESSAGE_NEW_FOR)
    }

    /// On the tick: the bar is drawn again once the message on it goes old,
    /// so a plugin's element it made room for comes back without a key.
    pub(crate) fn check_status_message_age(&mut self) -> bool {
        let now = self.time_source.now();
        match self.status_message_age.as_mut() {
            Some(a) if !a.aged && now.duration_since(a.since) >= STATUS_MESSAGE_NEW_FOR => {
                a.aged = true;
                true
            }
            _ => false,
        }
    }
}

/// The main editor struct - manages multiple buffers, clipboard, and rendering
pub struct Editor {
    /// Every connection this editor has open, and the only owner of any of
    /// them. See [`crate::services::authority::ConnectionRegistry`].
    pub(crate) connections: crate::services::authority::ConnectionRegistry,
    /// Machines a plugin opened with `openMachine`, by handle id. Held until
    /// the plugin closes the handle, so a scan connects once rather than per call.
    #[cfg_attr(not(feature = "plugins"), allow(dead_code))]
    pub(crate) open_machines: std::collections::HashMap<u64, OpenMachine>,
    /// Source of `open_machines` keys. Starts at 1 so 0 can mean "active window" on the wire.
    #[cfg_attr(not(feature = "plugins"), allow(dead_code))]
    pub(crate) next_machine_id: u64,
    /// See [`PerfCounters`]. Cheap to maintain (two increments on a path
    /// that is already copying), and the only way an assertion can tell a
    /// per-tick copy from a per-change one.
    pub(crate) perf_counters: PerfCounters,
    /// Something happened since the plugin state snapshot was last rebuilt.
    #[cfg(feature = "plugins")]
    pub(crate) plugin_snapshot_dirty: bool,
    /// Live remote connections at the last snapshot rebuild; they flip off-loop.
    #[cfg(feature = "plugins")]
    pub(crate) plugin_snapshot_liveness: u64,
    #[cfg(feature = "plugins")]
    pub(crate) detected_env_cache: Option<DetectedEnvCache>,

    // Buffers moved onto `Window` (Step 0c). Each window owns its
    // own buffer storage; opening the same file in two windows
    // produces two independent buffers. Access through
    // `Editor::buffers()` / `buffers_mut()` (active window) or by
    // direct `self.windows.get_mut(&id).unwrap().buffers` for
    // cross-window iteration.

    // NOTE: There is no `active_buffer` field. The active buffer is derived from
    // `split_manager.active_buffer_id()` to maintain a single source of truth.
    // Use `self.active_buffer()` to get the active buffer ID.
    // event_logs moved onto `Window` (Step 0e). Undo logs follow the
    // buffer storage, so they live alongside the buffer they describe.
    /// Next buffer ID to assign.
    ///
    /// **Use [`Self::alloc_buffer_id`] instead of direct mutation.**
    /// Direct `self.next_buffer_id += 1` works only on `impl Editor`
    /// — methods that run on `impl Window` allocate via the shared
    /// `Arc<BufferIdAllocator>` in `WindowResources`. Keeping this
    /// counter as the canonical source means a handler on `Editor`
    /// can still increment locally; the allocator's atomic stays in
    /// sync because both go through `alloc_buffer_id`.
    next_buffer_id: usize,

    /// Globally-unique buffer-id allocator shared by `Arc` clone with
    /// every `Window` (via `WindowResources`). Handlers on
    /// `impl Window` call `Window::alloc_buffer_id()` which delegates
    /// here; handlers on `impl Editor` call `Editor::alloc_buffer_id()`
    /// which does the same plus advances the local `next_buffer_id`
    /// snapshot. Both routes produce the same monotonic id sequence.
    pub(crate) buffer_id_alloc: crate::app::window_resources::BufferIdAllocator,

    /// Editor-wide terminal-id allocator, cloned into every window's
    /// `TerminalManager` via `WindowResources` so ids are unique across
    /// windows.
    pub(crate) terminal_id_alloc: crate::services::terminal::TerminalIdAllocator,

    /// The outer terminal's graphics, shared with every terminal: how their
    /// programs' images reach the screen, and its cell size in pixels.
    pub(crate) graphics_host: crate::services::terminal::GraphicsHost,

    /// The colors terminal panes are drawn in, for their programs' color
    /// queries; refreshed from the theme every frame.
    pub(crate) terminal_colors: crate::services::terminal::TerminalColors,

    /// The colors of the terminal the editor runs in, as it said them
    /// (asked when the editor takes the screen): a theme's "Default"
    /// terminal colors are these.
    pub(crate) host_colors: crate::services::terminal::HostColors,

    /// What of terminal programs' images is on the outer terminal, so each
    /// frame sends only the changes (see `terminal_images`).
    pub(crate) terminal_images: crate::app::terminal_images::ImageCompositor,

    /// The last frame's image output for the outer terminal, to write after
    /// the frame's cells (`take_graphics_output`).
    pub(crate) graphics_output: Vec<u8>,
    /// Whether frames are drawn on an outer terminal that can be sent
    /// images (the terminal UI, daemon mode), which
    /// `configure_terminal_graphics` says. Otherwise (the GUI, the web UI)
    /// terminal images are always drawn into the cells, as half blocks.
    pub(crate) outer_terminal_graphics: bool,
    /// The outer terminal's environment as `configure_terminal_graphics`
    /// read it (the variables `HOST_ENV_VARS` names), to detect its graphics
    /// again when it answers the graphics query.
    pub(crate) outer_terminal_env: Vec<(&'static str, String)>,
    /// What the outer terminal answered to the graphics query sent when the
    /// editor took the screen (`GRAPHICS_QUERY`).
    pub(crate) graphics_probe: crate::services::terminal::GraphicsProbe,
    /// Whether the terminal drew pictures in pixels when plugins were last
    /// told (`terminal_graphics_changed`).
    pub(crate) plugins_told_draws_pixels: bool,
    /// Whether the window frames are drawn into paints images itself (the
    /// GUI), which `configure_frontend_graphics` says: images go to it as
    /// pixels ([`GraphicsBackend::Frontend`](crate::services::terminal::GraphicsBackend)).
    pub(crate) frontend_graphics: bool,
    /// The window the last frame drew (see the terminal fitting in
    /// `Editor::render`).
    pub(crate) last_framed_window: Option<fresh_core::WindowId>,

    /// Configuration.
    ///
    /// Stored as `Arc<Config>` so that mutations go through `Arc::make_mut`
    /// (via `config_mut()`), which clone-on-writes when any other holder
    /// references the same value. `Arc<T>` has no `DerefMut`, so direct
    /// field assignment through `self.config` is a compile error — every
    /// mutation must route through the CoW-aware accessor.
    ///
    /// Effective value is `base_config_json` + `runtime_overlay` (design
    /// §3.4): init.ts and plugins may layer per-session writes via
    /// `editor.setSetting(path, value)`. The overlay is merged into
    /// `base_config_json`, the result is deserialised into this field,
    /// and mutations go through `Arc::make_mut`.
    ///
    /// **Freshness invariant**: `config_snapshot_anchor` below is set to
    /// `Arc::clone(&self.config)` on every plugin-snapshot refresh. That
    /// guarantees the first `Arc::make_mut(&mut self.config)` after each
    /// refresh *always* CoW-clones (strong count ≥ 2), so `self.config`
    /// moves to a new pointer and stops being `ptr_eq` with the anchor.
    config: Arc<Config>,

    /// Clone of `config` captured at the last plugin-snapshot refresh.
    #[cfg_attr(not(feature = "plugins"), allow(dead_code))]
    config_snapshot_anchor: Arc<Config>,

    /// Serialized JSON of `*self.config` as of the last time
    /// `ptr_eq(&self.config, &self.config_snapshot_anchor)` was false.
    #[cfg_attr(not(feature = "plugins"), allow(dead_code))]
    config_cached_json: Arc<serde_json::Value>,

    /// Cached raw user config (for plugins, avoids re-reading file on every frame).
    user_config_raw: Arc<serde_json::Value>,

    /// Directory context for editor state paths
    dir_context: DirectoryContext,

    /// The workspace server the editor's windows are clients of, handed in
    /// by whoever runs the editor (it starts the server and shuts it down).
    workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,

    /// Grammar registry for TextMate syntax highlighting
    grammar_registry: std::sync::Arc<crate::primitives::grammar::GrammarRegistry>,

    /// Pending grammars registered by plugins, waiting for reload_grammars() to apply
    pending_grammars: Vec<PendingGrammar>,

    /// Whether a grammar reload has been requested but not yet flushed.
    /// This allows batching multiple RegisterGrammar+ReloadGrammars sequences
    /// into a single rebuild.
    grammar_reload_pending: bool,

    /// Whether a background grammar build is in progress.
    /// When true, `flush_pending_grammars()` defers work until the build completes.
    grammar_build_in_progress: bool,

    /// Whether the initial full grammar build (user grammars + language packs)
    /// still needs to happen. Deferred from construction so that plugin-registered
    /// grammars from the first event-loop tick are included in a single build.
    needs_full_grammar_build: bool,

    /// Plugin callback IDs waiting for the grammar build to complete.
    /// Multiple reloadGrammars() calls may accumulate here; all are resolved
    /// when the background build finishes.
    pending_grammar_callbacks: Vec<fresh_core::api::JsCallbackId>,

    /// Active theme
    /// Active resolved theme, shared with windows via WindowResources.
    /// Wrapped in `Arc<RwLock<>>` so a theme reload propagates to every
    /// window without copying.
    pub(crate) theme: Arc<RwLock<crate::view::theme::Theme>>,

    /// The theme that was running when a plugin's live preview
    /// (`editor.previewTheme`) began — what `editor.endThemePreview` puts
    /// back, exactly as it was, without resolving a name or touching config.
    /// Cleared by any real theme change (`apply_theme`), which the preview
    /// then no longer stands in front of.
    pub(crate) theme_before_preview: Option<crate::view::theme::Theme>,

    /// All loaded themes (embedded + user). Held as `Arc` so
    /// `expanded_menus_cache` can detect a registry swap via `Arc::ptr_eq`.
    theme_registry: Arc<crate::view::theme::ThemeRegistry>,

    /// Memoised `MenuConfig` with `DynamicSubmenu` items expanded against
    /// the current theme registry.
    expanded_menus_cache: crate::view::ui::ExpandedMenusCache,

    /// Columns the window would like kept free at the ends of the frame's
    /// first row for its integrated title bar (the GUI on Windows); `None`
    /// everywhere else. Set by the GUI before each render.
    title_bar_want: Option<crate::view::shell::title_bar::TitleBarInsets>,
    /// What the last frame described actually kept free of `title_bar_want`.
    title_bar_kept: Option<crate::view::shell::title_bar::Kept>,

    /// Shared theme data cache for plugin access (name → JSON value)
    theme_cache: Arc<RwLock<HashMap<String, serde_json::Value>>>,

    /// Optional ANSI background image
    ansi_background: Option<crate::primitives::ansi_background::AnsiBackground>,

    /// Source path for the currently loaded ANSI background
    ansi_background_path: Option<PathBuf>,

    /// Blend amount for the ANSI background (0..1)
    background_fade: f32,

    /// The last `window_interaction` hook: the window and when it fired.
    /// See [`Editor::note_window_interaction`].
    last_interaction_hook: Option<(fresh_core::WindowId, Instant)>,

    /// Keybinding resolver (shared with Quick Open CommandProvider)
    keybindings: Arc<RwLock<KeybindingResolver>>,

    /// Shared clipboard (handles both internal and system clipboard)
    clipboard: crate::services::clipboard::Clipboard,

    /// Should the editor quit?
    should_quit: bool,

    /// Each window's trust level as this editor last reacted to it, with
    /// the trust's count of level changes then, and of other projects',
    /// ([`Self::follow_workspace_trust`]): a level or a count that differs
    /// was changed elsewhere (a browser on the folder's workspace server, a
    /// recorded decision), and gets the reaction a change made here gets.
    workspace_trust_seen: std::collections::HashMap<
        fresh_core::WindowId,
        (
            crate::services::workspace_trust::TrustLevel,
            u64,
            (u64, u64),
        ),
    >,

    /// What the workspace-trust prompt on screen asks.
    workspace_trust_question: popup_dialogs::TrustQuestion,

    /// Should the client detach (keep server running)?
    should_detach: bool,

    /// A restore from the recovery store is under way: a file it opens for
    /// an entry it already holds must not look for that file's work again.
    adopting_recovery: bool,

    /// When the file locks were last brought in line with the open buffers
    /// (see [`Editor::sync_file_locks`]).
    last_lock_sync: Option<std::time::Instant>,

    /// Running in session/server mode (use hardware cursor only, no REVERSED style)
    session_mode: bool,

    /// Backend does not render a hardware cursor — always use software cursor indicators.
    software_cursor_only: bool,

    /// The editor draws into the terminal it runs in (false in the GUI):
    /// terminal mode switches such as the bidi mode are written to stdout.
    outer_terminal: bool,

    /// Name of the *named* daemon whose persistence scope this editor uses
    /// (`fresh --cmd daemon new NAME`). `None` in direct mode and for an
    /// unnamed working-directory daemon, which shares the directory's
    /// workspaces and recovery with a direct-mode run. Not a display field —
    /// see `session_display_name`.
    session_name: Option<String>,

    /// Status-bar label for a daemon-backed editor: the daemon's name, or the
    /// working directory for an unnamed one. Cosmetic only.
    session_display_name: Option<String>,

    /// Pending escape sequences to send to client (session mode only)
    /// These get prepended to the next render output
    pending_escape_sequences: Vec<u8>,
    /// Whether the key being handled is the Left or Right arrow: only those
    /// swap in a right-to-left paragraph (`bidi_swap_horizontal`). A motion
    /// bound to a letter (Ctrl+B, a vi `h`), a command or a plugin's action
    /// keeps its logical meaning.
    pub(crate) bidi_arrow_key: bool,

    // status_message, plugin_status_message, prompt moved onto
    // `Window` (Step 0k phase 3) — each window has its own chrome,
    // and the active window's chrome is what renders.
    /// Last terminal window title written via OSC 2. Used so we only write
    /// the escape sequence when the title would actually change, rather
    /// than on every frame.
    last_window_title: Option<String>,

    /// Session mode: a title change for the server to send to the clients,
    /// since the daemon's own stdout is no terminal.
    pending_window_title: Option<String>,

    // `plugin_errors` moved onto `Window`.
    /// Terminal dimensions (for creating new buffers)
    terminal_width: u16,
    terminal_height: u16,

    /// Last layout signature the plugin `resize` hook fired for, used
    /// by `Editor::relayout` to dedupe notifications. The tuple is
    /// `(terminal_width, terminal_height, dock_cols, file_explorer_cols)`
    /// — the content geometry plugins observe. A plugin that answers
    /// `resize` with a layout change loops back through `relayout`; the
    /// signature stops that re-firing once the geometry settles. `None`
    /// until the first relayout.
    last_layout_signature: Option<(u16, u16, u16, u16)>,

    /// The `(window, pane, buffer)` the focus hooks last described — see
    /// `app::focus_announcer`. `None` until the first announcement.
    pub(crate) last_announced_focus: Option<focus_announcer::FocusTriple>,
    /// The chrome region `chrome_focus_changed` last named.
    pub(crate) last_announced_chrome: Option<focus_announcer::ChromeFocus>,

    // LSP manager moved onto `Window`. Access via
    // `Editor::lsp()` / `lsp_mut()` — each window has its own
    // LspManager rooted at its project root.
    // buffer_metadata moved onto `Window` (Step 0l). Access via
    // `self.active_window().buffer_metadata` (or
    // `_mut()`) — each window owns the metadata for its own
    // buffers, alongside the buffer storage itself.
    /// Buffer mode registry (for buffer-local keybindings)
    mode_registry: ModeRegistry,

    /// Tokio runtime for async I/O tasks
    tokio_runtime: Option<crate::services::runtime::LiveRuntime>,

    /// Bridge for async messages from tokio tasks to main loop
    async_bridge: Option<AsyncBridge>,

    /// Connection ids (`AgentChannel::id`) for which a reconnect-forwarder task
    /// has already been spawned. The forwarder awaits each channel's
    /// `reconnect_notify` and turns a hot-swap into an
    /// `AsyncMessage::RemoteReconnected`, so reconnect handling is event-driven
    /// rather than polled. `ensure_remote_reconnect_forwarders` registers one
    /// lazily per remote window; this set makes that idempotent.
    remote_reconnect_forwarders: std::collections::HashSet<u64>,

    /// Last-seen remote-connection state per window, so a per-tick poll can
    /// force a re-render when a link drops or comes back. The background
    /// reconnect task flips `is_remote_connected()` without any input event or
    /// (on a plain drop) async message, so without this poll the status-bar
    /// remote indicator would stay stale — showing "connected" after a drop, or
    /// "(Disconnected)" after the link settled back — until the user happens to
    /// press a key. Only windows with a remote authority are tracked.
    remote_connected_cache: HashMap<fresh_core::WindowId, bool>,

    /// In-flight async system-clipboard reads, keyed by `request_id`.
    /// Each entry owns an anchor (`VirtualText("▍")`) in some buffer
    /// that floats with edits via the marker tree; when the matching
    /// `ClipboardPasteResult` arrives, the pasted text is inserted at
    /// the anchor's *current* position (which may have moved since the
    /// user pressed Ctrl+V). The editor stays fully interactive while
    /// pastes are pending — multiple Ctrl+V presses simply add more
    /// entries, each capturing the OS clipboard contents at the moment
    /// its own background thread starts.
    pub(super) paste_pending: std::collections::HashMap<u64, crate::app::clipboard::PendingPaste>,

    /// Set by `paste()` when it took the slow placeholder path. The
    /// input dispatch reads and clears this to suppress the
    /// otherwise-automatic render for the Ctrl+V keystroke, and the
    /// main loop also reads `paste_render_suppress_until` (below)
    /// to actively veto frame rendering until that deadline.
    pub(super) paste_slow_path_just_armed: bool,

    /// While `Some` and the instant is in the future, the main loop
    /// holds off on rendering even when `needs_render` is set. Used
    /// by the async paste path: when arboard doesn't return inside
    /// the inline budget we plant a placeholder, but on a slow
    /// renderer (LSP-active, remote terminal, dense diagnostics)
    /// each `terminal.draw` is hundreds of ms, so rendering the
    /// placeholder before the paste itself resolves *doubles* the
    /// user-visible latency. Setting this suppresses renders until
    /// the paste deadline; the paste resolve clears it and triggers
    /// a single render with the final text.
    pub(super) paste_render_suppress_until: Option<std::time::Instant>,

    /// The message the status bar last showed, and when it first showed it.
    /// While it is new ([`STATUS_MESSAGE_NEW_FOR`]) a plugin's element on the
    /// bar's left gives it room, so what the editor just said is read in full
    /// (`StatusBar::new_message`); `check_status_message_age` repaints the bar
    /// once it is old. Messages are set in many places and never expire, so
    /// their age is told here, where they are drawn.
    pub(super) status_message_age: Option<StatusMessageAge>,
    /// The status bar has said, this session, that Ctrl+H deletes a word
    /// (`explain_ctrl_h`).
    pub(super) ctrl_h_explained: bool,

    /// Test-only override for the system-clipboard reader used by the
    /// async paste path. `None` in production (the real
    /// `services::clipboard::read_system_clipboard` is used). Tests set
    /// this to a deterministic stub — e.g. `|| None` to simulate a
    /// host with no usable system clipboard (Termux, headless TTY) —
    /// so the internal-clipboard fallback can be exercised in isolation
    /// without touching the real host clipboard.
    pub(super) system_clipboard_reader: Option<fn() -> Option<String>>,
    /// Test override for the system clipboard a terminal paste reads; see
    /// `Clipboard::paste_for_terminal`. `None` reads the real one.
    pub(super) system_clipboard_probe: Option<fn() -> crate::services::clipboard::SystemClipboard>,
    /// The `Buffer::version` each buffer had when `buffer_modified` was last
    /// fired for it. A buffer missing from the map has not been looked at
    /// yet: it is recorded, and nothing is announced for it, so opening a
    /// file is not reported as an edit to it. Entries for closed buffers are
    /// dropped on the next pass. See
    /// `Editor::fire_buffer_modified_for_changed_buffers`.
    pub(crate) plugin_buffer_versions: std::collections::HashMap<BufferId, u64>,
    /// Test override for `clipboard::PASTE_INLINE_WAIT`, the budget
    /// `paste()` gives the clipboard read before it falls back to the
    /// placeholder path. A test that must exercise one of the two paths
    /// sets this rather than racing the real budget: a long one turns the
    /// wait into "block until the read answers" (the fast path), a zero one
    /// into "never wait" (the placeholder path).
    pub(super) paste_inline_wait: Option<std::time::Duration>,

    // split_manager and split_view_states moved onto `Window`. Access
    // via `Editor::split_manager()` / `split_manager_mut()` and
    // `Editor::split_view_states()` / `split_view_states_mut()`.
    // Each window owns its own split tree + per-leaf view state.
    // `previous_viewports` moved onto `Window` (per-leaf state — each
    // window has its own splits, so its own viewport-change tracker).
    // `scroll_sync_manager` moved onto `Window` — pairs splits, which
    // are per-window.

    // file_explorer moved onto `Window`. Access via
    // `Editor::file_explorer()` / `file_explorer_mut()` —
    // each window has its own tree view.
    // `preview` (per-window preview-tab tracker) moved onto `Window`.
    // Each window has its own preview slot.
    /// Plugin-supplied override for the Remote Indicator. Takes
    /// precedence over the authority-derived state at render time.
    /// Cleared on editor restart (plugins must reassert the state
    /// after `setAuthority`). See
    /// `PluginCommand::SetRemoteIndicatorState`.
    pub remote_indicator_override: Option<crate::view::ui::status_bar::RemoteIndicatorOverride>,

    /// Local filesystem for editor-internal files (log files, status
    /// log). Stays separate from `authority` because these are the
    /// editor's own private state — they live on the host disk
    /// regardless of where the user is editing.
    local_filesystem: Arc<dyn FileSystem + Send + Sync>,

    // `file_explorer_visible`, `file_explorer_sync_in_progress`,
    // `file_explorer_width`, `file_explorer_side`,
    // `pending_file_explorer_show_*`, `file_explorer_decorations`,
    // `file_explorer_decoration_cache` all moved onto `Window`. The
    // file-explorer view itself was already per-window since Step 0b;
    // these chrome flags follow.
    /// File explorer clipboard for cut/copy/paste of files and directories
    // `file_explorer_clipboard` moved onto `Window`.

    // `menu_bar_visible`, `menu_bar_auto_shown`, `tab_bar_visible`,
    // `status_bar_visible`, `prompt_line_visible` moved onto `Window` —
    // per-window UI toggles. (Mouse capture is the exception: it is one
    // global terminal property, so it lives on `Editor.mouse_capture`,
    // shared into every window — see that field.)

    // `same_buffer_scroll_sync` moved onto `Window` — per-window UX
    // toggle, since the split tree it controls is per-window.
    /// Mouse cursor position (for GPM software cursor rendering)
    /// When GPM is active, we need to draw our own cursor since GPM can't
    /// draw on the alternate screen buffer used by TUI applications.
    // `mouse_cursor_position`, `gpm_active`, `key_context` moved onto `Window`.

    /// Menu state (active menu, highlighted item)
    menu_state: crate::view::ui::MenuState,

    /// Menu configuration (built-in menus with i18n support)
    menus: crate::config::MenuConfig,

    /// All editor sessions, keyed by id. The active window's `root` is
    /// the editor's working directory — see `working_dir()`, which
    /// derives it. There is deliberately no separate `working_dir`
    /// field: it cannot drift out of sync with the active window
    /// (issue #2056). Holds exactly one session (the "base") until the
    /// orchestrator adds more.
    pub(crate) windows: HashMap<fresh_core::WindowId, crate::app::window::Window>,

    /// Request ids of `attachRemoteAgent` connects currently in flight (added
    /// when the connect is spawned, removed when it settles). Lets a plugin
    /// cancel a pending connect (the New-Session dialog's Cancel).
    pub(crate) remote_attach_inflight: std::collections::HashSet<u64>,
    /// Request ids of in-flight attaches the plugin asked to cancel. When the
    /// connect later resolves, the result (authority + carrier keepalive) is
    /// dropped instead of installed — so no window is created and the carrier
    /// is torn down — and a failure is ignored.
    pub(crate) remote_attach_cancelled: std::collections::HashSet<u64>,
    /// Cancellation senders for the background connect threads, keyed by
    /// request id. The connect runs on a detached thread (so the carrier's
    /// runtime outlives it); signalling here makes that thread's `select!` drop
    /// the in-flight connect future, which drops the ssh child (spawned
    /// kill-on-drop) — so even a hung handshake leaves no orphaned process. The
    /// thread then finishes and its result is discarded. Cleared on settle.
    pub(crate) remote_attach_cancels:
        std::collections::HashMap<u64, tokio::sync::oneshot::Sender<()>>,

    /// Id of the currently active session.
    pub(crate) active_window: fresh_core::WindowId,

    /// Windows whose persisted workspace (files/splits) has not yet
    /// been restored from disk. Startup materializes only the
    /// foreground (CLI-dir) window eagerly; every other discovered
    /// session is seeded with an empty layout and listed here, then
    /// restored lazily on first dive or preview via
    /// `materialize_window`.
    pub(crate) materialize_pending: std::collections::HashSet<fresh_core::WindowId>,

    /// Whether workspace files (`workspaces/*.json`) may be written at all;
    /// `false` under `--no-restore`. Quit-time saves and mid-session
    /// checkpoints must be suppressed together — a checkpoint that ignored
    /// the flag persisted the source workspace while the co-tenant extracted
    /// out of it was never written, silently dropping it (#2735). Enforced
    /// in [`Editor::save_workspace_for`].
    pub(crate) workspace_persistence_enabled: bool,

    /// Persisted **remote** sessions (SSH / kube) discovered at boot but not
    /// yet connected — there is deliberately **no `Window`** for them, because a
    /// `Window` must always own its session's *real* authority and a remote
    /// session's authority does not exist until it connects. Representing them
    /// as `Window`s would force a dummy local-placeholder authority (the old
    /// "shell"), which is exactly the "local before, remote later" pattern that
    /// silently ran restored terminals on the local host. Instead they live
    /// here as authority-less descriptors: listed in the dock via the
    /// `WindowInfo` snapshot, and promoted to a real `Window` (born with the
    /// connected SSH/kube authority, restoring their workspace through it) only
    /// when the user dives in — see `bring_dormant_remote_online`. Keyed by the
    /// id they will adopt as a `Window`.
    pub(crate) dormant_remote: std::collections::HashMap<
        fresh_core::WindowId,
        crate::workspace_server::host::registry::PersistedWindow,
    >,

    /// Windows whose *contents* are still being built — the Orchestrator's
    /// "create a workspace" flow, where the `git worktree add` behind a new
    /// workspace can run for a long time on a big repo or a slow disk.
    ///
    /// The window itself is entirely real from the moment the user asks for
    /// it: a `Window` with its own id, durable `stable_id`, label, and local
    /// authority, so it can be focused, renamed, filed into a folder,
    /// archived, or closed exactly like any other workspace. Only what it
    /// *shows* differs — [`Editor::render_preparing_shell_page`] paints the
    /// progress line here instead of an empty scratch buffer, the same shape
    /// a not-yet-connected remote session shows.
    ///
    /// The entry is dropped when the workspace's terminal is finally seeded
    /// into it (via `create_window_with_terminal`'s adopt path), at which
    /// point the window renders as the ordinary session it has become.
    pub(crate) preparing_windows: std::collections::HashMap<fresh_core::WindowId, PreparingWindow>,

    /// Optional plugin-provided order/subset for the Next/Prev Window
    /// commands. When `Some`, those commands cycle through exactly these
    /// window ids in this order (ids no longer open are skipped); when
    /// `None`, the default (every window, by id) applies. Set by the
    /// orchestrator dock so paging windows visits exactly the sessions
    /// the dock currently shows. See `cycle_active_window`.
    pub(crate) window_cycle_order: Option<Vec<fresh_core::WindowId>>,

    // LSP request-tracking state (next_lsp_request_id,
    // pending_*_requests, *_in_flight, completion_items,
    // dabbrev_state, etc.) all moved onto `Window` in Step 0k.
    // `completion_service` moved onto `Window` — orchestrates this
    // window's per-window completion providers (dabbrev, buffer words,
    // LSP, plugin providers).
    // `lsp_diagnostic_namespace` moved onto `Window` — overlay
    // namespace key for diagnostic overlays, which are buffer overlays
    // and follow buffers onto the window.
    // `interactive_replace_state` moved onto `Window` — per-window
    // search-and-replace session state.
    // `mouse_state` moved onto `Window` — drag targets reference per-window LeafIds.
    // `tab_context_menu`, `file_explorer_context_menu`, `theme_info_popup`
    // moved onto `Window`.
    // `chrome_layout` moved onto `Window` — each window has its own
    // status bar, menu, prompt overlay, and popups.
    /// Command registry for dynamic commands
    command_registry: Arc<RwLock<CommandRegistry>>,

    /// Edit rules plugins register for Enter / Tab / Shift+Tab per language;
    /// windows share it through `WindowResources::edit_rules`.
    edit_rules: Arc<RwLock<fresh_core::edit_rules::EditRuleRegistry>>,

    /// Quick Open registry for unified prompt providers
    quick_open_registry: QuickOpenRegistry,

    /// URI schemes a plugin has claimed via `registerLspUriScheme`. When an
    /// LSP navigation (e.g. go-to-definition) resolves to a non-`file://`
    /// URI whose scheme is in this set, the core fires the
    /// `lsp_open_external_uri` hook and lets the plugin fetch/open the
    /// target instead of showing the "external location" fallback message.
    /// Keeps synthetic-document handling (slangd's `slang-synth://`, jdtls's
    /// `jdt://`, …) out of the core: the core only dispatches by scheme.
    pub(crate) lsp_uri_schemes: std::collections::HashSet<String>,

    /// Plugin manager (handles both enabled and disabled cases)
    /// Plugin manager, wrapped in `Arc<RwLock<>>` so windows can fire
    /// hooks (`run_hook`) via WindowResources without holding an
    /// `&mut Editor` reference. `&self` methods (run_hook,
    /// deliver_response, has_subscribers, …) take a read lock; the
    /// few `&mut self` methods (process_commands, check_thread_health,
    /// test_inject_command) take a write lock.
    plugin_manager: std::rc::Rc<RwLock<PluginManager>>,

    // `plugin_dev_workspaces` moved onto `Window` — keyed by `BufferId`,
    // and buffers are per-window, so the workspace map follows.
    /// Registry of status-bar tokens contributed by plugins.
    /// Key: "plugin_name:token_name" (e.g., "git_statusbar:branch"); value: display title.
    /// Global and lifetime-checked. Per-buffer values live on each `Window`.
    status_bar_token_registry: Mutex<HashMap<String, String>>,
    /// Values plugins publish for web skins (`set_skin_value`), by "plugin:name".
    skin_values: std::collections::BTreeMap<String, String>,

    /// Registry of plugin-provided config schemas, keyed by plugin name.
    /// Each value is the validated JSON schema describing
    /// `plugins.<name>.settings.*`. Populated at startup from
    /// `<plugin_name>.schema.json` sidecar files discovered next to plugin
    /// `.ts`/`.js` files; the Settings UI reads this to render a
    /// per-plugin page under "Plugins".
    pub(crate) plugin_schemas:
        std::sync::Arc<std::sync::RwLock<HashMap<String, serde_json::Value>>>,

    /// `setSetting(path, value)` writes and `registerLanguageConfig`
    /// languages, in the order they were made. They live only in memory,
    /// so a config re-resolved from disk (a Settings save,
    /// `reloadConfig()`) gets them laid back on top — otherwise the next
    /// save would silently undo them (#3791).
    pub(crate) runtime_settings: editor_init::RuntimeSettings,

    /// Installed language packs' languages, laid back under the files' own
    /// on a config re-resolved from disk: see [`SessionLanguages`].
    pub(crate) session_languages: SessionLanguages,

    // `seen_byte_ranges` moved onto `Window` — keyed by `BufferId`
    // which lives on `Window`, so the tracker follows the buffers.

    // panel_ids moved onto `Window`. Access via
    // `Editor::panel_ids()` / `panel_ids_mut()` — those resolve to
    // the active window's dock occupancy. Each window owns its own
    // utility-dock; switching windows doesn't share dock state.
    // `buffer_groups`, `buffer_to_group`, `next_buffer_group_id`
    // moved onto `Window` — each window has its own buffer groups.

    // grouped_subtrees moved onto `Window` — each window owns its
    // own buffer-group subtrees (a window with a Live Grep panel
    // open doesn't share the panel state with sibling windows).
    /// Cancellation senders for background processes spawned via
    /// `spawnBackgroundProcess`, keyed by process id. Firing (or dropping)
    /// the sender makes the spawn task kill and reap the child and then
    /// send `ProcessExit`. Entries are removed on that `ProcessExit`.
    background_process_handles: HashMap<u64, tokio::sync::oneshot::Sender<()>>,

    /// Writers for the stdin of background processes spawned with `stdin`,
    /// keyed by process id. Dropping one closes the process's stdin.
    background_process_stdin: HashMap<u64, tokio::sync::mpsc::UnboundedSender<String>>,

    /// Cancellation senders for host-side processes spawned via
    /// `spawnHostProcess`. Firing the sender (or dropping it) triggers
    /// an in-task `child.start_kill()` so the process is reaped, not
    /// just orphaned. Entries are removed when the spawn task sends
    /// its terminal `PluginProcessOutput`.
    host_process_handles: HashMap<u64, tokio::sync::oneshot::Sender<()>>,
    /// Pictures programs drew for plugins, and those shown in buffers
    /// (`captureProgramImage`, `placeProgramImage`).
    pub(crate) buffer_images: buffer_images::BufferImages,
    /// FIFO queue of plugin `editor.getNextKey()` callbacks awaiting a
    /// keypress. While non-empty, the next key arriving in
    /// `handle_key` is consumed by resolving the front-most callback
    /// rather than dispatching to mode bindings or other handlers.
    // `pending_next_key_callbacks`, `key_capture_active`,
    // `pending_key_capture_buffer` moved onto `Window`.
    // `lsp_progress`, `lsp_server_statuses`, `lsp_window_messages`,
    // `lsp_log_messages` moved onto `Window` — each window has its own
    // LspManager, so the progress/status/message streams describe that
    // manager's servers, not the editor's.

    // `diagnostic_result_ids` moved onto `Window` — each window has its
    // own LspManager and therefore its own per-URI result_id stream.
    // `stored_push_diagnostics`, `stored_pull_diagnostics`,
    // `stored_diagnostics`, `stored_folding_ranges` moved onto
    // `Window` — URI-keyed but each URI maps to a buffer in a specific
    // window's LSP set, so the maps describe one window's diagnostics.
    /// Event broadcaster for control events (observable by external systems)
    event_broadcaster: crate::model::control_event::EventBroadcaster,

    /// This editor is the daemon a bare `fresh` with
    /// [`Config::auto_attach`](crate::config::Config::auto_attach) on attaches
    /// to (the launch is still called Orchestrator mode internally).
    ///
    /// Read through [`Editor::orchestrator_mode`]. Set once at
    /// construction and never mutated: it describes how the process was
    /// started, which cannot change while it runs — unlike the config field
    /// of the same name, which is a preference the user can flip mid-session
    /// and which only governs the *next* bare launch.
    orchestrator_mode: bool,

    /// This editor was launched to open the files on its command line rather
    /// than a session. Read through [`Editor::file_launch`]. Like
    /// `orchestrator_mode`, a property of the invocation fixed at
    /// construction.
    file_launch: bool,

    /// This launch opened piped standard input (`cmd | fresh`, `fresh -`):
    /// set by [`Editor::open_stdin_buffer`], which only the launch calls.
    /// Read through [`Editor::stdin_launch`].
    stdin_launch: bool,

    /// The two files of a `fresh --diff LEFT RIGHT` launch, absolute. Read
    /// through [`Editor::diff_launch`]; set once, before the `ready` hook,
    /// by [`Editor::set_diff_launch`].
    diff_launch: Option<(std::path::PathBuf, std::path::PathBuf)>,

    /// Until when a `--diff` launch holds back the editor's frames: set with
    /// the pair, cleared once the plugin showing it says it is on screen
    /// (see [`Editor::holds_launch_frames`]).
    diff_launch_hold: Option<std::time::Instant>,

    /// Every persisted workspace has been read into `windows`. False until
    /// something uses the registry; see
    /// [`Editor::ensure_all_workspaces_loaded`].
    all_workspaces_loaded: bool,

    /// The plugins as a client of the editor's workspace server, from
    /// their first request (`editor.workspaceServer`).
    workspace_server_client: Option<workspace_registry::ServerClient>,

    // bookmarks moved onto `Window` (Step 0f).
    /// Macro record/playback subsystem (owns `macros`, `recording`,
    /// `last_register`, and the `playing` guard flag).
    // `macros` moved onto `Window`.

    /// Clickable lines per buffer, from `editor.setLineTargets`.
    ///
    /// Editor-owned rather than plugin-owned so a view outlives the script
    /// that built it: a one-shot agent can leave behind an index whose lines
    /// still open their targets long after it has exited.
    #[cfg(feature = "plugins")]
    line_targets: std::collections::HashMap<fresh_core::BufferId, Vec<fresh_core::api::LineTarget>>,

    /// Plugins' items for the file explorer's and the tabs' right-click
    /// menus (`addFileExplorerMenuItem` / `addTabMenuItem`), in the order
    /// they were added. Editor-wide, like the plugins; each menu copies the
    /// ones it offers when it opens.
    plugin_context_menu_items: Vec<fresh_core::api::PluginContextMenuItem>,

    /// Opens a file in the app the system uses for its type
    /// (`openInSystemApp`); tests replace it so they launch nothing.
    #[cfg(feature = "plugins")]
    system_opener: SystemOpener,

    /// Pending plugin action receivers (for async action execution)
    #[cfg(feature = "plugins")]
    pending_plugin_actions: Vec<(
        String,
        crate::services::plugins::thread::oneshot::Receiver<anyhow::Result<()>>,
    )>,

    /// Flag set by plugin commands that need a render (e.g., RefreshLines)
    #[cfg(feature = "plugins")]
    plugin_render_requested: bool,
    /// A frame is owed: the last frame's reconcile moved a viewport under
    /// the rectangle layout gave it (a resize), so what was described from
    /// the viewport before the move — a scrollbar's thumb — is a frame
    /// behind what was painted. Taken by the main loop's tick.
    pub(crate) frame_requested: bool,

    /// Clone of the buffer as it stood at the end of the previous render
    /// pass. Ratatui's `swap_buffers` resets the "current" buffer, so at
    /// the start of the next draw `frame.buffer_mut()` is blank rather
    /// than the previous frame; animations need what the user actually
    /// saw. Editor-wide, not per-window: only the active window paints,
    /// so a per-window copy would go stale the moment focus moved, and
    /// cross-window transitions read it from the *incoming* window.
    last_rendered_frame: Option<ratatui::buffer::Buffer>,

    /// Plugin commands the frame budget deferred, in arrival order. Drained
    /// ahead of the plugin channel on the next tick so a burst is spread
    /// across frames without reordering.
    #[cfg(feature = "plugins")]
    plugin_command_backlog: std::collections::VecDeque<fresh_core::api::PluginCommand>,

    /// `editor.getRenderedRows()` requests (split, request id) waiting
    /// for the next frame, which answers them from what it drew.
    #[cfg(feature = "plugins")]
    pending_rendered_rows: Vec<(fresh_core::WindowId, fresh_core::LeafId, u64)>,

    /// The window the frame being drawn belongs to, and what its own text
    /// pass drew in each pane, taken right after that pass. Cleared at the
    /// start of every frame, so `getRenderedRows` answers only for a pane
    /// that frame drew: a pane it skipped keeps an old view, whose rectangle
    /// now holds other cells, and a window embed painted later in the frame
    /// settles the same leaves again at its own rectangles.
    #[cfg(feature = "plugins")]
    drawn_text_panes: Option<(
        fresh_core::WindowId,
        std::collections::HashMap<fresh_core::LeafId, rendered_rows::DrawnPane>,
    )>,

    /// Cancellation flag for the in-flight `grepProject`, if any. A new
    /// request supersedes the old one rather than queueing behind it.
    #[cfg(feature = "plugins")]
    grep_project_cancel: std::collections::HashMap<String, Arc<fresh_core::api::SearchHandleState>>,

    /// Buffers being searched alone (`searchBuffer`), a slice per tick.
    open_buffer_searches: Vec<open_buffer_search::OpenBufferSearch>,

    /// Project searches the workspace server is making for plugins.
    #[cfg(feature = "plugins")]
    server_searches: Vec<server_search::ServerSearch>,
    /// The last id given a project search on a workspace server.
    #[cfg(feature = "plugins")]
    next_server_search: u64,

    /// Live `editor.setInterval` / `setTimeout` timers, checked once per
    /// tick by `check_plugin_timers`. Held on the editor rather than in the
    /// plugin runtime on purpose: the editor's tick is what runs whether or
    /// not any JS is awaiting, which is the property that makes a timer fire
    /// the same way regardless of where it was created.
    #[cfg(feature = "plugins")]
    plugin_timers: Vec<crate::app::plugin_timers::PluginTimer>,

    /// The macro replay in progress, if any. A replay outlives the call that
    /// started it when it waits on a plugin step; see `play_macro`.
    macro_replay: Option<crate::app::macro_actions::MacroReplay>,

    /// Keys and plays that arrived while `macro_replay` was parked, run in
    /// order once it ends (`resume_macro_replay`).
    #[cfg(feature = "plugins")]
    deferred_replay_input: std::collections::VecDeque<crate::app::macro_actions::DeferredInput>,

    /// The plugin handler that keys are queued behind while it runs; see
    /// `plugin_key_hold`.
    #[cfg(feature = "plugins")]
    plugin_key_hold: Option<crate::app::plugin_key_hold::PluginKeyHold>,

    /// Keys that arrived while `plugin_key_hold` was set, run in order once
    /// it lifts (`run_held_plugin_keys`).
    #[cfg(feature = "plugins")]
    held_plugin_keys: std::collections::VecDeque<crate::app::plugin_key_hold::HeldKey>,

    /// True while `handle_key` is routing a keystroke, so a plugin action
    /// dispatched from it can be told apart from one a command, a macro or
    /// a plugin started.
    #[cfg(feature = "plugins")]
    dispatching_key: bool,

    /// True while dispatching a prompt-opening plugin action, so typed keys
    /// wait for the prompt (`dispatch_prompt_opening_plugin_action`).
    #[cfg(feature = "plugins")]
    dispatching_prompt_opener: bool,

    /// True while dispatching actions that are a plugin's doing rather than
    /// the user's (a timer tick, an `executeActions` step), so
    /// `record_macro_action` leaves them out of an in-flight recording. Set
    /// through `without_macro_recording`.
    #[cfg(feature = "plugins")]
    suppress_macro_recording: bool,

    /// Registered diff baselines (registerDiffBaseline plugin API family).
    /// Shared with off-loop loader tasks; see `app/diff_baselines.rs`.
    #[cfg(feature = "plugins")]
    diff_baselines: crate::app::diff_baselines::BaselineStore,

    /// Next baseline id to allocate (editor thread only).
    #[cfg(feature = "plugins")]
    next_diff_baseline_id: u64,

    /// Async messages the frame budget deferred, in arrival order. Drained
    /// ahead of the bridges on the next tick.
    async_message_backlog: std::collections::VecDeque<crate::services::async_bridge::AsyncMessage>,

    /// Pending chord sequence for multi-key bindings (e.g., C-x C-s in Emacs)
    /// Stores the keys pressed so far in a chord sequence
    // `chord_state` moved onto `Window`.

    // (Historical `pending_lsp_confirmation` and `pending_lsp_status_popup`
    // fields moved onto `Popup::resolver` — each popup carries its own
    // "how do I confirm?" identity, so `handle_popup_confirm` dispatches
    // by matching the focused popup's resolver instead of racing through
    // a precedence cascade of side-channel `Option`s that a second
    // simultaneously-open popup could steal.)
    /// Languages the user has interactively dismissed from the LSP popup.
    ///
    /// Pending Save-As queue for the "save and quit" flow.
    ///
    // `last_auto_revert_poll`, `last_file_tree_poll`, `git_index_resolved`,
    // `explorer_watches` are on `Window`: the disk poll's pacing and the
    // file tree's watches are per-window.
    /// File open dialog state (when PromptType::OpenFile is active)
    // `file_open_state` moved onto `Window`.

    /// Recovery service for auto-recovery-save and crash recovery.
    /// `Arc<Mutex>` because it is shared into every `Window` via
    /// `WindowResources` so per-window restore / auto-save can reach it
    /// without an active-window flip.
    recovery_service: std::sync::Arc<std::sync::Mutex<RecoveryService>>,

    /// Live terminal mouse-capture state — the single source of truth for
    /// the **View → Mouse Support** toggle. Mouse capture is a property of
    /// the one controlling terminal, not of any individual window
    /// (toggling it issues `Enable`/`DisableMouseCapture` on the process
    /// stdout), so it is shared by `Arc` into every `Window` via
    /// `WindowResources` rather than stored per-window. Seeded at startup
    /// from the real `TerminalModes` state. Switching windows always shows
    /// the same, accurate value (#2504).
    pub(crate) mouse_capture: std::sync::Arc<std::sync::atomic::AtomicBool>,

    /// Request a full terminal clear and redraw on the next frame
    full_redraw_requested: bool,

    /// The status bar's elements for the frame being rendered.
    ///
    /// Kept because reading a rectangle
    /// back out of the tree needs to know *which* element each key belongs to,
    /// and that is the description. Set by `shell_frame`; read by the popup
    /// anchors, the click rail and the web projection — all of which used to
    /// re-run the placement walk instead.
    pub(crate) shell_frame_status_bar: Option<crate::view::shell::status_bar::StatusBar>,
    /// What the pointer is over *in the shell's tree*, as the tree itself
    /// reported it.
    ///
    /// **The** hover target now, read through `Editor::hovered`. It had to be
    /// its own field while a `mouse_state` one existed beside it, written by
    /// the legacy hover walk on every motion event: a migrated surface's box
    /// was deleted, so that walk found nothing there and cleared whatever the
    /// tree had just set. Two owners, one field.
    ///
    /// Two earlier attempts at that were worse. Claiming the `Move` in the
    /// tree killed the plugin `mouse_move` hook, the terminal-link and LSP
    /// hover trackers, and any drag whose pointer crossed the migrated row. A
    /// one-event flag saying "the tree answered" flickered, because `Enter`
    /// fires once on the way in and says nothing on the motions that follow
    /// inside the same node.
    ///
    /// Separate ownership was the answer, and then the walk went, and with it
    /// the field it wrote.
    pub(crate) shell_hover: Option<crate::app::types::HoverTarget>,

    /// The screen cell of the press that is dispatching a mouse binding.
    ///
    /// **Set for the span of one dispatch, by the fact the frame's mouse
    /// observer sends.** A keymap binding carries static `args`, so an action
    /// that is about *where the pointer was* cannot read its position from
    /// them; it reads it here. Outside a mouse binding's dispatch this is
    /// `None`, and an action that needs a cell does nothing — which is what a
    /// key-bound invocation of such an action should do.
    pub(crate) mouse_binding_cell: Option<(u16, u16)>,
    /// The migration shell's retained tree: elements, focus, and the dirty
    /// set, surviving across frames.
    ///
    /// Held in an `Option` and **moved out for the duration of a frame**. The
    /// display list is borrowed from the `Ui` while the fold calls back into
    /// `&mut Editor` for host regions; as a plain field those borrows would
    /// conflict and the callback could not take the `with_all_mut` split that
    /// painting a buffer needs. Moving it out makes it a local for the frame,
    /// which is the same disjointness the library's own tutorial gets by
    /// keeping `app` and `ui` side by side in `main`.
    pub(crate) shell_ui: Option<fresh_ui::Ui<crate::view::shell::msg::UiMsg>>,

    /// The shell's description has changed since the tree was last laid out
    /// from it, and no frame has carried the change yet.
    ///
    /// **Input is never routed over a tree older than the facts it routes
    /// over.** A panel's focus fact, its spec and its model state are read by
    /// the description, and the tree follows them on the next frame — a
    /// plugin's `setFocusKey` onto a widget the same write introduced lands on
    /// the frame that builds it, with nothing held back or replayed. What that
    /// leaves is the batch: two keys processed with no frame between them,
    /// the first moving a panel's focus (the dock's `/` to its filter) and the
    /// second a Tab the tree would resolve from where focus *was*. So a
    /// dispatch that finds this set lays the tree out first
    /// (`Editor::lay_out_shell_if_stale`), from the same frame builder
    /// `render` uses, and only then routes the key.
    pub(crate) shell_description_stale: bool,

    /// Where the shell tree's `Persisted` values live, and the handle that can
    /// drop a window's.
    ///
    /// The `Ui` holds this too — that is how `Persisted` reaches it — but the
    /// tree can only ever say "this subtree is not currently shown", which is
    /// exactly the case where a window's values must be *kept*. Deciding that
    /// a scope is dead is the host's call and nobody else's, so the editor
    /// keeps its own handle and calls `forget_scope` when a window closes.
    /// Without that the map grows for the life of the process, and a later
    /// window reusing a freed id would inherit the dead one's view state.
    pub(crate) shell_store: std::rc::Rc<fresh_ui::behavior::MemStore>,

    /// The mouse event currently being routed, and whether it was a double.
    ///
    /// Set immediately before the tree is offered the pointer. Its last
    /// reader is the legacy split walk (`chrome::splits`), which distinguishes
    /// a drag from a move — which a tree `Event` deliberately cannot, since
    /// the library routes drags by pointer capture instead. Retires with the
    /// pane as a host leaf (S7).
    pub(crate) shell_pointer_event: Option<(crossterm::event::MouseEvent, bool)>,
    /// The key the tree is being offered, for the same reason and on the same
    /// terms.
    ///
    /// Set immediately before the tree is offered the key, and read only by
    /// `UiFact::ModalKey`. A modal's interior reads a crossterm `KeyEvent` —
    /// a larger vocabulary than the tree's `KeyPress`, which has no variant
    /// for a media key or a modifier-only press — so the tree decides *which
    /// surface* the key belongs to and the key itself stays here. Retires with
    /// those interiors.
    pub(crate) shell_key_event: Option<crossterm::event::KeyEvent>,

    /// The viewport a *page* panel scrolls in, per buffer-mounted panel that
    /// declared `WidgetPanelOptions::page`. The tree owns the window; this
    /// is the host's handle on it — `scrollToWidget` and the page's arrow
    /// keys are commands on it, applied by the layout that measured the
    /// page (`fresh_ui::behavior::Anchor`).
    pub(crate) page_anchors:
        HashMap<crate::widgets::PanelKey, std::rc::Rc<fresh_ui::behavior::Anchor>>,

    /// Where the reader is on a page that asked for `focusFollowsCursor`:
    /// `(row, column)` in the page's **content**, which is what the tree laid
    /// out — not a screen cell and not a byte of the mirror.
    ///
    /// **A page's reading position is the host's, because a page has no caret
    /// of its own.** The surface it replaced was a document in a buffer, where
    /// the buffer's caret was both "where I am reading" and "what Enter acts
    /// on"; a described page is a tree in one viewport, and its mirror buffer
    /// neither scrolls nor shows a caret. So the fact moves here, beside the
    /// window it drives (`Editor::page_anchors`): the movement keys move it,
    /// focus is resolved from it, and the anchor reveals the row it lands on.
    ///
    /// Absent means the top of the page, which is where a page opens.
    pub(crate) page_reading: HashMap<crate::widgets::PanelKey, (u32, u16)>,

    /// The rows each pane-mounted panel's buffer was last written from —
    /// see `app::pane_mirror`. A layout whose rows come out equal writes
    /// nothing.
    pub(crate) pane_mirrors: HashMap<crate::widgets::PanelKey, Vec<String>>,

    /// The editor-wide **input mode**: a modal-editing personality such as
    /// vi, set by a plugin with `setInputMode`. Editor state, not window
    /// state, because it is a preference about how the user types, not
    /// about any one workspace: it applies in every window — one created
    /// after it was set included — and nothing window-scoped can clear it.
    /// A window's own `Window::editor_mode` outranks it there, and a
    /// buffer's or a focused panel's mode outranks both
    /// (`Editor::effective_mode`).
    pub(crate) input_mode: Option<String>,

    /// Request the event loop to suspend the process (SIGTSTP on Unix).
    /// Consumed by the outer event loop after the current action returns.
    suspend_requested: bool,

    /// Time source for testable time operations
    time_source: SharedTimeSource,

    /// Last auto-recovery-save time for rate limiting
    // `last_auto_recovery_save`, `last_persistent_auto_save` moved onto `Window`.

    /// Active custom contexts for command visibility
    /// Plugin-defined contexts like "config-editor" that control command availability
    // `active_custom_contexts` moved onto `Window`.

    /// Plugin-managed global state, isolated per plugin name.
    /// Outer key is plugin name, inner key is the state key set by the plugin.
    plugin_global_state: HashMap<String, HashMap<String, serde_json::Value>>,
    /// Keys of `plugin_global_state` this instance changed (set or deleted)
    /// and has not yet flushed. The on-disk `orchestrator/state/<plugin>.json`
    /// is shared with any concurrently running editor process, so persistence
    /// merges exactly these keys over the file's current content instead of
    /// snapshotting the whole in-memory map — a stale instance must not
    /// revert keys another instance wrote after this one booted.
    plugin_global_dirty: HashMap<String, std::collections::HashSet<String>>,
    /// Warning log receiver and path (for tracking warnings)
    warning_log: Option<(std::sync::mpsc::Receiver<()>, PathBuf)>,

    /// Status message log path (for viewing full status history)
    status_log_path: Option<PathBuf>,

    /// Warning domain registry for extensible warning indicators
    /// Contains LSP warnings, general warnings, and can be extended by plugins
    // `warning_domains` moved onto `Window`.

    /// Periodic update checker (checks for new releases every hour)
    update_checker: Option<crate::services::release_checker::PeriodicUpdateChecker>,

    /// Lifecycle of an interactive in-editor self-update, reflected by the
    /// status-bar update indicator (see `SelfUpdatePhase`).
    self_update_phase: crate::services::release_checker::SelfUpdatePhase,

    /// The local terminal running an interactive self-update, if one is in
    /// flight — matched against `TerminalExited` to move the indicator to its
    /// terminal state. `None` once reaped.
    self_update_terminal: Option<fresh_core::TerminalId>,

    /// The (window, buffer) of the update terminal, so the indicator can switch
    /// back to it on click. The update always runs locally, so this is a local
    /// terminal buffer regardless of the window's authority.
    self_update_output: Option<(fresh_core::WindowId, fresh_core::BufferId)>,

    // Terminal subsystem moved onto `Window` (Step 0d). PTYs and
    // their backing files belong to the window that spawned them, so
    // closeWindow joins the threads. Access through methods on Window
    // (called via `self.windows.get_mut(&id).unwrap().method(...)`),
    // not via accessors on Editor.
    /// Plugin-driven filesystem watchers (lazily constructed —
    /// the underlying notify backend spawns a thread, so it's
    /// nicer to defer until the first `watchPath` call). See
    /// `services/file_watcher.rs`.
    #[cfg(feature = "plugins")]
    file_watcher_manager: crate::services::file_watcher::FileWatcherManager,

    /// Test-only log of `path_changed` plugin events. Captured by
    /// `async_dispatch` whenever a PathChanged AsyncMessage arrives,
    /// so e2e tests can assert filesystem events reached the editor
    /// without standing up a JS plugin. Production builds never read
    /// this.
    pub(crate) path_changes_for_test: Vec<(u64, std::path::PathBuf, &'static str)>,

    /// Test-only sink for the most-recent `WatchPathRegistered`
    /// plugin response, keyed by request_id. Used by
    /// `watch_path` e2e tests to read back the allocated handle.
    pub(crate) last_watch_response_for_test: Option<(u64, Result<u64, String>)>,

    /// Plugin-driven session preview override. When `Some(sid)`
    /// and the floating-overlay prompt is open, the overlay's
    /// preview pane renders the *entire* split tree of session
    /// `sid` natively — Primitive #1 in
    /// `docs/internal/orchestrator-sessions-design.md` §
    /// "Rich Control Room rendering".
    pub(crate) preview_window_id: Option<fresh_core::WindowId>,

    // terminal_buffers / terminal_backing_files / terminal_log_files
    // moved onto `Window` (Step 0d).
    // `ephemeral_terminals` moved onto `Window` — TerminalManager and
    // its terminals are per-window (Step 0d), so the ephemeral set
    // follows.

    // `terminal_mode` moved onto `Window`. Per-window because each
    // window has its own active terminal buffer.
    /// Whether keyboard capture is enabled in terminal mode.
    /// When true, ALL keys go to the terminal (except Ctrl+` to toggle).
    /// When false, UI keybindings (split nav, palette, etc.) are processed first.
    // `keyboard_capture` moved onto `Window`.

    // A terminal buffer's remembered live/scrollback interaction mode is
    // part of its per-window `Window::terminal_buffers` record
    // (`TerminalBuffer::mode`).
    /// Timestamp of the previous mouse click (for multi-click detection)
    // `previous_click_time`, `previous_click_position`, `click_count` moved onto `Window`.

    /// Settings UI state (when settings modal is open)
    pub(crate) settings_state: Option<crate::view::settings::SettingsState>,

    /// Calibration wizard state (when calibration modal is open)
    pub(crate) calibration_wizard: Option<calibration_wizard::CalibrationWizard>,

    // `event_debug` modal state moved to `Window` — each window has its
    // own debug overlay (the dialog records keystrokes destined for that
    // window's input pipeline, so it's logically per-window).
    /// Keybinding editor state (when keybinding editor modal is open)
    pub(crate) keybinding_editor: Option<keybinding_editor::KeybindingEditor>,

    /// Key translator for input calibration (loaded from config)
    pub(crate) key_translator: crate::input::key_translator::KeyTranslator,

    /// Terminal color capability (true color, 256, or 16 colors)
    color_capability: crate::view::color_support::ColorCapability,

    /// The terminal is a Linux console (`TERM=linux`), whose fonts lack some
    /// glyphs Fresh draws by default — the indentation guide's `▏` shows as
    /// `#` there. Set from the environment, per frame in a daemon.
    pub(crate) linux_console: bool,

    /// Hunks for the Review Diff tool
    // `review_hunks` moved onto `Window`.

    /// Editor-level popups that float above any buffer regardless of which
    /// one is active. Plugin notifications (showActionPopup) live here so a
    /// switch to a virtual buffer (Dashboard, diagnostics panel, …) doesn't
    /// hide them mid-decision.
    ///
    /// Each plugin popup carries its `popup_id` inside its
    /// `PopupResolver::PluginAction` — no parallel side-channel stack.
    pub(crate) global_popups: crate::view::popup::PopupManager,

    // composite_buffers + composite_view_states moved onto `Window` —
    // composite-buffer panels (Live Grep results, Diagnostics list,
    // References, etc.) belong to the window that opened the panel.
    /// Pending file opens from CLI arguments (processed after TUI starts)
    /// This allows CLI files to go through the same code path as interactive file opens,
    /// ensuring consistent error handling (e.g., encoding confirmation prompts).
    // `pending_file_opens` moved onto `Window`.

    /// When true, apply hot exit recovery after the next batch of pending file opens
    // `pending_hot_exit_recovery` moved onto `Window`.

    /// Tracks buffers opened with --wait: maps buffer_id → (wait_id, has_popup)
    // `wait_tracking` moved onto `Window`.
    /// Wait IDs that have completed (buffer closed or popup dismissed)
    // `completed_waits` moved onto `Window`.

    /// Stdin streaming state (if reading from stdin)
    stdin_stream: stdin_stream::StdinStream,

    /// Incremental line scan state (for non-blocking progress during Go to Line)
    // `line_scan` moved onto `Window`.

    /// Incremental search scan state (for non-blocking search on large files)
    // `search_scan` moved onto `Window`.

    /// Viewport top_byte when search overlays were last refreshed.
    /// Used to detect viewport scrolling so overlays can be updated.
    // `search_overlay_top_byte` moved onto `Window`.

    /// Frame-buffer animation layer. Applied at the end of `render`; the
    /// main loop consults `is_active`/`next_deadline` to keep re-rendering
    /// while animations are running.
    // `animations` moved onto `Window`.

    /// Hardware-cursor screen position from the previous render pass, paired
    /// with the active split that owned the cursor at that time. Used to
    /// detect "jumps" (search, goto-line, click, goto-definition, focus
    /// change between splits, tab/buffer switch, etc.) and animate the
    /// cursor moving from its old screen position to its new one. Cross-
    /// pane jumps animate unconditionally; same-pane jumps animate when
    /// the cursor moved more than two rows or at least ten columns.
    pub(crate) previous_cursor_screen_pos: Option<((u16, u16), LeafId)>,
    /// Where the last frame's caret is when the frame drew it into its own
    /// cells and showed no hardware cursor (several cursors — see
    /// `char_style::CursorPaint`). The frontend parks the hidden hardware
    /// cursor here after drawing ([`Editor::hidden_caret`]), so input methods
    /// and screen readers that follow it still find the caret.
    pub(crate) hidden_caret: Option<(u16, u16)>,
    /// ID of the most recent cursor-jump animation, kept so successive jumps
    /// cancel the prior one instead of stacking trail effects.
    pub(crate) cursor_jump_animation: Option<crate::view::animation::AnimationId>,

    /// A wheel gesture still playing out, one line at a time. See
    /// [`PendingWheelScroll`].
    pub(crate) pending_wheel_scroll: Option<crate::app::mouse_input::PendingWheelScroll>,

    /// A drag resting past the edge of the list it was lifted from. See
    /// [`crate::app::mouse_input::DragAutoscroll`].
    pub(crate) drag_autoscroll: Option<crate::app::mouse_input::DragAutoscroll>,

    /// Deferred plugin animations targeting a virtual buffer whose
    /// on-screen Rect wasn't in the cached split layout at command
    /// dispatch time. Drained at the top of each render pass once
    /// `split_areas` has been recomputed, so the animation starts on
    /// the very first frame the buffer actually occupies screen space.
    pub(crate) pending_vb_animations: Vec<(u64, BufferId, fresh_core::api::PluginAnimationKind)>,

    /// Plugin widget panels mounted via `MountWidgetPanel`.
    ///
    /// One entry per active panel. The registry holds the most recent
    /// `WidgetSpec` per panel so future updates can reconcile against
    /// it and so a theme change can re-render every panel without
    /// the originating plugin needing to re-emit. See
    /// `docs/internal/plugin-widget-library-design.md`.
    pub(crate) widget_registry: crate::widgets::WidgetRegistry,
    /// How deep the focus↔caret sync currently is.
    ///
    /// A `focusFollowsCursor` panel makes `set_panel_focus_and_notify`
    /// re-entrant on purpose and exactly once: focusing a widget seats
    /// the caret on it, and seating the caret re-resolves focus from
    /// where it landed. The second resolve finds them agreeing and
    /// stops. This counts the nesting so that "exactly once" is a
    /// `debug_assert!` rather than a paragraph of prose — see
    /// `PanelHost::set_panel_focus_and_notify`.
    pub(crate) seat_focus_depth: u8,

    /// Currently-mounted floating widget panel, if any.
    ///
    /// At most one floating widget panel is shown at a time — the
    /// overlay is modal-ish (input is routed to it) and stacking
    /// floaters would obscure each other without a usable focus
    /// model. Mounting a second one replaces the first.
    ///
    /// This is the **centered modal** slot (`PanelSlot::Floating`): the
    /// orchestrator picker, the new-session form, and other plugin
    /// modals. The persistent left dock lives in a separate slot
    /// (`dock`) so the two can coexist (a modal opens *over* the editor
    /// while the dock stays visible). Routing is by `PanelSlot`.
    pub(crate) floating_widget_panel: Option<FloatingWidgetState>,
    /// A focused dock whose keyboard a layer above it has covered, and whose
    /// plugin was told so with a `blur` — so that the tree's focus coming
    /// back is answered with the matching `focus` exactly once. See
    /// `Editor::panel_keyboard_changed`.
    pub(crate) dock_covered: bool,
    /// The dock gave up the keyboard to pass a key on (Ctrl+P typed in it),
    /// and that key's command may still hand it back: true until the next key
    /// handled with no prompt open, when the command is over and the dock is
    /// told with a plain `blur` (#3136). See `blur_floating_panel_passing_key`.
    pub(crate) dock_passed_key_pending: bool,

    /// The editor-global left **dock** panel (`PanelSlot::Dock`), if
    /// shown. Independent of `floating_widget_panel` so the dock persists
    /// while a centered modal is open. Always rendered as a `LeftDock`.
    pub(crate) dock: Option<FloatingWidgetState>,

    /// The dock's column is held open for a panel that has not arrived yet.
    /// The plugin mounts the dock from `ready`, after every plugin has
    /// loaded; without this the first frames paint a full-width editor and
    /// the dock shoves it aside. Decided at construction
    /// (`Editor::apply_startup_dock_chrome`); cleared by the mount, or by
    /// `ready`'s `HookCompleted` sentinel when nothing mounted. Read through
    /// [`Editor::dock_slot_reserved`], never bare.
    pub(crate) dock_reserved: bool,

    /// The dock's explicit width, as a percent of the frame (a drag, or a
    /// plugin's `dock_width` op); `None` while it follows
    /// [`Self::dock_width_rule`]. A share rather than columns, like the file
    /// explorer's width, so the dock narrows with the terminal instead of
    /// keeping a wide window's columns on a narrow one. Once set it sticks
    /// across launches (`chrome.json`, see `app::chrome::dock`) until the next
    /// drag. Set through [`Self::set_dock_width_cols`].
    pub(crate) dock_width_percent: Option<u8>,
    /// How wide the dock opens with no explicit width: the rule the plugin's
    /// manifest declared, or the default. Read on every frame, which is what
    /// makes the dock responsive.
    pub(crate) dock_width_rule: crate::view::shell::frame::DockWidthRule,
    /// True while the user is dragging the dock's right border to resize.
    pub(crate) dock_resizing: bool,
    /// The sidebar's sections, top to bottom; section 0 is the explorer.
    /// Editor-global for the same reason the dock is — see `app::sidebar`.
    pub(crate) sidebar_sections: Vec<sidebar::SidebarSection>,
    /// Sections whose scope does not match the active window and buffer,
    /// kept off screen until it does again (`reconcile_sidebar_scopes`).
    pub(crate) parked_sidebar_sections: Vec<sidebar::SidebarSection>,
    /// Frames left before restored placeholders no plugin claimed are
    /// dropped; `None` when nothing is pending.
    pub(crate) sidebar_placeholder_expiry: Option<u8>,
    /// The `(rows, collapsed)` an expired placeholder had, by identity, so a
    /// later mount lands where the user left it.
    pub(crate) sidebar_layout_hints: HashMap<crate::widgets::PanelKey, (u16, bool)>,
    /// The divider drag in progress, if a section header holds the pointer.
    pub(crate) sidebar_drag: Option<sidebar::SidebarDrag>,
    /// A markdown document's press, while it is held: which panel and widget
    /// the run's captured moves extend a selection in. Not a pointer grab —
    /// routing is the tree's capture; this only says a press is live, which
    /// a `Move` event cannot say for itself.
    pub(crate) prose_drag: Option<(crate::widgets::PanelKey, String)>,
    /// A draggable tree row held by the pointer, from its press to its
    /// release. See [`panel_drag::WidgetDrag`].
    pub(crate) widget_drag: Option<panel_drag::WidgetDrag>,
    /// The explorer row the pointer is holding, if any.
    pub(crate) explorer_drag: Option<shell_host::ExplorerDrag>,
    /// The move a drop in the explorer asked for, while its preview plays
    /// and then while its confirmation is open. See
    /// [`file_explorer::ExplorerMovePreview`].
    pub(crate) explorer_move_preview: Option<file_explorer::ExplorerMovePreview>,
    /// The moves plugin trees are previewing (`WidgetMutation::PreviewTreeMove`),
    /// at most one per tree.
    pub(crate) tree_move_previews: Vec<crate::app::tree_move_preview::TreeMovePreview>,
    /// A card dragged across a `Board` widget, and the gaps still sliding
    /// after it. See [`board_motion`].
    pub(crate) board_motion: Option<crate::app::board_motion::BoardMotion>,
    /// Each mounted panel's memoised tree projections, kept across frames so
    /// the description of an unchanged tree is not an O(nodes) walk. Keyed
    /// the way `prose_reveal` is, and dropped with the panel.
    pub(crate) tree_projections: std::cell::RefCell<
        HashMap<crate::widgets::PanelKey, std::rc::Rc<crate::view::shell::widgets::Projections>>,
    >,
    /// One reveal anchor per mounted panel — see `panel::Interior::reveal`.
    /// Kept here rather than on the panel's registry state because an
    /// `Anchor` is the tree's and the registry cannot see the tree.
    pub(crate) prose_reveal: std::cell::RefCell<
        HashMap<crate::widgets::PanelKey, std::rc::Rc<fresh_ui::behavior::anchor::Anchor>>,
    >,
}

/// Sentinel `BufferId` registered with the widget registry for the
/// floating panel — never appears in the editor's buffer table, so
/// `set_virtual_buffer_content` against it would fail. The mount /
/// rerender paths special-case this id and paint into the overlay
/// rect instead.
pub(crate) const FLOATING_PANEL_BUFFER_ID: BufferId = BufferId(usize::MAX);

/// Sentinel `BufferId` for the editor-global **dock** panel — distinct
/// from `FLOATING_PANEL_BUFFER_ID` so the dock and a centered modal can
/// both live in the widget registry (and be hit-tested) at the same
/// time. See `Editor::dock` and `PanelSlot`.
pub(crate) const DOCK_PANEL_BUFFER_ID: BufferId = BufferId(usize::MAX - 1);

/// Sentinel `BufferId` of sidebar section 0's panel slot; section `i`'s is
/// `SIDEBAR_PANEL_BUFFER_BASE - i`, so every section has its own, below the
/// two above and above anything a real buffer could be allocated. See
/// `PanelSlot::Sidebar`.
pub(crate) const SIDEBAR_PANEL_BUFFER_BASE: BufferId = BufferId(usize::MAX - 2);
/// How many sidebar sections the sentinel range spans.
#[cfg_attr(not(feature = "plugins"), allow(dead_code))]
pub(crate) const SIDEBAR_PANEL_BUFFER_SPAN: usize = 256;
/// The buffer id the overlay prompt's toolbar panel is registered against.
/// No buffer has it: the toolbar is described in the prompt card's header
/// band and never had a text projection to write anywhere. Below the sidebar
/// sections' span, so it never names a section's buffer.
#[cfg_attr(not(feature = "plugins"), allow(dead_code))]
pub(crate) const PROMPT_TOOLBAR_BUFFER_ID: BufferId =
    BufferId(SIDEBAR_PANEL_BUFFER_BASE.0 - SIDEBAR_PANEL_BUFFER_SPAN - 1);

/// Selects which of the two coexisting widget-panel slots an operation
/// targets: the centered modal overlay (`Floating`, the picker /
/// new-session form / plugin modals) or the persistent editor-global
/// left `Dock`. They occupy disjoint screen regions and render together.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PanelSlot {
    Floating,
    Dock,
    /// A section of the sidebar column, by section index (section 0 is the
    /// explorer, so a panel's index is at least 1). See `app::sidebar`.
    Sidebar(usize),
}

impl PanelSlot {
    pub(crate) fn buffer_id(self) -> BufferId {
        match self {
            PanelSlot::Floating => FLOATING_PANEL_BUFFER_ID,
            PanelSlot::Dock => DOCK_PANEL_BUFFER_ID,
            PanelSlot::Sidebar(i) => BufferId(SIDEBAR_PANEL_BUFFER_BASE.0 - i),
        }
    }
}

/// A widget panel rendered as a centered floating overlay rather
/// than into a virtual buffer. The panel still lives in the shared
/// `widget_registry` (so the existing reconcile / widget-command /
/// mutate paths apply), but its rendered entries are painted into
/// the overlay rect at draw time instead of being written into a
/// virtual buffer.
/// Where a floating widget panel is anchored on screen.
//
// The variants are only *constructed* by the plugin-gated floating-panel
// handlers, but they are matched throughout the shared widget runtime and
// render/input code, so the enum itself stays un-gated. Suppress the
// "never constructed" lint in plugin-less builds.
#[cfg_attr(not(feature = "plugins"), allow(dead_code))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PanelPlacement {
    /// Centered modal overlay sized by `width_pct`/`height_pct`
    /// (the historical default; dims the background, captures keys).
    Centered,
    /// Full-height column pinned to the left of the entire editor
    /// chrome (left of the menu bar, splits, and status bar). The
    /// chrome is laid out in the remaining width; no background
    /// dimming. Non-modal — see `FloatingWidgetState::focused`.
    /// The column's width is the editor's (`Editor::dock_width`), not the
    /// panel's.
    LeftDock,
    /// Content-sized popup anchored near a screen cell — a right-click
    /// context menu. Drawn at `(x, y)` (clamped to stay fully on
    /// screen), sized to its rendered content, with **no** background
    /// dimming, so it reads as an unobtrusive popup rather than a modal.
    /// Still input-modal via the `FloatingModal` layer: keys route to it
    /// and a click outside dismisses it.
    Anchored { x: u16, y: u16 },
    /// A section of the sidebar column under the file explorer, `rows`
    /// body rows tall as the plugin requested it — the user's drag
    /// overrides that (`sidebar::SidebarSection::dragged`). Non-modal like
    /// the dock; see `app::sidebar`.
    SidebarSection { rows: u16 },
}

#[derive(Debug, Clone)]
pub(crate) struct FloatingWidgetState {
    /// Composite (plugin, id) identity of the mounted panel.
    pub panel_key: crate::widgets::PanelKey,
    pub width_pct: u8,
    pub height_pct: u8,
    /// On-screen anchor. Defaults to `Centered` on mount; a plugin
    /// re-anchors to a dock via `FloatingPanelControl{op:"dock"}`.
    pub placement: PanelPlacement,
    /// Whether keys route to this panel. Always true for `Centered`
    /// (modal). For `LeftDock` a plugin toggles this via
    /// `FloatingPanelControl{op:"focus"|"blur"}` so the editor
    /// underneath stays keyboard-usable while the dock is visible.
    pub focused: bool,
    /// The plugin mode whose bindings this panel's keys resolve against
    /// first — the panel's own keymap (`view::shell::panel::Keymap`),
    /// declared at mount. `None`: no keymap — the panel's own defaults only,
    /// never the window's editor mode.
    pub mode: Option<String>,
    /// The text projection's rows for this panel, refreshed on every spec /
    /// command / mutate.
    ///
    // **The rows, `focus_cursor` and `embeds` are gone from here.**
    //
    // The rows were the text projection's, painted into the overlay rect at
    // draw time and hit-tested against, then read only as strings to size a
    // box the tree could not measure; the tree describes every mounted
    // panel now and measures its own box. The other two were write-only.
    //
    // The first was the hardware-cursor target for a focused field, the second
    // the rectangles a `WindowEmbed` reserved so the panel painter could walk
    // them and invoke the per-window paint scoped to each. Both existed for
    // that painter, and it is deleted: a caret is a marker node whose cell
    // layout reports, and an embed is a `Host` leaf handed its own rectangle.
    //
    // The runtime still *computes* both — `apply_widget_focus_cursor` uses its
    // focus cursor to move a pane-mounted panel's buffer cursor, which is
    // contract a plugin reads through `cursor_moved` — so what went is the
    // storage on this struct, not the value.
    /// Rows produced by `WidgetSpec::Overlay` children. Painted
    // **The overlay rows, the box arena and the scrollbar state are gone from
    // here, and they went with the last thing that read them (S7).** The rows
    // and the arena were the panel's *second* layout — where each row's text
    // ended up and which box covered which cell — kept so a screen cell could
    // be turned back into a widget. The tree answers that now: a described
    // panel's widgets are nodes with their own rectangles, and the probe that
    // scanned these was unreachable on every path (its chain is in
    // `view::shell::msg::UiFact::DockFocus`). The scrollbar tracks and the
    // press/drag state went the same way one step earlier: the interior
    // painter that recorded a track was deleted in 2.4, so nothing could arm
    // a drag, and a described list's bar is its viewport's.
    //
    /// Whether the pointer is over the dock's column.
    ///
    /// **The tree says so** (`UiFact::DockHover`), because the column is a
    /// node and a node knows when the pointer crosses its edge. What this
    /// replaced was a list of screen-space rectangles the painter's scrollbar
    /// pass recorded every draw, which a mouse arm then tested every motion
    /// event against — so the reveal worked only while there was a painter to
    /// record them, and stopped when the dock's interior became a
    /// description.
    pub scrollbar_zone_hovered: bool,
    /// Deadline until which the dock's overlay scrollbar is "flashed"
    /// visible after a keyboard selection move (Up/Down/Page in the dock
    /// tree), so keyboard users get the same scroll-position feedback the
    /// pointer's hover reveal gives. Read against the editor's
    /// `time_source` at draw time; cleared (with a repaint) by
    /// `check_dock_scrollbar_flash_expiry` on the editor tick once it
    /// passes. `None` when no flash is pending. Only the dock sets this —
    /// other panels keep their scrollbars always visible.
    pub scrollbar_flash_until: Option<std::time::Instant>,
    /// When true, a `Centered` panel renders over the *entire* frame
    /// (covering the dimmed left dock) instead of being confined to the
    /// chrome area beside the dock. Set via `FloatingPanelControl{op:
    /// "fullscreen"}`. Lets the orchestrator's global modals (the control
    /// room, the New-Session form) take the full screen over their own
    /// dock, while other plugins' floating panels keep the default
    /// coexist-beside-the-dock layout. Ignored for `LeftDock`.
    pub fullscreen: bool,
    /// When true, a `Centered` panel is `height_pct` of its bounds tall
    /// instead of as tall as its rows. Set via `FloatingPanelControl{op:
    /// "fill"}`. A box that hugs its rows gives an auto-sized list or tree
    /// (`visibleRows` omitted, `Sizing::Flex(1)`) no leftover height, so it
    /// draws nothing; a box with a height has height to fill. Ignored for
    /// every other placement.
    pub fill: bool,
    /// When true, a `Centered` panel is drawn without its ring: no border,
    /// no title, no `[×]` — the content area is the whole box. Set via
    /// `FloatingPanelControl{op: "frameless"}`. For a full-screen surface
    /// that is a view of its own rather than a dialog over the editor (the
    /// Workboard), where a frame around the whole screen is a border with
    /// nothing outside it to part from. Esc still closes it. Ignored for
    /// every other placement.
    pub frameless: bool,
    /// When true, every focusable control of this panel reserves a
    /// two-column gutter for the
    /// `▸ ` focus marker so focus is legible from a plain capture and
    /// the layout stays constant as focus moves. Opt-in at mount
    /// (`MountFloatingWidget.focus_marker`); the Orchestrator New
    /// Session form uses it.
    pub focus_marker: bool,
    /// How this panel's form controls align their labels in the shared
    /// `label_width` column. Opt-in at mount
    /// (`MountFloatingWidget.label_align`); `Left` renders as before.
    pub label_align: fresh_core::api::LabelAlign,
    /// Native modal-frame chrome: when `Some`, a `Centered` panel draws
    /// a **title bar** into its top border (left-aligned title text,
    /// styled like the frame). The content `WidgetSpec` is unchanged and
    /// still renders in the interior below. This is the declarative
    /// dialog's *shell* — plugins no longer fake a title with a
    /// `labeledSection` border inside the spec. Ignored for the dock and
    /// anchored placements. Opt-in at mount (`MountFloatingWidget.title`);
    /// `None` keeps the historical untitled frame.
    pub title: Option<String>,
    /// Native modal-frame chrome: when `true`, a `Centered` panel draws a
    /// `[×]` **close button** at the top-right of its border. Clicking it
    /// dismisses the panel exactly like Esc / Cancel (fires the panel's
    /// `cancel` `widget_event` via the same path as
    /// `dismiss_floating_panel_with_cancel`). Opt-in at mount
    /// (`MountFloatingWidget.closable`); `false` draws no button.
    pub closable: bool,
    /// Widget key the pointer is currently over, tracked from mouse-move
    /// events against this panel's hit areas. Empty for "nothing hovered".
    ///
    /// Feeds the description's `Ctx::hovered_key` on the next frame, where
    /// widgets carrying a `hover_style` compare it against their own key. Only a
    /// crossing between widgets changes it, so motion inside one control
    /// costs nothing.
    pub hovered_widget_key: String,
    /// Per-row identity of the pointer's target inside a `List` / `Tree`,
    /// taken from the hovered hit's `key` payload. Empty when the pointer
    /// is over nothing, or over a widget whose hits carry no row key.
    ///
    /// `hovered_widget_key` alone can't light a single row: every row of a
    /// tree shares the *tree's* spec key, so it names the list, not the
    /// line under the pointer. This feeds the description's
    /// `Ctx::hovered_item_key`, compared against each row's item key.
    pub hovered_item_key: String,
    /// The open dropdown pop-over's hovered option, as a decimal index, or
    /// empty. Separate from `hovered_item_key` because a pop-over's rows are
    /// not panel rows: `update_widget_hover` probes the runtime's entries and
    /// never sees them, so this is reported by the tree instead.
    pub hovered_popup_row: String,
    // The open `Dropdown`'s rendered option list was here — rows, an anchor
    // and per-row click payloads, refreshed on every render beside `entries`.
    // The described pop-over is built by `view::shell::widgets`'s `Dropdown`
    // arm from `dropdown::popup_of`, and the painter that drew this one is
    // deleted, so the rows and the anchor had no reader left. The one thing
    // still asked of it was *which* dropdown is open, for
    // `UiFact::WidgetPopupDismiss`, and that is identity rather than
    // geometry: `dropdown::open_key` walks the spec for it.
    //
    // The pop-over's screen rectangles were here — one per option row plus
    // the box's own — so a click that escaped the modal's border could still
    // be routed to `dropdown_select`. The described pop-over is a `layer()`
    // whose rows answer their own presses, the hit path already resolves it
    // top-down, and the painter that recorded these rectangles is deleted, so
    // both were empty on every path (S7). The key above survives them: it is
    // identity, not geometry.
}

/// How long the dock's overlay scrollbar stays visible after a keyboard
/// selection move before it fades back to hover-only (see
/// `FloatingWidgetState::scrollbar_flash_until`).
pub(crate) const DOCK_SCROLLBAR_FLASH: std::time::Duration = std::time::Duration::from_secs(3);

/// A file that should be opened after the TUI starts
#[derive(Debug, Clone)]
pub struct PendingFileOpen {
    /// Path to the file
    pub path: PathBuf,
    /// Line number to navigate to (1-indexed, optional)
    pub line: Option<usize>,
    /// Column number to navigate to (1-indexed, optional)
    pub column: Option<usize>,
    /// End line for range selection (1-indexed, optional)
    pub end_line: Option<usize>,
    /// End column for range selection (1-indexed, optional)
    pub end_column: Option<usize>,
    /// Hover popup message to show after opening (optional)
    pub message: Option<String>,
    /// Wait ID for --wait tracking (if the CLI is blocking until done)
    pub wait_id: Option<u64>,
}

impl Editor {
    /// Load an ANSI background image from a user-provided path
    fn load_ansi_background(&mut self, input: &str) -> AnyhowResult<()> {
        let trimmed = input.trim();

        if trimmed.is_empty() {
            self.ansi_background = None;
            self.ansi_background_path = None;
            self.set_status_message(t!("status.background_cleared").to_string());
            return Ok(());
        }

        let input_path = Path::new(trimmed);
        let resolved = if input_path.is_absolute() {
            input_path.to_path_buf()
        } else {
            self.working_dir().join(input_path)
        };

        let canonical = resolved.canonical().unwrap_or_else(|_| resolved.clone());

        let parsed = crate::primitives::ansi_background::AnsiBackground::from_file(&canonical)?;

        self.ansi_background = Some(parsed);
        self.ansi_background_path = Some(canonical.clone());
        self.set_status_message(
            t!(
                "view.background_set",
                path = canonical.display().to_string()
            )
            .to_string(),
        );

        Ok(())
    }

    /// Total number of open buffers across the workspace. Test
    /// support for `EditorTestApi::buffer_count` (Phase 7 of the
    /// scenario migration).
    #[doc(hidden)]
    pub fn buffer_count_for_tests(&self) -> usize {
        self.windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .len()
    }

    /// Buffer IDs in stable order (sorted by inner value). Used by
    /// `EditorTestApi::buffer_paths` so workspace assertions don't
    /// depend on `HashMap` iteration order.
    #[doc(hidden)]
    pub fn all_buffer_ids_for_tests(&self) -> Vec<BufferId> {
        let mut ids: Vec<BufferId> = self
            .windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .ids();
        ids.sort_by_key(|id| id.0);
        ids
    }

    /// Counters for work that must not scale with buffer content. See
    /// [`PerfCounters`].
    pub fn perf_counters(&self) -> PerfCounters {
        self.perf_counters
    }

    /// Get the currently active buffer state
    pub fn active_state(&self) -> &EditorState {
        self.windows
            .get(&self.active_window)
            .map(|w| &w.buffers)
            .expect("active window present")
            .get(&self.active_buffer())
            .unwrap()
    }

    /// Get the currently active buffer state (mutable)
    pub fn active_state_mut(&mut self) -> &mut EditorState {
        let __buffer_id = self.active_buffer();
        self.windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&__buffer_id)
            .unwrap()
    }

    /// Get the cursors for the active buffer in the active split.
    /// Uses `effective_active_split` so focused buffer-group panels return
    /// their own cursors (not the outer split's stale ones).
    pub fn active_cursors(&self) -> &Cursors {
        self.active_window().active_cursors()
    }

    /// Get the cursors for the active buffer in the active split (mutable)
    pub fn active_cursors_mut(&mut self) -> &mut Cursors {
        self.active_window_mut().active_cursors_mut()
    }

    /// Set completion items for type-to-filter (for testing).
    ///
    /// The items come from no server, so nothing can be resolved against
    /// one: a `completionItem/resolve` needs the server that minted the
    /// item's opaque `data`.
    pub fn set_completion_items(&mut self, items: Vec<lsp_types::CompletionItem>) {
        let response = self.active_window().completion_responses;
        self.active_window_mut().completion_responses += 1;
        self.active_window_mut().completion_items = Some(
            items
                .into_iter()
                .enumerate()
                .map(|(ordinal, item)| {
                    crate::app::window::LspCompletionCandidate::unattributed(
                        format!("lsp:{response}:{ordinal}"),
                        item,
                    )
                })
                .collect(),
        );
    }

    /// Get the display name for a buffer (filename or virtual buffer name)
    pub fn get_buffer_display_name(&self, buffer_id: BufferId) -> String {
        // Check composite buffers first
        if let Some(composite) = self.active_window().composite_buffers.get(&buffer_id) {
            return composite.name.clone();
        }

        self.active_window()
            .buffer_metadata
            .get(&buffer_id)
            .map(|m| m.display_name.clone())
            .or_else(|| {
                self.windows
                    .get(&self.active_window)
                    .map(|w| &w.buffers)
                    .expect("active window present")
                    .get(&buffer_id)
                    .and_then(|state| {
                        state
                            .buffer
                            .file_path()
                            .and_then(|p| p.file_name())
                            .and_then(|n| n.to_str())
                            .map(|s| s.to_string())
                    })
            })
            .unwrap_or_else(|| "[No Name]".to_string())
    }

    /// Get the event log for the active buffer
    pub fn active_event_log(&self) -> &EventLog {
        self.active_window()
            .event_logs
            .get(&self.active_buffer())
            .unwrap()
    }

    /// Get the event log for the active buffer (mutable)
    pub fn active_event_log_mut(&mut self) -> &mut EventLog {
        let buffer_id = self.active_buffer();
        self.active_window_mut()
            .event_logs
            .get_mut(&buffer_id)
            .unwrap()
    }

    /// Register a status-bar token contributed by a plugin.
    /// Token key is "plugin_name:token_name".
    /// Returns Err if token already registered or inputs are invalid.
    pub fn register_status_bar_element(
        &self,
        plugin_name: &str,
        token_name: &str,
        title: &str,
    ) -> Result<(), String> {
        register_status_token(
            &mut self.status_bar_token_registry.lock().unwrap(),
            plugin_name,
            token_name,
            title,
        )
    }

    /// Set the value for a status-bar token on a specific buffer.
    /// Key format: "plugin_name:token_name". The buffer is located across
    /// every window — buffers are uniquely owned, so at most one window
    /// matches.
    pub fn set_status_bar_value(
        &mut self,
        buffer_id: BufferId,
        key: &str,
        value: String,
    ) -> Result<(), String> {
        for window in self.windows.values_mut() {
            if window.buffers.contains_key(&buffer_id) {
                window
                    .status_bar_values
                    .entry(buffer_id)
                    .or_default()
                    .insert(key.to_string(), value);
                return Ok(());
            }
        }
        Err(format!("Buffer {:?} not found", buffer_id))
    }

    /// Get all registered status bar tokens for Settings UI.
    /// Returns Vec of (token_key_with_braces, title).
    pub fn get_status_bar_elements(&self) -> Vec<(String, String)> {
        self.status_bar_token_registry
            .lock()
            .unwrap()
            .iter()
            .map(|(k, title)| (format!("{{{}}}", k), title.clone()))
            .collect()
    }

    /// Snapshot of token values for a specific buffer (render path).
    pub fn get_status_bar_element_values(&self, buffer_id: BufferId) -> HashMap<String, String> {
        for window in self.windows.values() {
            if let Some(values) = window.status_bar_values.get(&buffer_id) {
                return values.clone();
            }
        }
        HashMap::new()
    }

    /// Current value of a single status-bar token for the given buffer, if any.
    /// Used by the plugin command dispatcher to detect no-op `SetStatusBarValue`
    /// commands (i.e. plugins re-publishing an unchanged value on every render).
    pub fn current_status_bar_value(&self, buffer_id: BufferId, key: &str) -> Option<&str> {
        for window in self.windows.values() {
            if let Some(values) = window.status_bar_values.get(&buffer_id) {
                if let Some(v) = values.get(key) {
                    return Some(v.as_str());
                }
                return None;
            }
        }
        None
    }

    /// Set (or, with an empty value, remove) a value published for web skins
    /// (`PluginCommand::SetSkinValue`), sent to web clients as `skinValues`.
    pub(crate) fn set_skin_value(&mut self, key: String, value: String) {
        if value.is_empty() {
            self.skin_values.remove(&key);
        } else {
            self.skin_values.insert(key, value);
        }
    }

    /// The values plugins published for web skins, by "plugin:name".
    pub fn skin_values(&self) -> &std::collections::BTreeMap<String, String> {
        &self.skin_values
    }

    /// Remove every registry entry and per-buffer value belonging to a plugin.
    /// Called when a plugin is unloaded.
    fn remove_plugin_status_bar_elements(&mut self, plugin_name: &str) {
        let prefix = format!("{}:", plugin_name);
        self.skin_values.retain(|k, _| !k.starts_with(&prefix));
        self.status_bar_token_registry
            .lock()
            .unwrap()
            .retain(|k, _| !k.starts_with(&prefix));
        for window in self.windows.values_mut() {
            for values in window.status_bar_values.values_mut() {
                values.retain(|k, _| !k.starts_with(&prefix));
            }
        }
    }
}

impl crate::app::window::Window {
    /// The viewport of the buffer the user is on (`focused_view`) — a
    /// shown group's focused panel, never the buffer behind the group.
    pub fn active_viewport(&self) -> &crate::view::viewport::Viewport {
        &self.focused_view().viewport
    }

    /// The same, mutably.
    pub fn active_viewport_mut(&mut self) -> &mut crate::view::viewport::Viewport {
        &mut self.focused_view_mut().viewport
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::KeyModifiers;
    use lsp_types::{Position, Range as LspRange, TextDocumentContentChangeEvent};
    use tempfile::TempDir;

    /// Create a test DirectoryContext with temp directories
    fn test_dir_context() -> (DirectoryContext, TempDir) {
        let temp_dir = TempDir::new().unwrap();
        let dir_context = DirectoryContext::for_testing(temp_dir.path());
        (dir_context, temp_dir)
    }

    /// Create a test filesystem
    fn test_filesystem() -> Arc<dyn FileSystem + Send + Sync> {
        Arc::new(crate::model::filesystem::StdFileSystem)
    }

    #[test]
    fn test_editor_new() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        assert_eq!(editor.buffers().len(), 1);
        assert!(!editor.should_quit());
    }

    fn default_test_editor() -> Editor {
        let (dir_context, temp) = test_dir_context();
        // Keep the temp dir alive for the editor's lifetime.
        std::mem::forget(temp);
        Editor::new(
            Config::default(),
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap()
    }

    fn test_panel(placement: PanelPlacement, focused: bool) -> FloatingWidgetState {
        FloatingWidgetState {
            panel_key: crate::widgets::PanelKey::new("test-plugin", 1),
            width_pct: 50,
            height_pct: 50,
            placement,
            focused,
            mode: None,
            scrollbar_zone_hovered: false,
            scrollbar_flash_until: None,
            fullscreen: false,
            fill: false,
            frameless: false,
            focus_marker: false,
            label_align: Default::default(),
            title: None,
            closable: false,
            hovered_widget_key: String::new(),
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
        }
    }

    /// A frame, drawn: the same `render` a terminal's frame runs, into a
    /// test backend.
    fn draw_frame(editor: &mut Editor) {
        let backend = ratatui::backend::TestBackend::new(80, 24);
        let mut terminal = ratatui::Terminal::new(backend).expect("terminal");
        terminal.draw(|frame| editor.render(frame)).expect("draw");
    }

    /// **The provenance gate.** Every cell a frame shows is the fold's, from
    /// a described item, or the pane painter's inside a host leaf; no
    /// painter writes outside one. Over a plain frame, a split one, and one
    /// with a prompt and its list up.
    #[test]
    fn no_painter_written_cell_lies_outside_a_host_leaf() {
        use crate::input::keybindings::Action;
        let mut editor = default_test_editor();
        for c in "fn main() {}".chars() {
            editor.handle_action(Action::InsertChar(c)).unwrap();
        }
        editor.handle_action(Action::InsertNewline).unwrap();
        for c in "let x = 1;".chars() {
            editor.handle_action(Action::InsertChar(c)).unwrap();
        }
        draw_frame(&mut editor);
        let p = editor.cells_provenance();
        assert!(p.fold > 0, "the chrome is the fold's: {p:?}");
        assert!(
            p.painter_in_hosts > 0,
            "the pane's text is the painter's: {p:?}"
        );
        assert!(
            p.painter_outside_hosts.is_empty(),
            "a painter wrote outside every host: {:?}",
            p.painter_outside_hosts
        );

        editor.handle_action(Action::SplitVertical).unwrap();
        draw_frame(&mut editor);
        let p = editor.cells_provenance();
        assert!(p.painter_in_hosts > 0);
        assert!(
            p.painter_outside_hosts.is_empty(),
            "{:?}",
            p.painter_outside_hosts
        );

        editor.handle_action(Action::CommandPalette).unwrap();
        draw_frame(&mut editor);
        let p = editor.cells_provenance();
        assert!(p.fold > 0);
        assert!(
            p.painter_outside_hosts.is_empty(),
            "{:?}",
            p.painter_outside_hosts
        );
    }

    /// One frame of the shell's tree, without a terminal — the same call
    /// `render` makes, so the context read below reads a real tree.
    fn frame_the_shell(editor: &mut Editor) {
        use ratatui::layout::Rect;
        let rect = Rect::new(0, 0, 80, 24);
        let split = editor.compute_dock_split(rect);
        let shell = editor.shell_frame(split);
        editor.lay_out_shell_tree(shell, fresh_ui::Size::new(80, 24));
    }

    /// The PTY gate, as the tree derives it: a live terminal's leaf takes
    /// raw input while the keyboard is its own (`Ui::raw_input`).
    fn pty_open(editor: &Editor) -> bool {
        editor.shell_ui.as_ref().is_some_and(|ui| ui.raw_input())
    }

    /// With nothing layered over the content, the context is the active
    /// window's — before any frame exists, and after one.
    #[test]
    fn a_fresh_editor_resolves_to_its_windows_context() {
        use crate::input::keybindings::KeyContext;

        let mut editor = default_test_editor();
        assert_eq!(editor.get_key_context(), KeyContext::Normal);
        frame_the_shell(&mut editor);
        assert_eq!(editor.get_key_context(), KeyContext::Normal);
        assert!(editor.editor_base_owns_keyboard());
        assert!(!pty_open(&editor), "no terminal takes the keyboard raw");
        editor.active_window_mut().key_context = KeyContext::Terminal;
        frame_the_shell(&mut editor);
        assert!(pty_open(&editor), "the terminal's pane leaf does");
    }

    /// A *focused* dock holds the keyboard (`KeyContext::Dock`), read off
    /// the tree's focus sitting in the dock's keyboard layer; once blurred
    /// the layer is gone and the context falls through to the editor
    /// underneath so the buffer stays usable. The PTY gate follows the same
    /// read.
    #[test]
    fn focused_dock_owns_keyboard_blurred_falls_through() {
        use crate::input::keybindings::KeyContext;

        let mut editor = default_test_editor();
        editor.active_window_mut().key_context = KeyContext::Terminal;
        editor.dock = Some(test_panel(PanelPlacement::LeftDock, true));
        frame_the_shell(&mut editor);
        assert_eq!(editor.get_key_context(), KeyContext::Dock);
        assert!(!pty_open(&editor), "the dock holds the keyboard");
        assert!(!editor.editor_base_owns_keyboard());

        editor.dock.as_mut().unwrap().focused = false;
        frame_the_shell(&mut editor);
        assert_eq!(editor.get_key_context(), KeyContext::Terminal);
        assert!(pty_open(&editor), "blurred, the terminal has it back");
    }

    /// A focused centered modal over a focused dock: the frame declares the
    /// modal's keyboard layer after the dock's, so it is the one holding
    /// focus, and the context is the modal's (`Normal`, so a plugin mode's
    /// bindings resolve), not the dock's.
    #[test]
    fn centered_modal_outranks_dock() {
        use crate::input::keybindings::KeyContext;

        let mut editor = default_test_editor();
        editor.active_window_mut().key_context = KeyContext::Terminal;
        editor.dock = Some(test_panel(PanelPlacement::LeftDock, true));
        editor.floating_widget_panel = Some(test_panel(PanelPlacement::Centered, true));
        frame_the_shell(&mut editor);
        assert_eq!(editor.get_key_context(), KeyContext::Normal);
        assert!(!pty_open(&editor), "the modal holds the keyboard");
    }

    /// F3: hiding the left dock (Toggle Dock → unmount) must request a
    /// full clear+redraw so the freed column is repainted unconditionally,
    /// rather than risking stale glyphs lingering as a left "gutter" until
    /// an unrelated event. The on-screen reflow is covered by the
    /// `dock_close_reflows_buffer_to_full_width` e2e test; this asserts the
    /// redraw *request* the e2e harness can't observe (it drives renders
    /// unconditionally, so it can't see a missing redraw).
    ///
    /// Gated on `plugins`: it drives the unmount through the plugin
    /// command path (`handle_plugin_command`), which only exists when the
    /// plugin runtime is compiled in.
    #[cfg(feature = "plugins")]
    #[test]
    fn unmounting_left_dock_requests_full_redraw() {
        use fresh_core::api::PluginCommand;

        let mut editor = default_test_editor();
        editor.dock = Some(test_panel(PanelPlacement::LeftDock, true));
        // Drop any redraw request left over from construction.
        let _ = editor.take_full_redraw_request();

        editor
            .handle_plugin_command(PluginCommand::UnmountFloatingWidget {
                plugin: "test-plugin".to_string(),
                panel_id: 1,
            })
            .unwrap();

        assert!(editor.dock.is_none(), "dock should be unmounted");
        assert!(
            editor.take_full_redraw_request(),
            "hiding the dock must request a full redraw so the freed \
             column is repainted immediately"
        );
    }

    /// The dock-only gate: closing a *centered* modal overlays the
    /// full-width chrome without carving it, so it must NOT force a
    /// full-screen clear (that would only flicker).
    #[cfg(feature = "plugins")]
    #[test]
    fn unmounting_centered_modal_does_not_request_full_redraw() {
        use fresh_core::api::PluginCommand;

        let mut editor = default_test_editor();
        editor.floating_widget_panel = Some(test_panel(PanelPlacement::Centered, true));
        let _ = editor.take_full_redraw_request();

        editor
            .handle_plugin_command(PluginCommand::UnmountFloatingWidget {
                plugin: "test-plugin".to_string(),
                panel_id: 1,
            })
            .unwrap();

        assert!(
            editor.floating_widget_panel.is_none(),
            "centered modal should be unmounted"
        );
        assert!(
            !editor.take_full_redraw_request(),
            "closing a centered modal must not force a full-screen clear"
        );
    }

    #[test]
    fn test_new_buffer() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        let id = editor.new_buffer();
        assert_eq!(editor.buffers().len(), 2);
        assert_eq!(editor.active_buffer(), id);
    }

    #[test]
    #[ignore]
    fn test_clipboard() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Manually set clipboard (using internal to avoid system clipboard in tests)
        editor.clipboard.set_internal("test".to_string());

        // Paste should work
        editor.paste();

        let content = editor.active_state().buffer.to_string().unwrap();
        assert_eq!(content, "test");
    }

    #[test]
    fn test_action_to_events_insert_char() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        let events = editor
            .active_window_mut()
            .action_to_events(Action::InsertChar('a'));
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::Insert { position, text, .. } => {
                assert_eq!(*position, 0);
                assert_eq!(text, "a");
            }
            _ => panic!("Expected Insert event"),
        }
    }

    #[test]
    fn test_action_to_events_move_right() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert some text first
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "hello".to_string().into(),
            cursor_id,
        });

        let events = editor
            .active_window_mut()
            .action_to_events(Action::MoveRight);
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::MoveCursor {
                new_position,
                new_anchor,
                ..
            } => {
                // Cursor was at 5 (end of "hello"), stays at 5 (can't move beyond end)
                assert_eq!(*new_position, 5);
                assert_eq!(*new_anchor, None); // No selection
            }
            _ => panic!("Expected MoveCursor event"),
        }
    }

    #[test]
    fn test_action_to_events_move_up_down() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert multi-line text
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "line1\nline2\nline3".to_string().into(),
            cursor_id,
        });

        // Move cursor to start of line 2
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 0, // TODO: Get actual old position
            new_position: 6,
            old_anchor: None, // TODO: Get actual old anchor
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        // Test move up
        let events = editor.active_window_mut().action_to_events(Action::MoveUp);
        assert!(events.is_some());
        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::MoveCursor { new_position, .. } => {
                assert_eq!(*new_position, 0); // Should be at start of line 1
            }
            _ => panic!("Expected MoveCursor event"),
        }
    }

    #[test]
    fn test_action_to_events_insert_newline() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        let events = editor
            .active_window_mut()
            .action_to_events(Action::InsertNewline);
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::Insert { text, .. } => {
                assert_eq!(text, "\n");
            }
            _ => panic!("Expected Insert event"),
        }
    }

    #[test]
    fn test_action_to_events_unimplemented() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // These actions should return None (not yet implemented)
        assert!(editor
            .active_window_mut()
            .action_to_events(Action::Save)
            .is_none());
        assert!(editor
            .active_window_mut()
            .action_to_events(Action::Quit)
            .is_none());
        assert!(editor
            .active_window_mut()
            .action_to_events(Action::Undo)
            .is_none());
    }

    #[test]
    fn test_action_to_events_delete_backward() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert some text first
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "hello".to_string().into(),
            cursor_id,
        });

        let events = editor
            .active_window_mut()
            .action_to_events(Action::DeleteBackward);
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::Delete {
                range,
                deleted_text,
                ..
            } => {
                assert_eq!(range.clone(), 4..5); // Delete 'o'
                assert_eq!(deleted_text, "o");
            }
            _ => panic!("Expected Delete event"),
        }
    }

    #[test]
    fn test_action_to_events_delete_forward() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert some text first
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "hello".to_string().into(),
            cursor_id,
        });

        // Move cursor to position 0
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 0, // TODO: Get actual old position
            new_position: 0,
            old_anchor: None, // TODO: Get actual old anchor
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        let events = editor
            .active_window_mut()
            .action_to_events(Action::DeleteForward);
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::Delete {
                range,
                deleted_text,
                ..
            } => {
                assert_eq!(range.clone(), 0..1); // Delete 'h'
                assert_eq!(deleted_text, "h");
            }
            _ => panic!("Expected Delete event"),
        }
    }

    #[test]
    fn test_action_to_events_select_right() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert some text first
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "hello".to_string().into(),
            cursor_id,
        });

        // Move cursor to position 0
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 0, // TODO: Get actual old position
            new_position: 0,
            old_anchor: None, // TODO: Get actual old anchor
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        let events = editor
            .active_window_mut()
            .action_to_events(Action::SelectRight);
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::MoveCursor {
                new_position,
                new_anchor,
                ..
            } => {
                assert_eq!(*new_position, 1); // Moved to position 1
                assert_eq!(*new_anchor, Some(0)); // Anchor at start
            }
            _ => panic!("Expected MoveCursor event"),
        }
    }

    #[test]
    fn test_action_to_events_select_all() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert some text first
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "hello world".to_string().into(),
            cursor_id,
        });

        let events = editor
            .active_window_mut()
            .action_to_events(Action::SelectAll);
        assert!(events.is_some());

        let events = events.unwrap();
        assert_eq!(events.len(), 1);

        match &events[0] {
            Event::MoveCursor {
                new_position,
                new_anchor,
                ..
            } => {
                assert_eq!(*new_position, 11); // At end of buffer
                assert_eq!(*new_anchor, Some(0)); // Anchor at start
            }
            _ => panic!("Expected MoveCursor event"),
        }
    }

    #[test]
    fn test_action_to_events_document_nav() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert multi-line text
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "line1\nline2\nline3".to_string().into(),
            cursor_id,
        });

        // Test MoveDocumentStart
        let events = editor
            .active_window_mut()
            .action_to_events(Action::MoveDocumentStart);
        assert!(events.is_some());
        let events = events.unwrap();
        match &events[0] {
            Event::MoveCursor { new_position, .. } => {
                assert_eq!(*new_position, 0);
            }
            _ => panic!("Expected MoveCursor event"),
        }

        // Test MoveDocumentEnd
        let events = editor
            .active_window_mut()
            .action_to_events(Action::MoveDocumentEnd);
        assert!(events.is_some());
        let events = events.unwrap();
        match &events[0] {
            Event::MoveCursor { new_position, .. } => {
                assert_eq!(*new_position, 17); // End of buffer
            }
            _ => panic!("Expected MoveCursor event"),
        }
    }

    #[test]
    fn test_action_to_events_remove_secondary_cursors() {
        use crate::model::event::CursorId;

        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert some text first to have positions to place cursors
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "hello world test".to_string().into(),
            cursor_id,
        });

        // Add secondary cursors at different positions to avoid normalization merging
        editor.apply_event_to_active_buffer(&Event::AddCursor {
            sticky_column: None,
            cursor_id: CursorId(1),
            position: 5,
            anchor: None,
        });
        editor.apply_event_to_active_buffer(&Event::AddCursor {
            sticky_column: None,
            cursor_id: CursorId(2),
            position: 10,
            anchor: None,
        });

        assert_eq!(editor.active_cursors().count(), 3);

        // Find the first cursor ID (the one that will be kept)
        let first_id = editor
            .active_cursors()
            .iter()
            .map(|(id, _)| id)
            .min_by_key(|id| id.0)
            .expect("Should have at least one cursor");

        // RemoveSecondaryCursors should generate RemoveCursor events
        let events = editor
            .active_window_mut()
            .action_to_events(Action::RemoveSecondaryCursors);
        assert!(events.is_some());

        let events = events.unwrap();
        // Should have RemoveCursor events for the two secondary cursors
        // Plus ClearAnchor events for all cursors (to clear Emacs mark mode)
        let remove_cursor_events: Vec<_> = events
            .iter()
            .filter_map(|e| match e {
                Event::RemoveCursor { cursor_id, .. } => Some(*cursor_id),
                _ => None,
            })
            .collect();

        // Should have 2 RemoveCursor events (one for each secondary cursor)
        assert_eq!(remove_cursor_events.len(), 2);

        for cursor_id in &remove_cursor_events {
            // Should not be the first cursor (the one we're keeping)
            assert_ne!(*cursor_id, first_id);
        }
    }

    #[test]
    fn test_action_to_events_scroll() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Test ScrollUp
        let events = editor
            .active_window_mut()
            .action_to_events(Action::ScrollUp);
        assert!(events.is_some());
        let events = events.unwrap();
        assert_eq!(events.len(), 1);
        match &events[0] {
            Event::Scroll { line_offset } => {
                assert_eq!(*line_offset, -1);
            }
            _ => panic!("Expected Scroll event"),
        }

        // Test ScrollDown
        let events = editor
            .active_window_mut()
            .action_to_events(Action::ScrollDown);
        assert!(events.is_some());
        let events = events.unwrap();
        assert_eq!(events.len(), 1);
        match &events[0] {
            Event::Scroll { line_offset } => {
                assert_eq!(*line_offset, 1);
            }
            _ => panic!("Expected Scroll event"),
        }
    }

    #[test]
    fn test_action_to_events_none() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // None action should return None
        let events = editor.active_window_mut().action_to_events(Action::None);
        assert!(events.is_none());
    }

    #[test]
    fn test_lsp_incremental_insert_generates_correct_range() {
        // Test that insert events generate correct incremental LSP changes
        // with zero-width ranges at the insertion point
        use crate::model::buffer::Buffer;

        let buffer = Buffer::from_str_test("hello\nworld");

        // Insert "NEW" at position 0 (before "hello")
        // Expected LSP range: line 0, char 0 to line 0, char 0 (zero-width)
        let position = 0;
        let (line, character) = buffer.position_to_lsp_position(position);

        assert_eq!(line, 0, "Insertion at start should be line 0");
        assert_eq!(character, 0, "Insertion at start should be char 0");

        // Create the range as we do in notify_lsp_change
        let lsp_pos = Position::new(line as u32, character as u32);
        let lsp_range = LspRange::new(lsp_pos, lsp_pos);

        assert_eq!(lsp_range.start.line, 0);
        assert_eq!(lsp_range.start.character, 0);
        assert_eq!(lsp_range.end.line, 0);
        assert_eq!(lsp_range.end.character, 0);
        assert_eq!(
            lsp_range.start, lsp_range.end,
            "Insert should have zero-width range"
        );

        // Test insertion at middle of first line (position 3, after "hel")
        let position = 3;
        let (line, character) = buffer.position_to_lsp_position(position);

        assert_eq!(line, 0);
        assert_eq!(character, 3);

        // Test insertion at start of second line (position 6, after "hello\n")
        let position = 6;
        let (line, character) = buffer.position_to_lsp_position(position);

        assert_eq!(line, 1, "Position after newline should be line 1");
        assert_eq!(character, 0, "Position at start of line 2 should be char 0");
    }

    #[test]
    fn test_lsp_incremental_delete_generates_correct_range() {
        // Test that delete events generate correct incremental LSP changes
        // with proper start/end ranges
        use crate::model::buffer::Buffer;

        let buffer = Buffer::from_str_test("hello\nworld");

        // Delete "ello" (positions 1-5 on line 0)
        let range_start = 1;
        let range_end = 5;

        let (start_line, start_char) = buffer.position_to_lsp_position(range_start);
        let (end_line, end_char) = buffer.position_to_lsp_position(range_end);

        assert_eq!(start_line, 0);
        assert_eq!(start_char, 1);
        assert_eq!(end_line, 0);
        assert_eq!(end_char, 5);

        let lsp_range = LspRange::new(
            Position::new(start_line as u32, start_char as u32),
            Position::new(end_line as u32, end_char as u32),
        );

        assert_eq!(lsp_range.start.line, 0);
        assert_eq!(lsp_range.start.character, 1);
        assert_eq!(lsp_range.end.line, 0);
        assert_eq!(lsp_range.end.character, 5);
        assert_ne!(
            lsp_range.start, lsp_range.end,
            "Delete should have non-zero range"
        );

        // Test deletion across lines (delete "o\nw" - positions 4-8)
        let range_start = 4;
        let range_end = 8;

        let (start_line, start_char) = buffer.position_to_lsp_position(range_start);
        let (end_line, end_char) = buffer.position_to_lsp_position(range_end);

        assert_eq!(start_line, 0, "Delete start on line 0");
        assert_eq!(start_char, 4, "Delete start at char 4");
        assert_eq!(end_line, 1, "Delete end on line 1");
        assert_eq!(end_char, 2, "Delete end at char 2 of line 1");
    }

    #[test]
    fn test_lsp_incremental_utf16_encoding() {
        // Test that position_to_lsp_position correctly handles UTF-16 encoding
        // LSP uses UTF-16 code units, not byte positions
        use crate::model::buffer::Buffer;

        // Test with emoji (4 bytes in UTF-8, 2 code units in UTF-16)
        let buffer = Buffer::from_str_test("😀hello");

        // Position 4 is after the emoji (4 bytes)
        let (line, character) = buffer.position_to_lsp_position(4);

        assert_eq!(line, 0);
        assert_eq!(character, 2, "Emoji should count as 2 UTF-16 code units");

        // Position 9 is after "😀hell" (4 bytes emoji + 5 bytes text)
        let (line, character) = buffer.position_to_lsp_position(9);

        assert_eq!(line, 0);
        assert_eq!(
            character, 7,
            "Should be 2 (emoji) + 5 (text) = 7 UTF-16 code units"
        );

        // Test with multi-byte character (é is 2 bytes in UTF-8, 1 code unit in UTF-16)
        let buffer = Buffer::from_str_test("café");

        // Position 3 is after "caf" (3 bytes)
        let (line, character) = buffer.position_to_lsp_position(3);

        assert_eq!(line, 0);
        assert_eq!(character, 3);

        // Position 5 is after "café" (3 + 2 bytes)
        let (line, character) = buffer.position_to_lsp_position(5);

        assert_eq!(line, 0);
        assert_eq!(character, 4, "é should count as 1 UTF-16 code unit");
    }

    #[test]
    fn test_lsp_content_change_event_structure() {
        // Test that we can create TextDocumentContentChangeEvent for incremental updates

        // Incremental insert
        let insert_change = TextDocumentContentChangeEvent {
            range: Some(LspRange::new(Position::new(0, 5), Position::new(0, 5))),
            range_length: None,
            text: "NEW".to_string(),
        };

        assert!(insert_change.range.is_some());
        assert_eq!(insert_change.text, "NEW");
        let range = insert_change.range.unwrap();
        assert_eq!(
            range.start, range.end,
            "Insert should have zero-width range"
        );

        // Incremental delete
        let delete_change = TextDocumentContentChangeEvent {
            range: Some(LspRange::new(Position::new(0, 2), Position::new(0, 7))),
            range_length: None,
            text: String::new(),
        };

        assert!(delete_change.range.is_some());
        assert_eq!(delete_change.text, "");
        let range = delete_change.range.unwrap();
        assert_ne!(range.start, range.end, "Delete should have non-zero range");
        assert_eq!(range.start.line, 0);
        assert_eq!(range.start.character, 2);
        assert_eq!(range.end.line, 0);
        assert_eq!(range.end.character, 7);
    }

    #[test]
    fn test_goto_matching_bracket_forward() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert text with brackets
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: ("fn main() { let x = (1 + 2); }".to_string()).into(),
            cursor_id,
        });

        // Move cursor to opening brace '{'
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 31,
            new_position: 10,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        assert_eq!(editor.active_cursors().primary().position, 10);

        // Call goto_matching_bracket
        editor.goto_matching_bracket();

        // Should move to closing brace '}' at position 29
        // "fn main() { let x = (1 + 2); }"
        //            ^                   ^
        //           10                  29
        assert_eq!(editor.active_cursors().primary().position, 29);
    }

    #[test]
    fn test_goto_matching_bracket_backward() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert text with brackets
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: ("fn main() { let x = (1 + 2); }".to_string()).into(),
            cursor_id,
        });

        // Move cursor to closing paren ')'
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 31,
            new_position: 26,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        // Call goto_matching_bracket
        editor.goto_matching_bracket();

        // Should move to opening paren '('
        assert_eq!(editor.active_cursors().primary().position, 20);
    }

    #[test]
    fn test_goto_matching_bracket_nested() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert text with nested brackets
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "{a{b{c}d}e}".to_string().into(),
            cursor_id,
        });

        // Move cursor to first '{'
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 11,
            new_position: 0,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        // Call goto_matching_bracket
        editor.goto_matching_bracket();

        // Should jump to last '}'
        assert_eq!(editor.active_cursors().primary().position, 10);
    }

    #[test]
    fn test_search_case_sensitive() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert text
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "Hello hello HELLO".to_string().into(),
            cursor_id,
        });

        // Test case-insensitive search (default)
        editor.active_window_mut().search_case_sensitive = false;
        editor.perform_search("hello");

        let search_state = editor.active_window().search_state.as_ref().unwrap();
        assert_eq!(
            search_state.matches.len(),
            3,
            "Should find all 3 matches case-insensitively"
        );

        // Test case-sensitive search
        editor.active_window_mut().search_case_sensitive = true;
        editor.perform_search("hello");

        let search_state = editor.active_window().search_state.as_ref().unwrap();
        assert_eq!(
            search_state.matches.len(),
            1,
            "Should find only 1 exact match"
        );
        assert_eq!(
            search_state.matches[0], 6,
            "Should find 'hello' at position 6"
        );
    }

    #[test]
    fn test_search_whole_word() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert text
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "test testing tested attest test".to_string().into(),
            cursor_id,
        });

        // Test partial word match (default)
        editor.active_window_mut().search_whole_word = false;
        editor.active_window_mut().search_case_sensitive = true;
        editor.perform_search("test");

        let search_state = editor.active_window().search_state.as_ref().unwrap();
        assert_eq!(
            search_state.matches.len(),
            5,
            "Should find 'test' in all occurrences"
        );

        // Test whole word match
        editor.active_window_mut().search_whole_word = true;
        editor.perform_search("test");

        let search_state = editor.active_window().search_state.as_ref().unwrap();
        assert_eq!(
            search_state.matches.len(),
            2,
            "Should find only whole word 'test'"
        );
        assert_eq!(search_state.matches[0], 0, "First match at position 0");
        assert_eq!(search_state.matches[1], 27, "Second match at position 27");
    }

    #[test]
    #[cfg(feature = "plugins")]
    fn repro_2414_plugin_edit_same_line_next_match() {
        // Issue #2414: after a plugin replaces the first of two matches on the
        // SAME line (delete range + insert, net length change), navigating to
        // the next match lands a few bytes short of the real position.
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Line 0 has TWO occurrences of "<i>"; line 1 has one.
        // "<i>a</i> mid <i>b</i>\n<i>c</i>"
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: ("<i>a</i> mid <i>b</i>\n<i>c</i>".to_string()).into(),
            cursor_id,
        });

        editor.active_window_mut().search_case_sensitive = true;
        editor.perform_search("<i>");

        // Sanity: three matches at 0, 13, 22.
        let m = editor
            .active_window()
            .search_state
            .as_ref()
            .unwrap()
            .matches
            .clone();
        assert_eq!(m, vec![0, 13, 22], "initial match offsets");

        // Plugin replaces the first element "<i>a</i>" (bytes 0..8) with the
        // longer "<em>a</em>" (10 bytes, net +2) via the plugin edit path.
        let buf = editor.active_buffer();
        editor.handle_delete_range(buf, 0..8);
        editor.handle_insert_text(buf, 0, "<em>a</em>".to_string());

        // The second "<i>" on line 0 is now at byte 15 (13 + 2).
        // Move cursor to the start of line 0 and ask for the next match.
        // Buffer is now "<em>a</em> mid <i>b</i>\n<i>c</i>"; the surviving
        // "<i>" occurrences sit at bytes 15 (same line) and 24 (next line).
        assert_eq!(
            editor.active_state().buffer.to_string().unwrap(),
            "<em>a</em> mid <i>b</i>\n<i>c</i>"
        );

        // From the start of line 0, the next match must be the real second
        // "<i>" at byte 15 — not the phantom overlay (byte 10) left behind when
        // the plugin's delete collapsed the first match's highlight and the
        // following insert pushed it forward.
        editor.active_cursors_mut().primary_mut().move_to(0, false);
        editor.find_next();
        assert_eq!(
            editor.active_cursors().primary().position,
            15,
            "next match should land on the shifted same-line '<i>' (byte 15)"
        );

        // And the following match is the next-line occurrence at byte 24.
        editor.find_next();
        assert_eq!(
            editor.active_cursors().primary().position,
            24,
            "subsequent match should land on the next-line '<i>' (byte 24)"
        );
    }

    #[test]
    fn test_search_scan_completes_when_capped() {
        // Regression test: a scan that reaches MAX_MATCHES before the end of
        // the file must finish, capped — not stay stuck showing
        // "Searching... N%".
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        let buffer_id = editor.active_buffer();
        let max = types::SearchState::MAX_MATCHES;
        let text = "test ".repeat(max + 10);
        editor.active_state_mut().buffer.insert(0, &text);
        let scan = search_scan::ActiveSearchScan::new(
            buffer_id,
            "test".to_string(),
            crate::model::buffer::SearchQuery::new("test", false, false, true).unwrap(),
            None,
            &editor.active_state().buffer,
        );
        editor.active_window_mut().search_scan = Some(scan);

        // Run slices until no scan is left; it must finish, and soon.
        let mut ticks = 0;
        while editor.process_search_scan() {
            ticks += 1;
            assert!(ticks < 10_000, "the capped scan never finished");
        }

        let search_state = editor
            .active_window()
            .search_state
            .as_ref()
            .expect("search_state should be set after scan finishes");
        assert_eq!(search_state.matches.len(), max);
        assert_eq!(search_state.query, "test");
        assert!(
            search_state.capped,
            "search_state should be marked as capped"
        );
    }

    #[test]
    fn test_bookmarks() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Insert text
        let cursor_id = editor.active_cursors().primary_id();
        editor.apply_event_to_active_buffer(&Event::Insert {
            position: 0,
            text: "Line 1\nLine 2\nLine 3".to_string().into(),
            cursor_id,
        });

        // Move cursor to line 2 start (position 7)
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 21,
            new_position: 7,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        // Set bookmark '1'
        editor.active_window_mut().set_bookmark('1');
        assert_eq!(
            editor
                .active_window()
                .bookmarks
                .get('1')
                .map(|b| b.position),
            Some(7)
        );

        // Move cursor elsewhere
        editor.apply_event_to_active_buffer(&Event::MoveCursor {
            cursor_id,
            old_position: 7,
            new_position: 14,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });

        // Jump back to bookmark
        editor.jump_to_bookmark('1');
        assert_eq!(editor.active_cursors().primary().position, 7);

        // Clear bookmark
        editor.active_window_mut().clear_bookmark('1');
        assert_eq!(editor.active_window().bookmarks.get('1'), None);
    }

    #[test]
    fn test_action_enum_new_variants() {
        // Test that new actions can be parsed from strings
        use serde_json::json;

        let args = HashMap::new();
        assert_eq!(
            Action::from_str("smart_home", &args),
            Some(Action::SmartHome)
        );
        assert_eq!(
            Action::from_str("dedent_selection", &args),
            Some(Action::DedentSelection)
        );
        assert_eq!(
            Action::from_str("toggle_comment", &args),
            Some(Action::ToggleComment)
        );
        assert_eq!(
            Action::from_str("goto_matching_bracket", &args),
            Some(Action::GoToMatchingBracket)
        );
        assert_eq!(
            Action::from_str("list_bookmarks", &args),
            Some(Action::ListBookmarks)
        );
        assert_eq!(
            Action::from_str("toggle_search_case_sensitive", &args),
            Some(Action::ToggleSearchCaseSensitive)
        );
        assert_eq!(
            Action::from_str("toggle_search_whole_word", &args),
            Some(Action::ToggleSearchWholeWord)
        );

        // Test bookmark actions with arguments
        let mut args_with_char = HashMap::new();
        args_with_char.insert("char".to_string(), json!("5"));
        assert_eq!(
            Action::from_str("set_bookmark", &args_with_char),
            Some(Action::SetBookmark('5'))
        );
        assert_eq!(
            Action::from_str("jump_to_bookmark", &args_with_char),
            Some(Action::JumpToBookmark('5'))
        );
        assert_eq!(
            Action::from_str("clear_bookmark", &args_with_char),
            Some(Action::ClearBookmark('5'))
        );
    }

    #[test]
    fn test_keybinding_new_defaults() {
        use crossterm::event::{KeyEvent, KeyEventKind, KeyEventState};

        // Test that new keybindings are properly registered in the "default" keymap
        // Note: We explicitly use "default" keymap, not Config::default() which uses
        // platform-specific keymaps (e.g., "macos" on macOS has different bindings)
        let mut config = Config::default();
        config.active_keybinding_map = crate::config::KeybindingMapName("default".to_string());
        let resolver = KeybindingResolver::new(&config);

        // Test Ctrl+/ is ToggleComment (not CommandPalette)
        let event = KeyEvent {
            code: KeyCode::Char('/'),
            modifiers: KeyModifiers::CONTROL,
            kind: KeyEventKind::Press,
            state: KeyEventState::NONE,
        };
        let action = resolver.resolve(&event, KeyContext::Normal);
        assert_eq!(action, Action::ToggleComment);

        // Test Ctrl+] is GoToMatchingBracket
        let event = KeyEvent {
            code: KeyCode::Char(']'),
            modifiers: KeyModifiers::CONTROL,
            kind: KeyEventKind::Press,
            state: KeyEventState::NONE,
        };
        let action = resolver.resolve(&event, KeyContext::Normal);
        assert_eq!(action, Action::GoToMatchingBracket);

        // Test Shift+Tab is DedentSelection
        let event = KeyEvent {
            code: KeyCode::Tab,
            modifiers: KeyModifiers::SHIFT,
            kind: KeyEventKind::Press,
            state: KeyEventState::NONE,
        };
        let action = resolver.resolve(&event, KeyContext::Normal);
        assert_eq!(action, Action::DedentSelection);

        // Test Ctrl+G is GotoLine
        let event = KeyEvent {
            code: KeyCode::Char('g'),
            modifiers: KeyModifiers::CONTROL,
            kind: KeyEventKind::Press,
            state: KeyEventState::NONE,
        };
        let action = resolver.resolve(&event, KeyContext::Normal);
        assert_eq!(action, Action::GotoLine);

        // Test bookmark keybindings
        let event = KeyEvent {
            code: KeyCode::Char('5'),
            modifiers: KeyModifiers::CONTROL | KeyModifiers::SHIFT,
            kind: KeyEventKind::Press,
            state: KeyEventState::NONE,
        };
        let action = resolver.resolve(&event, KeyContext::Normal);
        assert_eq!(action, Action::SetBookmark('5'));

        let event = KeyEvent {
            code: KeyCode::Char('5'),
            modifiers: KeyModifiers::ALT,
            kind: KeyEventKind::Press,
            state: KeyEventState::NONE,
        };
        let action = resolver.resolve(&event, KeyContext::Normal);
        assert_eq!(action, Action::JumpToBookmark('5'));
    }

    /// This test demonstrates the bug where LSP didChange notifications contain
    /// incorrect positions because they're calculated from the already-modified buffer.
    ///
    /// When applying LSP rename edits:
    /// 1. apply_events_to_buffer_as_bulk_edit() applies the edits to the buffer
    /// 2. Then calls notify_lsp_change() which calls collect_lsp_changes()
    /// 3. collect_lsp_changes() converts byte positions to LSP positions using
    ///    the CURRENT buffer state
    ///
    /// But the byte positions in the events are relative to the ORIGINAL buffer,
    /// not the modified one! This causes LSP to receive wrong positions.
    #[test]
    fn test_lsp_rename_didchange_positions_bug() {
        use crate::model::buffer::Buffer;

        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Set buffer content: "fn foo(val: i32) {\n    val + 1\n}\n"
        // Line 0: positions 0-19 (includes newline)
        // Line 1: positions 19-31 (includes newline)
        let initial = "fn foo(val: i32) {\n    val + 1\n}\n";
        editor.active_state_mut().buffer =
            Buffer::from_str(initial, 1024 * 1024, test_filesystem());

        // Simulate LSP rename batch: rename "val" to "value" in two places
        // This is applied in reverse order to preserve positions:
        // 1. Delete "val" at position 23 (line 1, char 4), insert "value"
        // 2. Delete "val" at position 7 (line 0, char 7), insert "value"
        let cursor_id = editor.active_cursors().primary_id();

        let batch = Event::Batch {
            events: vec![
                // Second occurrence first (reverse order for position preservation)
                Event::Delete {
                    range: 23..26, // "val" on line 1
                    deleted_text: "val".to_string().into(),
                    cursor_id,
                },
                Event::Insert {
                    position: 23,
                    text: "value".to_string().into(),
                    cursor_id,
                },
                // First occurrence second
                Event::Delete {
                    range: 7..10, // "val" on line 0
                    deleted_text: "val".to_string().into(),
                    cursor_id,
                },
                Event::Insert {
                    position: 7,
                    text: "value".to_string().into(),
                    cursor_id,
                },
            ],
            description: "LSP Rename".to_string(),
        };

        // CORRECT: Calculate LSP positions BEFORE applying batch
        let lsp_changes_before = editor.active_window().collect_lsp_changes(&batch);

        // Now apply the batch (this is what apply_events_to_buffer_as_bulk_edit does)
        editor.apply_event_to_active_buffer(&batch);

        // BUG DEMONSTRATION: Calculate LSP positions AFTER applying batch
        // This is what happens when notify_lsp_change is called after state.apply()
        let lsp_changes_after = editor.active_window().collect_lsp_changes(&batch);

        // Verify buffer was correctly modified
        let final_content = editor.active_state().buffer.to_string().unwrap();
        assert_eq!(
            final_content, "fn foo(value: i32) {\n    value + 1\n}\n",
            "Buffer should have 'value' in both places"
        );

        // The CORRECT positions (before applying batch):
        // - Delete at 23..26 should be line 1, char 4-7 (in original buffer)
        // - Insert at 23 should be line 1, char 4 (in original buffer)
        // - Delete at 7..10 should be line 0, char 7-10 (in original buffer)
        // - Insert at 7 should be line 0, char 7 (in original buffer)
        assert_eq!(lsp_changes_before.len(), 4, "Should have 4 changes");

        let first_delete = &lsp_changes_before[0];
        let first_del_range = first_delete.range.unwrap();
        assert_eq!(
            first_del_range.start.line, 1,
            "First delete should be on line 1 (BEFORE)"
        );
        assert_eq!(
            first_del_range.start.character, 4,
            "First delete start should be at char 4 (BEFORE)"
        );

        // The INCORRECT positions (after applying batch):
        // Since the buffer has changed, position 23 now points to different text!
        // Original buffer position 23 was start of "val" on line 1
        // But after rename, the buffer is "fn foo(value: i32) {\n    value + 1\n}\n"
        // Position 23 in new buffer is 'l' in "value" (line 1, offset into "value")
        assert_eq!(lsp_changes_after.len(), 4, "Should have 4 changes");

        let first_delete_after = &lsp_changes_after[0];
        let first_del_range_after = first_delete_after.range.unwrap();

        // THIS IS THE BUG: The positions are WRONG when calculated from modified buffer
        // The first delete's range.end position will be wrong because the buffer changed
        eprintln!("BEFORE modification:");
        eprintln!(
            "  Delete at line {}, char {}-{}",
            first_del_range.start.line,
            first_del_range.start.character,
            first_del_range.end.character
        );
        eprintln!("AFTER modification:");
        eprintln!(
            "  Delete at line {}, char {}-{}",
            first_del_range_after.start.line,
            first_del_range_after.start.character,
            first_del_range_after.end.character
        );

        // The bug causes the position calculation to be wrong.
        // After applying the batch, position 23..26 in the modified buffer
        // is different from what it was in the original buffer.
        //
        // Modified buffer: "fn foo(value: i32) {\n    value + 1\n}\n"
        // Position 23 = 'l' in second "value"
        // Position 26 = 'e' in second "value"
        // This maps to line 1, char 2-5 (wrong!)
        //
        // Original buffer: "fn foo(val: i32) {\n    val + 1\n}\n"
        // Position 23 = 'v' in "val"
        // Position 26 = ' ' after "val"
        // This maps to line 1, char 4-7 (correct!)

        // The positions are different! This demonstrates the bug.
        // Note: Due to how the batch is applied (all operations at once),
        // the exact positions may vary, but they will definitely be wrong.
        assert_ne!(
            first_del_range_after.end.character, first_del_range.end.character,
            "BUG CONFIRMED: LSP positions are different when calculated after buffer modification!"
        );

        eprintln!("\n=== BUG DEMONSTRATED ===");
        eprintln!("When collect_lsp_changes() is called AFTER buffer modification,");
        eprintln!("the positions are WRONG because they're calculated from the");
        eprintln!("modified buffer, not the original buffer.");
        eprintln!("This causes the second rename to fail with 'content modified' error.");
        eprintln!("========================\n");
    }

    #[test]
    fn test_lsp_rename_preserves_cursor_position() {
        use crate::model::buffer::Buffer;

        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Set buffer content: "fn foo(val: i32) {\n    val + 1\n}\n"
        // Line 0: positions 0-19 (includes newline)
        // Line 1: positions 19-31 (includes newline)
        let initial = "fn foo(val: i32) {\n    val + 1\n}\n";
        editor.active_state_mut().buffer =
            Buffer::from_str(initial, 1024 * 1024, test_filesystem());

        // Position cursor at the second "val" (position 23 = 'v' of "val" on line 1)
        let original_cursor_pos = 23;
        editor.active_cursors_mut().primary_mut().position = original_cursor_pos;

        // Verify cursor is at the right position
        let buffer_text = editor.active_state().buffer.to_string().unwrap();
        let text_at_cursor = buffer_text[original_cursor_pos..original_cursor_pos + 3].to_string();
        assert_eq!(text_at_cursor, "val", "Cursor should be at 'val'");

        // Simulate LSP rename batch: rename "val" to "value" in two places
        // Applied in reverse order (from end of file to start)
        let cursor_id = editor.active_cursors().primary_id();
        let buffer_id = editor.active_buffer();

        let events = vec![
            // Second occurrence first (at position 23, line 1)
            Event::Delete {
                range: 23..26, // "val" on line 1
                deleted_text: "val".to_string().into(),
                cursor_id,
            },
            Event::Insert {
                position: 23,
                text: "value".to_string().into(),
                cursor_id,
            },
            // First occurrence second (at position 7, line 0)
            Event::Delete {
                range: 7..10, // "val" on line 0
                deleted_text: "val".to_string().into(),
                cursor_id,
            },
            Event::Insert {
                position: 7,
                text: "value".to_string().into(),
                cursor_id,
            },
        ];

        // Apply the rename using bulk edit (this should preserve cursor position)
        editor
            .apply_events_to_buffer_as_bulk_edit(buffer_id, events, "LSP Rename".to_string())
            .unwrap();

        // Verify buffer was correctly modified
        let final_content = editor.active_state().buffer.to_string().unwrap();
        assert_eq!(
            final_content, "fn foo(value: i32) {\n    value + 1\n}\n",
            "Buffer should have 'value' in both places"
        );

        // The cursor was originally at position 23 (start of "val" on line 1).
        // After renaming:
        // - The first "val" (at pos 7-10) was replaced with "value" (5 chars instead of 3)
        //   This adds 2 bytes before the cursor.
        // - The second "val" at the cursor position was replaced.
        //
        // Expected cursor position: 23 + 2 = 25 (start of "value" on line 1)
        let final_cursor_pos = editor.active_cursors().primary().position;
        let expected_cursor_pos = 25; // original 23 + 2 (delta from first rename)

        assert_eq!(
            final_cursor_pos, expected_cursor_pos,
            "Cursor should be at position {} (start of 'value' on line 1), but was at {}. \
             Original pos: {}, expected adjustment: +2 for first rename",
            expected_cursor_pos, final_cursor_pos, original_cursor_pos
        );

        // Verify cursor is at start of the renamed symbol
        let text_at_new_cursor = &final_content[final_cursor_pos..final_cursor_pos + 5];
        assert_eq!(
            text_at_new_cursor, "value",
            "Cursor should be at the start of 'value' after rename"
        );
    }

    #[test]
    fn test_lsp_rename_twice_consecutive() {
        // This test reproduces the bug where the second rename fails because
        // LSP positions are calculated incorrectly after the first rename.
        use crate::model::buffer::Buffer;

        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();

        // Initial content: "fn foo(val: i32) {\n    val + 1\n}\n"
        let initial = "fn foo(val: i32) {\n    val + 1\n}\n";
        editor.active_state_mut().buffer =
            Buffer::from_str(initial, 1024 * 1024, test_filesystem());

        let cursor_id = editor.active_cursors().primary_id();
        let buffer_id = editor.active_buffer();

        // === FIRST RENAME: "val" -> "value" ===
        // Create events for first rename (applied in reverse order)
        let events1 = vec![
            // Second occurrence first (at position 23, line 1, char 4)
            Event::Delete {
                range: 23..26,
                deleted_text: "val".to_string().into(),
                cursor_id,
            },
            Event::Insert {
                position: 23,
                text: "value".to_string().into(),
                cursor_id,
            },
            // First occurrence (at position 7, line 0, char 7)
            Event::Delete {
                range: 7..10,
                deleted_text: "val".to_string().into(),
                cursor_id,
            },
            Event::Insert {
                position: 7,
                text: "value".to_string().into(),
                cursor_id,
            },
        ];

        // Create batch for LSP change verification
        let batch1 = Event::Batch {
            events: events1.clone(),
            description: "LSP Rename 1".to_string(),
        };

        // Collect LSP changes BEFORE applying (this is the fix)
        let lsp_changes1 = editor.active_window().collect_lsp_changes(&batch1);

        // Verify first rename LSP positions are correct
        assert_eq!(
            lsp_changes1.len(),
            4,
            "First rename should have 4 LSP changes"
        );

        // First delete should be at line 1, char 4-7 (second "val")
        let first_del = &lsp_changes1[0];
        let first_del_range = first_del.range.unwrap();
        assert_eq!(first_del_range.start.line, 1, "First delete line");
        assert_eq!(
            first_del_range.start.character, 4,
            "First delete start char"
        );
        assert_eq!(first_del_range.end.character, 7, "First delete end char");

        // Apply first rename using bulk edit
        editor
            .apply_events_to_buffer_as_bulk_edit(buffer_id, events1, "LSP Rename 1".to_string())
            .unwrap();

        // Verify buffer after first rename
        let after_first = editor.active_state().buffer.to_string().unwrap();
        assert_eq!(
            after_first, "fn foo(value: i32) {\n    value + 1\n}\n",
            "After first rename"
        );

        // === SECOND RENAME: "value" -> "x" ===
        // Now "value" is at:
        // - Line 0, char 7-12 (positions 7-12 in buffer)
        // - Line 1, char 4-9 (positions 25-30 in buffer, because line 0 grew by 2)
        //
        // Buffer: "fn foo(value: i32) {\n    value + 1\n}\n"
        //          0123456789...

        // Create events for second rename
        let events2 = vec![
            // Second occurrence first (at position 25, line 1, char 4)
            Event::Delete {
                range: 25..30,
                deleted_text: "value".to_string().into(),
                cursor_id,
            },
            Event::Insert {
                position: 25,
                text: "x".to_string().into(),
                cursor_id,
            },
            // First occurrence (at position 7, line 0, char 7)
            Event::Delete {
                range: 7..12,
                deleted_text: "value".to_string().into(),
                cursor_id,
            },
            Event::Insert {
                position: 7,
                text: "x".to_string().into(),
                cursor_id,
            },
        ];

        // Create batch for LSP change verification
        let batch2 = Event::Batch {
            events: events2.clone(),
            description: "LSP Rename 2".to_string(),
        };

        // Collect LSP changes BEFORE applying (this is the fix)
        let lsp_changes2 = editor.active_window().collect_lsp_changes(&batch2);

        // Verify second rename LSP positions are correct
        // THIS IS WHERE THE BUG WOULD MANIFEST - if positions are wrong,
        // the LSP server would report "No references found at position"
        assert_eq!(
            lsp_changes2.len(),
            4,
            "Second rename should have 4 LSP changes"
        );

        // First delete should be at line 1, char 4-9 (second "value")
        let second_first_del = &lsp_changes2[0];
        let second_first_del_range = second_first_del.range.unwrap();
        assert_eq!(
            second_first_del_range.start.line, 1,
            "Second rename first delete should be on line 1"
        );
        assert_eq!(
            second_first_del_range.start.character, 4,
            "Second rename first delete start should be at char 4"
        );
        assert_eq!(
            second_first_del_range.end.character, 9,
            "Second rename first delete end should be at char 9 (4 + 5 for 'value')"
        );

        // Third delete should be at line 0, char 7-12 (first "value")
        let second_third_del = &lsp_changes2[2];
        let second_third_del_range = second_third_del.range.unwrap();
        assert_eq!(
            second_third_del_range.start.line, 0,
            "Second rename third delete should be on line 0"
        );
        assert_eq!(
            second_third_del_range.start.character, 7,
            "Second rename third delete start should be at char 7"
        );
        assert_eq!(
            second_third_del_range.end.character, 12,
            "Second rename third delete end should be at char 12 (7 + 5 for 'value')"
        );

        // Apply second rename using bulk edit
        editor
            .apply_events_to_buffer_as_bulk_edit(buffer_id, events2, "LSP Rename 2".to_string())
            .unwrap();

        // Verify buffer after second rename
        let after_second = editor.active_state().buffer.to_string().unwrap();
        assert_eq!(
            after_second, "fn foo(x: i32) {\n    x + 1\n}\n",
            "After second rename"
        );
    }

    /// A pane created by an action is placed before the frame that would
    /// paint it: the split's relayout lays the frame out once and the
    /// window retains where the panes are, so the neighbour query — which
    /// pane is beside this one, by geometry — answers off the grid as it is.
    #[cfg(feature = "plugins")]
    #[cfg(debug_assertions)]
    #[test]
    fn a_new_pane_is_beside_its_source_before_any_frame() {
        use crate::view::shell::geometry::stats;
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        let source = editor.active_window().split_manager().active_split();
        assert_eq!(
            editor.pane_beside(source),
            None,
            "one pane has no neighbour"
        );

        let _ = stats::take();
        editor.split_pane_vertical();
        // The split reflowed through the funnel: one `layout_only` of the
        // frame, no grid laid out alone.
        assert_eq!(
            stats::take(),
            stats::LayoutCounts {
                shell: 1,
                offscreen_grids: 0,
            }
        );

        let panes = editor.active_window().visible_panes();
        assert_eq!(panes.len(), 2);
        let (left, right) = (panes[0], panes[1]);
        assert_eq!(left.0, source, "the source keeps the first slot");
        assert_eq!(left.2.y, right.2.y);
        assert_eq!(left.2.height, right.2.height);
        assert_eq!(
            right.2.x,
            left.2.x + left.2.width + 1,
            "the new pane sits past the source and the separator"
        );
        assert_eq!(editor.pane_beside(source), Some(right.0));
        assert_eq!(editor.pane_beside(right.0), Some(source));
    }

    /// **A prompt opened over another takes the other's toolbar down.** The
    /// toolbar's registry entry lives exactly as long as the prompt that
    /// shows it; a prompt assigned over another used to leave the other's
    /// mounted, and the next toolbar for that plugin found it and carried a
    /// focus the user never gave this session.
    #[test]
    fn a_prompt_opened_over_another_unmounts_its_toolbar() {
        use crate::view::prompt::{Prompt, PromptType};
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        editor.set_prompt(Prompt::new("a: ".into(), PromptType::QueryReplaceConfirm));
        let key =
            crate::widgets::PanelKey::new("test-plugin", crate::widgets::PROMPT_TOOLBAR_PANEL_ID);
        editor.mount_prompt_toolbar(
            &key,
            fresh_core::api::WidgetSpec::Col {
                children: Vec::new(),
                key: None,
            },
        );
        editor.active_window_mut().prompt.as_mut().unwrap().toolbar = Some(key.clone());
        assert!(editor.widget_registry.get(&key).is_some(), "mounted");

        editor.set_prompt(Prompt::new("b: ".into(), PromptType::QueryReplaceConfirm));
        assert!(
            editor.widget_registry.get(&key).is_none(),
            "the toolbar went down with the prompt it belonged to"
        );
        assert!(
            editor.active_window().prompt.is_some(),
            "and the new prompt is up"
        );
    }

    /// **The terminal's context is read off the leaf, not the window.** The
    /// window's mode is what the description states on the active pane's
    /// leaf, and `get_key_context` reads it off the focus chain like every
    /// other surface's; the window is asked for nothing.
    #[test]
    fn terminal_mode_is_read_off_the_pane_leaf() {
        use crate::input::keybindings::KeyContext;
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        assert_eq!(editor.get_key_context(), KeyContext::Normal);
        editor.active_window_mut().key_context = KeyContext::Terminal;
        editor.shell_description_stale = true;
        assert_eq!(editor.get_key_context(), KeyContext::Terminal);
        assert!(
            editor.shell_ui.as_ref().is_some_and(|ui| ui.raw_input()),
            "and the tree says the terminal takes raw input"
        );
        editor.active_window_mut().key_context = KeyContext::Normal;
        editor.shell_description_stale = true;
        assert_eq!(editor.get_key_context(), KeyContext::Normal);
    }

    /// **A typed key lays the tree out once.** The key's own spend marks the
    /// description stale, so the *next* key lays it out at its head; the
    /// fact the key produced is applied over the tree that produced it, and
    /// its context read does not lay it out again. Two layouts per key made
    /// typing a long text on CI time out.
    #[cfg(debug_assertions)]
    #[test]
    fn a_typed_key_lays_the_tree_out_once() {
        use crate::view::shell::geometry::stats;
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        editor
            .handle_key(KeyCode::Char('a'), KeyModifiers::NONE)
            .unwrap();
        let _ = stats::take();
        editor
            .handle_key(KeyCode::Char('b'), KeyModifiers::NONE)
            .unwrap();
        assert_eq!(stats::take().shell, 1, "one layout for one key");
        assert_eq!(editor.active_state().buffer.to_string().unwrap(), "ab");
    }

    /// A `--diff` launch draws nothing until the plugin showing it says the
    /// comparison is up: the main loop asks `holds_launch_frames` before each
    /// frame, so the empty editor the launch starts with is never drawn.
    #[cfg(feature = "plugins")]
    #[test]
    fn a_diff_launch_holds_frames_until_its_view_is_shown() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        assert!(!editor.holds_launch_frames(), "an ordinary launch draws");
        editor.set_diff_launch("/a/left.txt".into(), "/a/right.txt".into());
        assert!(editor.holds_launch_frames(), "held until the view is up");
        editor
            .handle_plugin_command(fresh_core::api::PluginCommand::DiffLaunchShown)
            .unwrap();
        assert!(!editor.holds_launch_frames(), "drawn once it is");
    }

    /// **A key before the first frame is routed by the tree, not dropped.**
    /// The tree is the whole keyboard, so an editor that has never rendered
    /// — a daemon's, whose client types before its terminal reports a size
    /// — lays the tree out from its description at its own size and routes
    /// the key over it; the active pane's content is the base's focus
    /// holder there and hands the key to the editor.
    #[test]
    fn a_key_before_the_first_frame_reaches_the_buffer() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        editor
            .handle_key(KeyCode::Char('a'), KeyModifiers::NONE)
            .unwrap();
        assert_eq!(
            editor.active_state().buffer.to_string().unwrap(),
            "a",
            "typed into the buffer with no frame ever rendered"
        );
    }

    /// Every window's panes are placed by the layout funnel, not only the
    /// active window's: the active window's off the frame, another window's
    /// off one offscreen layout of its own grid at its own body.
    #[cfg(debug_assertions)]
    #[test]
    fn the_funnel_places_every_windows_panes() {
        use crate::view::shell::geometry::stats;
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        let other_root = tempfile::tempdir().unwrap();
        let other = editor.create_window_at(other_root.path().to_path_buf(), "other".into());
        assert_ne!(other, editor.active_window);

        let _ = stats::take();
        editor.relayout();
        assert_eq!(
            stats::take(),
            stats::LayoutCounts {
                shell: 1,
                offscreen_grids: 1,
            },
            "the frame once for the active window, one offscreen grid for the other"
        );

        let active = editor.active_window().visible_panes();
        let theirs = editor.windows[&other].visible_panes();
        assert_eq!(active.len(), 1);
        assert_eq!(theirs.len(), 1);
        // The other window's one pane fills its own body, which is the same
        // chrome at the same screen size.
        assert_eq!(theirs[0].2, editor.windows[&other].editor_content_area());
        assert_eq!(theirs[0].2, active[0].2);
    }

    /// Regression for sinelaw/fresh#2229.
    ///
    /// When the tab strip is scrolled (many tabs open) and the user invokes
    /// "Close Others" / "Close to Left" / "Close to Right" / "Close All",
    /// the surviving active tab must stay on-screen. Before the fix the
    /// scroll offset was carried over from the pre-close state, so the only
    /// remaining tab sat to the left of the viewport and the tab bar
    /// looked empty.
    ///
    /// **The offset is not the editor's any more**, so there is none to seed
    /// or to assert: the strip is a window and `reveal_active_tab` asks it to
    /// show the tab the pane is on. What is left to check is that the close
    /// leaves the right tab active — the fact the reveal is made from.
    #[test]
    fn close_others_re_anchors_tab_scroll_to_surviving_tab() {
        let config = Config::default();
        let (dir_context, _temp) = test_dir_context();
        let mut editor = Editor::new(
            config,
            80,
            24,
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context,
            crate::view::color_support::ColorCapability::TrueColor,
            test_filesystem(),
        )
        .unwrap();
        let split_id = editor.active_window().split_manager().active_split();

        // Open enough long-named buffers that the strip would scroll on a
        // realistic terminal width.
        use crate::view::split::TabTarget;
        let mut buffers = Vec::new();
        for i in 0..6 {
            let id = editor.new_buffer();
            editor
                .buffers_mut()
                .get_mut(&id)
                .unwrap()
                .buffer
                .rename_file_path(std::path::PathBuf::from(format!(
                    "long_filename_for_tab_{:02}.txt",
                    i
                )));
            buffers.push(id);
        }

        // Make the last buffer the active one, then mark it as the surviving
        // "keep" tab.
        let keep = buffers[5];
        editor
            .active_window_mut()
            .split_manager_mut()
            .set_split_buffer(split_id, keep);
        {
            let view_state = editor
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&split_id)
                .unwrap();
            view_state.open_buffers = buffers
                .iter()
                .map(|b| TabTarget::Buffer(*b))
                .collect::<Vec<_>>();
        }

        editor.close_other_tabs_in_split(keep, split_id);

        // Only the kept tab remains, which is what the strip is asked to
        // reveal. Where that puts its window is the window's answer and is
        // pinned in `shell::tabs`, not here.
        let view_state = editor
            .active_window()
            .split_view_states()
            .get(&split_id)
            .unwrap();
        assert_eq!(
            view_state.buffer_tab_ids_vec(),
            vec![keep],
            "Close Others should leave only the kept buffer"
        );
        assert_eq!(
            view_state.shown_buffer(),
            Some(keep),
            "and it is the tab the pane is on, so it is the tab revealed"
        );
    }
}

/// Whether a write to one of two JSON pointers touches the other: the same
/// setting, or one inside the other (a write above a setting replaces it).
pub(crate) fn pointers_overlap(a: &str, b: &str) -> bool {
    a == b || a.starts_with(&format!("{b}/")) || b.starts_with(&format!("{a}/"))
}

/// The languages of the installed language packs (scanned at startup),
/// which no config file holds. Without them a reload or a Settings save
/// re-resolved the open buffers' settings without the language: its edit
/// rules, tab size, comment prefix and the rest fell back to the global
/// defaults. (A language a plugin registers with `registerLanguageConfig`
/// — a pack installed while the editor runs comes this way too — replaces
/// the language's entry, so it is kept as a runtime setting at
/// `/languages/<id>` instead: see `RuntimeSettings`.)
#[derive(Debug, Default)]
pub(crate) struct SessionLanguages {
    /// The scanned packs' languages and LSP servers, laid under the files'
    /// own entries (a language or server the user configured wins), as at
    /// startup.
    pub packs: Vec<(String, crate::config::LanguageConfig)>,
    pub pack_lsp: Vec<(String, crate::types::LspServerConfig)>,
}

/// What [`SessionLanguages::installed`] has scanned, by configuration
/// directory: one entry per directory a process reads, which is one in all
/// but a test binary.
static SCANNED_PACKAGES: std::sync::RwLock<Vec<(std::path::PathBuf, Arc<SessionLanguages>)>> =
    std::sync::RwLock::new(Vec::new());

impl SessionLanguages {
    /// The languages and language servers a package scan found.
    pub(crate) fn of_scan(scan: &crate::services::packages::PackageScanResult) -> Self {
        SessionLanguages {
            packs: scan.language_configs.clone(),
            pack_lsp: scan.lsp_configs.clone(),
        }
    }

    /// The languages and language servers the packages installed under
    /// `config_dir` declare.
    ///
    /// For a reader of the editor's configuration that does its own scan
    /// rather than taking the editor's: the workspace server reads the
    /// configuration from the files, which hold no pack's languages
    /// (#4002).
    ///
    /// Scanned once for each `config_dir`, and kept: the scan walks three
    /// package directories and parses every manifest in them, and the
    /// workspace server reads a configuration on many of its requests, down
    /// to `view_state.get`. What it finds is a package *installation*, which
    /// an editor picks up once at startup too, so holding it here gives up
    /// nothing a restart does not already settle.
    pub(crate) fn installed(config_dir: &Path) -> Arc<Self> {
        let found = |scanned: &[(std::path::PathBuf, Arc<SessionLanguages>)]| {
            scanned
                .iter()
                .find(|(dir, _)| dir == config_dir)
                .map(|(_, languages)| languages.clone())
        };
        // Poison says nothing about a scan: the directory is read again.
        if let Some(languages) = found(&SCANNED_PACKAGES.read().unwrap_or_else(|e| e.into_inner()))
        {
            return languages;
        }
        let mut scanned = SCANNED_PACKAGES.write().unwrap_or_else(|e| e.into_inner());
        if let Some(languages) = found(&scanned) {
            return languages;
        }
        let languages = Arc::new(Self::of_scan(
            &crate::services::packages::scan_installed_packages(config_dir),
        ));
        scanned.push((config_dir.to_path_buf(), languages.clone()));
        languages
    }

    /// Forget what [`Self::installed`] scanned, so the next call scans the
    /// directory again. For a test that installs packages of its own; see
    /// [`crate::workspace_server::host::languages::forget`], which calls
    /// this.
    pub(crate) fn forget_installed() {
        SCANNED_PACKAGES
            .write()
            .unwrap_or_else(|e| e.into_inner())
            .clear();
    }

    /// Lay these languages under `config`, freshly resolved from disk.
    pub(crate) fn reapply(&self, config: &mut crate::config::Config) {
        for (id, language) in &self.packs {
            if config.languages.contains_key(id) {
                continue;
            }
            let language = language
                .clone()
                .without_claims_of_others(id, &config.languages);
            config.languages.insert(id.clone(), language);
        }
        for (id, server) in &self.pack_lsp {
            config
                .lsp
                .entry(id.clone())
                .or_insert_with(|| crate::types::LspLanguageConfig::Multi(vec![server.clone()]));
        }
    }
}
