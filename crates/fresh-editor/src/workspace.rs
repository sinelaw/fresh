//! Workspace persistence for per-project editor state
//!
//! Saves and restores:
//! - Split layout and open files
//! - Cursor and scroll positions per split per file
//! - File explorer state
//! - Search/replace history and options
//! - Bookmarks
//!
//! ## Storage
//!
//! Workspaces are stored in `$XDG_DATA_HOME/fresh/workspaces/{encoded_path}.json`
//! where `{encoded_path}` is the working directory path with:
//! - Path separators (`/`) replaced with underscores (`_`)
//! - Special characters percent-encoded as `%XX`
//!
//! Example: `/home/user/my project` becomes `home_user_my%20project.json`
//!
//! The encoding is fully reversible using `decode_filename_to_path()`.
//!
//! ## Crash Resistance
//!
//! Uses atomic writes: write to temp file, then rename.
//! This ensures the workspace file is never left in a corrupted state.

use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use crate::input::input_history::get_data_dir;
use crate::model::filesystem::Canonical;
use crate::services::authority::{Machine, SessionAuthoritySpec};

/// Current workspace file format version
pub const WORKSPACE_VERSION: u32 = 1;

/// The search-option defaults a window started on before `editor.search`
/// existed, and so the values a pre-`search_overrides` workspace file
/// carries when the user never touched the toggles.
///
/// A field of [`Workspace::legacy_search_options`] equal to its value here
/// says nothing; a field that differs is a choice the user made.
pub const LEGACY_SEARCH_DEFAULTS: SearchOptions = SearchOptions {
    case_sensitive: true,
    whole_word: false,
    use_regex: false,
    confirm_each: false,
};

/// Current per-file workspace version
pub const FILE_WORKSPACE_VERSION: u32 = 1;

/// Persisted workspace state for a working directory
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Workspace {
    /// Schema version for future migrations
    pub version: u32,

    /// Working directory this workspace belongs to (for validation)
    pub working_dir: PathBuf,

    /// Split layout tree
    pub split_layout: SerializedSplitNode,

    /// Active split ID
    pub active_split_id: usize,

    /// Per-split view states (keyed by split_id)
    pub split_states: HashMap<usize, SerializedSplitViewState>,

    /// Editor config overrides (toggles that differ from defaults)
    #[serde(default)]
    pub config_overrides: WorkspaceConfigOverrides,

    /// File explorer state
    pub file_explorer: FileExplorerState,

    /// Input histories (search, replace, command palette, etc.)
    #[serde(default)]
    pub histories: WorkspaceHistories,

    /// The match options this workspace overrides the `editor.search`
    /// config preset with, field by field, or `None` when it has nothing
    /// of its own to say and the preset applies in full.
    ///
    /// Per field, not per struct: a workspace where the user turned regex
    /// on has an opinion about regex and none about the other three, so a
    /// later change to `editor.search.case_sensitive` still reaches it.
    /// Persisting all four the moment one of them diverges would freeze
    /// the other three against every future config change, silently and
    /// with nothing in the UI to explain it — which is the trap the
    /// superseded `search_options` key fell into.
    ///
    /// **Not** that key, and deliberately not named it. That one was
    /// written on every save whether or not the user had chosen anything,
    /// from a window that started case-sensitive, so a `case_sensitive:
    /// true` in it cannot be told from "nobody ever touched this".
    /// Reading those as choices would have left the fold-case default
    /// (issue #3212) reaching only workspaces nobody had ever opened.
    /// [`Workspace::legacy_search_options`] is how the old key is still
    /// read, for the parts of it that *are* unambiguous.
    ///
    /// The alternative was a `WORKSPACE_VERSION` bump plus a migration,
    /// which is a much bigger hammer than this is worth: `load_from_path`
    /// rejects any file whose version is newer than it knows, so bumping
    /// would mean an older Fresh refusing to open the whole workspace —
    /// splits, tabs, terminals, bookmarks — over one search field.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub search_overrides: Option<SearchOverrides>,

    /// The superseded `search_options` key, read only so its *unambiguous*
    /// parts can be carried across, and never written back — it drops out
    /// of the file on the next save.
    ///
    /// `case_sensitive: true` is the ambiguous one: it was the old window
    /// default, so it is equally likely to mean "the user chose this" and
    /// "nobody ever touched it", and reading it as a choice is what would
    /// keep the fold-case default (issue #3212) away from every workspace
    /// a user has ever opened. A field that *differs* from
    /// [`LEGACY_SEARCH_DEFAULTS`] is better evidence: for `whole_word` and
    /// `use_regex` nothing but the toggle could have set it, so a
    /// whole-word or regex search the user set up survives.
    ///
    /// `confirm_each` is weaker evidence than its neighbours — Query
    /// Replace sets it programmatically (`Action::QueryReplace`) and
    /// nothing clears it — so a `true` there may only mean the user once
    /// ran that command. It is still carried across, because that is what
    /// the old code would have restored, and because a per-field override
    /// keeps it from speaking for the other three.
    ///
    /// See [`SearchOptions::legacy_overrides`] for the rule.
    #[serde(default, rename = "search_options", skip_serializing)]
    pub legacy_search_options: Option<SearchOptions>,

    /// Bookmarks (character key -> file position)
    #[serde(default)]
    pub bookmarks: HashMap<char, SerializedBookmark>,

    /// Files recently closed in this workspace, most recent first (for
    /// "Recent Files"). Relative to `working_dir` when inside it,
    /// otherwise absolute.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub closed_files: Vec<PathBuf>,

    /// Open terminal workspaces (for restoration)
    #[serde(default)]
    pub terminals: Vec<SerializedTerminalWorkspace>,

    /// External files open in the workspace (files outside working_dir)
    /// These are stored as absolute paths since they can't be made relative
    #[serde(default)]
    pub external_files: Vec<PathBuf>,

    /// Files that were read-only at save time; re-applied on restore.
    /// Relative to `working_dir` when possible, otherwise absolute.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub read_only_files: Vec<PathBuf>,

    /// Unnamed buffers that should be restored from recovery files
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub unnamed_buffers: Vec<UnnamedBufferRef>,

    /// Plugin-managed global state, isolated per plugin name.
    /// Persisted across sessions so plugins can store non-buffer-specific state.
    /// TODO: Need to think about plugin isolation / namespacing strategy for these APIs.
    #[serde(default, skip_serializing_if = "HashMap::is_empty")]
    pub plugin_global_state: HashMap<String, HashMap<String, serde_json::Value>>,

    /// Timestamp when workspace was saved (Unix epoch seconds)
    pub saved_at: u64,

    /// When this workspace was last the foreground one, in Unix epoch
    /// milliseconds. Stamped on activation — not on save — so it answers
    /// "which workspace was I last working in", which `saved_at` cannot:
    /// every materialized window is written at quit, so their save times
    /// are all the same instant.
    ///
    /// Read at boot by Orchestrator mode, which reopens the highest one
    /// regardless of the launch directory. `None` in files written before
    /// this existed; such a workspace simply never wins the comparison,
    /// which degrades to the launch-directory rule rather than to nothing.
    /// Milliseconds because two switches inside one second are ordinary.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub last_focused_at: Option<u64>,

    /// Display label for this session (orchestrator). Defaults to the
    /// root basename when absent. Since windows.json was dropped, the
    /// per-dir workspace file is the sole session record, so the label
    /// lives here.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,

    /// Per-session plugin state (the window's own `plugin_state`,
    /// carrying e.g. the orchestrator's `project_path` /
    /// `shared_worktree`). Distinct from `plugin_global_state` (which
    /// is editor-wide and lives in the global store). Persisted here so
    /// session identity survives across restarts without windows.json.
    #[serde(default, skip_serializing_if = "HashMap::is_empty")]
    pub session_plugin_state: HashMap<String, HashMap<String, serde_json::Value>>,

    /// How to rebuild / reconnect this session's backend on restore. `Local`
    /// (the default, skipped when serialized) for an ordinary host session;
    /// a `Plugin` (devcontainer/docker) or `RemoteAgent` (SSH/Kubernetes)
    /// spec for a session that was running remotely, so a restart or
    /// relaunch can bring it back disconnected-but-reconnectable rather than
    /// silently local. See `docs/internal/PER_SESSION_BACKENDS_DESIGN.md`.
    #[serde(default, skip_serializing_if = "is_local_authority_spec")]
    pub authority_spec: crate::services::authority::SessionAuthoritySpec,

    /// Durable identity of the workspace this snapshot belongs to, minted
    /// once when the window is created and stable across restarts and
    /// relabels. The workspace file is named
    /// `workspaces/<encoded-root>.<stable_id>.json` — the encoded root is
    /// only a filename-level locator for cheap lookup; this id is what
    /// distinguishes the workspace, and the `working_dir` recorded inside
    /// the file stays authoritative wherever names collide. `None` only for
    /// legacy files written before stable ids existed — the owning window
    /// mints an id at construction, keeps it through the id-less load, and
    /// the next save re-keys the file (then retires the root-keyed
    /// duplicate).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub stable_id: Option<fresh_core::WindowId>,
}

/// Now, in Unix epoch milliseconds — the clock behind
/// [`Workspace::last_focused_at`].
///
/// Milliseconds rather than the seconds `saved_at` uses: switching
/// workspaces twice inside one second is an ordinary thing to do, and at
/// second resolution the second switch would not outrank the first.
pub fn now_millis() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as u64
}

/// Mint a new durable workspace identity — a window's id
/// ([`fresh_core::WindowId::generate`]): creation-time nanoseconds plus a
/// process-local sequence number, so two windows created in the same
/// instant (e.g. a test spawning windows in a loop) can never collide.
pub fn generate_stable_id() -> fresh_core::WindowId {
    fresh_core::WindowId::generate()
}

/// Skip-serialize predicate so workspace files for ordinary local sessions
/// don't carry a redundant `authority_spec: Local`.
fn is_local_authority_spec(spec: &crate::services::authority::SessionAuthoritySpec) -> bool {
    matches!(
        spec,
        crate::services::authority::SessionAuthoritySpec::Local
    )
}

/// Reference to a persisted unnamed buffer (content stored in recovery files)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct UnnamedBufferRef {
    /// Stable recovery ID used to locate the recovery file
    pub recovery_id: String,
    /// Display name shown in tabs (e.g., "Untitled-1")
    pub display_name: String,
}

/// Serializable split layout (mirrors SplitNode but with file paths instead of buffer IDs)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum SerializedSplitNode {
    Leaf {
        /// File path relative to working_dir (None for scratch buffers)
        file_path: Option<PathBuf>,
        split_id: usize,
        /// Optional label set by plugins (e.g., "claude-sidebar")
        #[serde(default, skip_serializing_if = "Option::is_none")]
        label: Option<String>,
        /// Recovery ID for unnamed buffers (when file_path is None)
        #[serde(default, skip_serializing_if = "Option::is_none")]
        unnamed_recovery_id: Option<String>,
        /// Role tag (e.g. UtilityDock). Mirrors `SplitNode::Leaf::role`.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        role: Option<crate::view::split::SplitRole>,
    },
    Terminal {
        terminal_index: usize,
        split_id: usize,
        /// Optional label set by plugins
        #[serde(default, skip_serializing_if = "Option::is_none")]
        label: Option<String>,
        /// Role tag — terminals can also be the dock occupant.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        role: Option<crate::view::split::SplitRole>,
    },
    Split {
        direction: SerializedSplitDirection,
        first: Box<Self>,
        second: Box<Self>,
        ratio: f32,
        split_id: usize,
    },
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub enum SerializedSplitDirection {
    Horizontal,
    Vertical,
}

/// Per-split view state
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SerializedSplitViewState {
    /// Open tabs in tab order (files or terminals)
    #[serde(default)]
    pub open_tabs: Vec<SerializedTabRef>,

    /// Active tab index in open_tabs (if present)
    #[serde(default)]
    pub active_tab_index: Option<usize>,

    /// Open files in tab order (paths relative to working_dir)
    /// Deprecated; retained for backward compatibility.
    #[serde(default)]
    pub open_files: Vec<PathBuf>,

    /// Active file index in open_files
    #[serde(default)]
    pub active_file_index: usize,

    /// Per-file cursor and scroll state
    #[serde(default)]
    pub file_states: HashMap<PathBuf, SerializedFileState>,
}

// **A split has no view mode and no compose width.** Both were written here
// as a copy of whatever buffer happened to be active when the session was
// saved, and read back onto whatever buffer happened to come up active — so a
// session saved with a composed page in front handed that page's column to an
// unrelated buffer, margins and all. They are per-buffer values with exactly
// one owner each (`SerializedFileState`), and a buffer with no saved state of
// its own has no view mode and no compose width to restore, rather than
// inheriting a neighbour's. Old sessions carrying the two fields still load;
// the fields are simply ignored.

/// Per-file state within a split
#[derive(Debug, Clone, Serialize, Deserialize, crate::workspace_server::protocol::TS)]
pub struct SerializedFileState {
    /// Primary cursor position (byte offset)
    pub cursor: SerializedCursor,

    /// Additional cursors for multi-cursor
    #[serde(default)]
    pub additional_cursors: Vec<SerializedCursor>,

    /// Scroll position (byte offset)
    pub scroll: SerializedScroll,

    /// View mode for this buffer in this split
    #[serde(default)]
    pub view_mode: SerializedViewMode,

    /// Compose width for this buffer in this split
    #[serde(default)]
    pub compose_width: Option<u16>,

    /// Explicit per-buffer line-number override (`None` = follow global default).
    /// Persists the "Toggle Line Numbers (Current Buffer)" choice across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line_numbers: Option<bool>,

    /// Explicit per-buffer line-wrap override (`None` = follow global default).
    /// Persists the "Toggle Line Wrap (Current Buffer)" choice across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line_wrap: Option<bool>,

    /// Explicit per-buffer virtual-space override (`None` = follow global
    /// default). Persists the "Toggle Virtual Space (Current Buffer)" choice
    /// across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub virtual_space: Option<crate::config::VirtualSpaceMode>,

    /// Explicit per-buffer indentation-guide override (`None` = follow the
    /// global `editor.indentation_guide` mode). Persists the "Toggle
    /// Indentation Guides (Current Buffer)" choice across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub indentation_guide: Option<bool>,

    /// Explicit per-buffer folding-indicator override (`None` = show them).
    /// Persists the "Toggle Folding Indicators (Current Buffer)" choice across
    /// restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub fold_indicators: Option<bool>,

    /// Explicit per-buffer indentation-style override (`None` = follow the
    /// language default). Persists the "Toggle Indentation: Spaces ↔ Tabs
    /// (Current Buffer)" choice across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub use_tabs: Option<bool>,

    /// Explicit per-buffer whitespace-indicator master override (`None` =
    /// follow config). Persists the "Toggle Whitespace Indicators (Current
    /// Buffer)" / "Toggle Tab Indicators (Current Buffer)" choice across
    /// restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub whitespace_indicators: Option<bool>,

    /// Explicit per-buffer tab-indicator override, layered on top of
    /// `whitespace_indicators` (`None` = follow the master/config resolution).
    /// Persists the "Toggle Tab Indicators (Current Buffer)" choice.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tab_indicators: Option<bool>,

    /// Explicit per-buffer current-line-highlight override (`None` = follow the
    /// global default). Persists the "Toggle Current Line Highlight (Current
    /// Buffer)" choice across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub highlight_current_line: Option<bool>,

    /// Explicit per-buffer occurrence-highlight override (`None` = follow the
    /// global default). Persists the "Toggle Occurrence Highlight (Current
    /// Buffer)" choice across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub highlight_occurrences: Option<bool>,

    /// The document's paragraph direction (`rtl` or `ltr`;
    /// `None` = `auto`). Persists the View > Bidirectional Text choice for
    /// this file across restarts.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub paragraph_direction: Option<String>,

    /// Plugin-managed state (arbitrary key-value pairs, persisted across sessions)
    #[serde(default, skip_serializing_if = "HashMap::is_empty")]
    pub plugin_state: HashMap<String, serde_json::Value>,

    /// Collapsed folding ranges for this buffer/view
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub folds: Vec<SerializedFoldRange>,
}

/// Line-based folded range for persistence
#[derive(Debug, Clone, Serialize, Deserialize, crate::workspace_server::protocol::TS)]
pub struct SerializedFoldRange {
    /// Header line number (visible line that owns the fold)
    pub header_line: usize,
    /// Last hidden line number (inclusive)
    pub end_line: usize,
    /// Optional placeholder text for the fold
    #[serde(default)]
    pub placeholder: Option<String>,
    /// Text of the header line at save time. Used on restore to detect
    /// whether the file was edited externally between sessions (issue #1568):
    /// if the text at `header_line` no longer matches, we search nearby
    /// lines for it and fall back to dropping the fold rather than
    /// re-attaching it to unrelated content.
    ///
    /// `Option` for backward compatibility with older session files that
    /// didn't record the text.
    #[serde(default)]
    pub header_text: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, crate::workspace_server::protocol::TS)]
pub struct SerializedCursor {
    /// Cursor position as byte offset from start of file
    pub position: usize,
    /// Selection anchor as byte offset (if selection active)
    #[serde(default)]
    pub anchor: Option<usize>,
    /// Sticky column for vertical movement (character column)
    #[serde(default)]
    pub sticky_column: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize, crate::workspace_server::protocol::TS)]
pub struct SerializedScroll {
    /// Top visible position as byte offset
    pub top_byte: usize,
    /// Virtual line offset within the top line (for wrapped lines)
    #[serde(default)]
    pub top_view_line_offset: usize,
    /// Left column offset (for horizontal scroll)
    #[serde(default)]
    pub left_column: usize,
}

#[derive(
    Debug, Clone, Copy, Default, Serialize, Deserialize, crate::workspace_server::protocol::TS,
)]
pub enum SerializedViewMode {
    #[default]
    Source,
    /// Page view (document-style layout with centering and concealment).
    /// Accepts "Compose" for backward compatibility with saved workspaces.
    #[serde(alias = "Compose")]
    PageView,
}

/// Config overrides that differ from base config
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WorkspaceConfigOverrides {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line_numbers: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub relative_line_numbers: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line_wrap: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub syntax_highlighting: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub enable_inlay_hints: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mouse_enabled: Option<bool>,
    /// Legacy: menu bar visibility was once stored as a per-workspace
    /// override here. It is now a global preference (`editor.show_menu_bar`),
    /// so this field is no longer written and is ignored on restore. Kept
    /// only for serde compatibility with workspaces saved by older builds.
    /// See issue #1156.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub menu_bar_hidden: Option<bool>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FileExplorerState {
    pub visible: bool,
    /// The explorer is closed because the user closed it here (Toggle File
    /// Explorer, the explorer's ×), not merely never opened. `fresh DIR`
    /// opens the tree unless this is set. Only ever `true` with `visible`
    /// off.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub closed_by_user: bool,
    /// File explorer width. See [`crate::config::ExplorerWidth`] for
    /// the accepted wire formats (percent string, column string, legacy
    /// numeric forms). The `width_percent` alias preserves read
    /// compatibility with workspace files written by earlier versions.
    #[serde(
        alias = "width_percent",
        default = "crate::config::default_explorer_width_value"
    )]
    pub width: crate::config::ExplorerWidth,
    /// File explorer side placement
    #[serde(default)]
    pub side: crate::config::FileExplorerSide,
    /// Expanded directories (relative paths)
    #[serde(default)]
    pub expanded_dirs: Vec<PathBuf>,
    /// Scroll offset
    #[serde(default)]
    pub scroll_offset: usize,
    /// Show Hidden Files as this workspace's explorer had it (fixes #569),
    /// `false` included, or `None` when it has no say and the config default
    /// applies.
    ///
    /// Not the superseded `show_hidden` key: that one was also written as
    /// `false` whenever the explorer had never been built, so a `false` in it
    /// cannot be told from "nobody looked". See [`Self::restored_show_hidden`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub show_hidden_files: Option<bool>,
    /// Show Gitignored Files, as [`Self::show_hidden_files`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub show_gitignored_files: Option<bool>,
    /// The superseded `show_hidden` key, read only for its unambiguous `true`.
    /// Written only as `true` (see [`Self::with_legacy_keys`]), so an older
    /// build reading this file keeps a toggle that is on; for one that is off
    /// it falls back to `false`, its default, which is the same thing.
    #[serde(
        default,
        rename = "show_hidden",
        skip_serializing_if = "std::ops::Not::not"
    )]
    pub legacy_show_hidden: bool,
    /// The superseded `show_gitignored` key, as [`Self::legacy_show_hidden`].
    #[serde(
        default,
        rename = "show_gitignored",
        skip_serializing_if = "std::ops::Not::not"
    )]
    pub legacy_show_gitignored: bool,
    /// The sidebar's sections, top to bottom. Empty — every workspace
    /// written before sections existed — restores as exactly one explorer
    /// section filling the column.
    #[serde(default)]
    pub sections: Vec<SectionState>,
}

impl Default for FileExplorerState {
    fn default() -> Self {
        Self {
            visible: false,
            closed_by_user: false,
            width: crate::config::default_explorer_width_value(),
            side: crate::config::FileExplorerSide::Left,
            expanded_dirs: Vec::new(),
            scroll_offset: 0,
            show_hidden_files: None,
            show_gitignored_files: None,
            legacy_show_hidden: false,
            legacy_show_gitignored: false,
            sections: Vec::new(),
        }
    }
}

impl FileExplorerState {
    /// This state with the superseded keys set from the current ones, for
    /// writing: older builds read only those.
    pub fn with_legacy_keys(self) -> Self {
        Self {
            legacy_show_hidden: self.show_hidden_files == Some(true),
            legacy_show_gitignored: self.show_gitignored_files == Some(true),
            ..self
        }
    }

    /// The Show Hidden Files this workspace restores, or `None` to leave the
    /// config default. A file from before `show_hidden_files` only speaks
    /// for `true`.
    pub fn restored_show_hidden(&self) -> Option<bool> {
        self.show_hidden_files
            .or(self.legacy_show_hidden.then_some(true))
    }

    /// The Show Gitignored Files this workspace restores, as
    /// [`Self::restored_show_hidden`].
    pub fn restored_show_gitignored(&self) -> Option<bool> {
        self.show_gitignored_files
            .or(self.legacy_show_gitignored.then_some(true))
    }
}

/// One sidebar section as the workspace file records it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SectionState {
    pub kind: SectionStateKind,
    /// `window` (the default, and what every file written before scopes
    /// existed means) or `editor`. Buffer-scoped sections are not written.
    #[serde(default)]
    pub scope: SectionScopeState,
    /// A plugin section's title, so a section whose plugin has not loaded
    /// can still show its header.
    #[serde(default)]
    pub title: String,
    /// Requested body rows; `0` shares the remainder.
    #[serde(default)]
    pub rows: u16,
    #[serde(default)]
    pub collapsed: bool,
}

/// What a persisted section holds: the explorer, or a plugin panel by its
/// composite `(plugin, id)` identity.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SectionStateKind {
    Explorer,
    Panel { plugin: String, id: u64 },
}

/// The persisted half of `app::sidebar::SectionScope`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SectionScopeState {
    #[default]
    Window,
    Editor,
}

/// Per-workspace input histories
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WorkspaceHistories {
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub search: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub replace: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub command_palette: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub goto_line: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub open_file: Vec<String>,
}

impl WorkspaceHistories {
    /// `newer` layered over `self`: each list keeps this one's entries as
    /// the older ones and `newer`'s as the most recent, an entry in both
    /// appearing once, in its `newer` position. Capped like the live rings.
    pub fn merged_with(&self, newer: &WorkspaceHistories) -> WorkspaceHistories {
        fn merge(older: &[String], newer: &[String]) -> Vec<String> {
            let mut ring = crate::input::input_history::InputHistory::new();
            ring.merge_newer(older);
            ring.merge_newer(newer);
            ring.items().to_vec()
        }
        WorkspaceHistories {
            search: merge(&self.search, &newer.search),
            replace: merge(&self.replace, &newer.replace),
            command_palette: merge(&self.command_palette, &newer.command_palette),
            goto_line: merge(&self.goto_line, &newer.goto_line),
            open_file: merge(&self.open_file, &newer.open_file),
        }
    }
}

/// Search options that persist across searches within a workspace
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct SearchOptions {
    #[serde(default)]
    pub case_sensitive: bool,
    #[serde(default)]
    pub whole_word: bool,
    #[serde(default)]
    pub use_regex: bool,
    #[serde(default)]
    pub confirm_each: bool,
}

/// What a workspace says about the match toggles, field by field.
///
/// A `Some` field overrides the `editor.search` preset for that option; a
/// `None` field has no opinion and the preset stands. Keeping each option
/// separate is what lets a workspace remember the one toggle its user
/// flipped without also freezing the three they never touched.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct SearchOverrides {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub case_sensitive: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub whole_word: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub use_regex: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub confirm_each: Option<bool>,
}

impl SearchOverrides {
    /// Nothing to say — every option defers to the preset. A workspace
    /// holding this writes no key at all.
    pub fn is_empty(&self) -> bool {
        *self == SearchOverrides::default()
    }

    /// The options a window on `preset` would have to be told to reach
    /// `live`: each field that differs, and nothing else.
    pub fn between(preset: &crate::config::SearchConfig, live: &SearchOptions) -> Self {
        let diff = |theirs: bool, base: bool| (theirs != base).then_some(theirs);
        SearchOverrides {
            case_sensitive: diff(live.case_sensitive, preset.case_sensitive),
            whole_word: diff(live.whole_word, preset.whole_word),
            use_regex: diff(live.use_regex, preset.regex),
            confirm_each: diff(live.confirm_each, preset.confirm_each),
        }
    }
}

impl SearchOptions {
    /// Read a superseded `search_options` value as per-field overrides,
    /// keeping only the fields it can be evidence for.
    ///
    /// That key was written on every save whether or not the user had
    /// chosen anything, so a field still at its [`LEGACY_SEARCH_DEFAULTS`]
    /// value says nothing and yields `None` — the preset stands. A field
    /// that differs is carried across.
    ///
    /// Concretely: `case_sensitive: true` was the old default and is
    /// dropped, which is what lets the fold-case default of issue #3212
    /// reach a workspace the user has opened before, while a whole-word or
    /// regex search they set up survives, as does a deliberate
    /// `case_sensitive: false`. Unlike the old `sift_legacy`, this needs
    /// no seed: a field with no evidence simply has no opinion, rather
    /// than being resolved against the preset here.
    pub fn legacy_overrides(&self) -> SearchOverrides {
        SearchOverrides::between(
            &crate::config::SearchConfig {
                case_sensitive: LEGACY_SEARCH_DEFAULTS.case_sensitive,
                whole_word: LEGACY_SEARCH_DEFAULTS.whole_word,
                regex: LEGACY_SEARCH_DEFAULTS.use_regex,
                confirm_each: LEGACY_SEARCH_DEFAULTS.confirm_each,
            },
            self,
        )
    }
}

/// Serialized bookmark (file path + byte offset)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SerializedBookmark {
    /// File path (relative to working_dir)
    pub file_path: PathBuf,
    /// Byte offset position in the file
    pub position: usize,
}

/// Reference to an open tab (file path, terminal index, or unnamed buffer)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum SerializedTabRef {
    File(PathBuf),
    Terminal(usize),
    /// An unnamed buffer identified by its recovery ID
    Unnamed(String),
}

/// Persisted metadata for a terminal workspace
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SerializedTerminalWorkspace {
    pub terminal_index: usize,
    pub cwd: Option<PathBuf>,
    pub shell: String,
    pub cols: u16,
    pub rows: u16,
    pub log_path: PathBuf,
    pub backing_path: PathBuf,
    /// Argv this terminal was spawned with (e.g. an Orchestrator agent
    /// command), or `None` for a plain shell. Persisted so a restored
    /// session re-runs its agent instead of coming back as a bare shell —
    /// the live PTY is ephemeral and isn't otherwise reproducible. Absent
    /// in workspaces written before this field existed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub command: Option<Vec<String>>,
    /// Agent-resume spec: how to *rejoin* this terminal's agent session on
    /// restore, as opposed to re-running its launch `command`. The
    /// Orchestrator sets this so a session launched with
    /// `claude --session-id <id>` resumes via `claude --resume <id>` (or
    /// `claude --continue`). When present and resume is enabled, restore
    /// runs this argv instead of `command`; otherwise it falls back to
    /// `command`. Absent in older workspaces and for plain terminals.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub agent_resume: Option<AgentResume>,
    /// Set when this terminal's process had already quit at save time.
    ///
    /// Restore then brings the buffer back as read-only scrollback with the
    /// restart offer re-armed, rather than respawning: the user closed the
    /// editor on a *finished* process, and silently re-running it — spending
    /// agent tokens on a conversation they were done with — is not what
    /// "restore my workspace" should mean. The restart is one click away
    /// either way. Absent for live terminals and in older workspaces.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exited: Option<ExitedTerminalState>,
    /// The tab's explicit title (`claude`, `npm`, a plugin-supplied name),
    /// when it had one. Without this a restored agent tab falls back to
    /// foreground-process auto-naming and reads `node` / `bash` — or plain
    /// `*Terminal N*` once the process has exited and there is no foreground
    /// to read. Absent for tabs that were auto-named to begin with, which
    /// re-derive their name the same way after restore.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    /// The name an *auto-named* tab last carried (`bash`, or
    /// `bash — user@host: ~/dir`), for a terminal whose process had already
    /// quit at save time.
    ///
    /// An auto-named tab re-derives its name from its foreground process, so
    /// it normally needs nothing persisted — but a terminal restored *dead*
    /// has no process to read, and fell back to `*Terminal N*`, which also
    /// makes two dead terminals indistinguishable (#3074). This is that name,
    /// kept so the restored tab reads as it did before the restart.
    ///
    /// Deliberately not `title`: that one means "explicitly titled" and opts
    /// the tab out of auto-naming for good, so a restart would never pick its
    /// name back up from the reborn process. Absent for explicitly-titled
    /// tabs, for live terminals (they re-derive), and in older workspaces.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub auto_title: Option<String>,
    /// Whether this terminal's child was granted editor control — the
    /// Orchestrator's `allowScript`, which stamps a `FRESH_CMD_TOKEN`
    /// capability token into the agent's environment.
    ///
    /// Only the *grant* is persisted, never the token: the token table is
    /// in-memory and process-global, so the string this terminal carried in a
    /// previous run means nothing to the run that restores it. Restore mints a
    /// fresh token bound to the restored window (see
    /// `Window::remint_terminal_script_env`); without this flag a restored
    /// agent came back unable to drive the editor at all. Absent for plain
    /// terminals and in workspaces written before this field existed — which
    /// read back as `false`, i.e. no grant, the safe direction.
    #[serde(default, skip_serializing_if = "is_false")]
    pub script_access: bool,
    /// What a program in this terminal reported for resuming it (OSC 7577,
    /// e.g. `nvim -S <session>`). Restore runs it instead of the shell.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub program_resume: Option<crate::services::program_resume::ResumeRecord>,
}

/// `skip_serializing_if` helper: keeps the default-`false` capability flag out
/// of the JSON for the overwhelming majority of terminals that never had it.
fn is_false(v: &bool) -> bool {
    !*v
}

/// The saved state of a terminal whose process had quit before the editor did.
/// A struct rather than a bare bool so it can carry more of the dead process's
/// story later (signal, duration, …) without a breaking schema change.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExitedTerminalState {
    /// Wait-status exit code, when the platform reported one. Drives the
    /// `(exit N)` suffix on the restored restart indicator.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exit_code: Option<i32>,
}

/// How to rejoin a terminal's agent conversation on restore. A struct (not a
/// bare argv) so it can grow — e.g. an env overlay for per-session config
/// isolation, or a capture-provenance / policy field — without a breaking
/// schema change.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AgentResume {
    /// Resolved resume argv, with any session id already substituted into
    /// its own array slot (never a shell string). Run through the active
    /// authority's terminal wrapper, exactly like a launch command.
    pub argv: Vec<String>,
    /// The path whose existence means `argv` has a conversation to rejoin
    /// (`CreateWindowWithTerminalOptions::resume_requires`), carried so a
    /// restore can tell a conversation from none: a terminal whose agent
    /// quit before one began is restored from its launch command instead.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub requires: Option<PathBuf>,
    /// Starts the agent afresh, when its conversation is not to be resumed
    /// (`CreateWindowWithTerminalOptions::relaunch`). Absent in workspaces
    /// written before this field existed, which re-run the launch command.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub relaunch: Option<Vec<String>>,
}

impl AgentResume {
    /// From a launcher's options; `None` without a resume argv.
    pub fn from_options(
        resume: Option<Vec<String>>,
        requires: Option<String>,
        relaunch: Option<Vec<String>>,
    ) -> Option<Self> {
        Some(Self {
            argv: resume.filter(|argv| !argv.is_empty())?,
            requires: requires.filter(|p| !p.is_empty()).map(PathBuf::from),
            relaunch: relaunch.filter(|argv| !argv.is_empty()),
        })
    }
}

// ============================================================================
// Global file state persistence (per-file, not per-project)
// ============================================================================

/// Individual file state stored in its own file
///
/// Each source file's scroll/cursor state is stored in a separate JSON file
/// at `$XDG_DATA_HOME/fresh/file_states/{encoded_path}.json`.
/// This allows concurrent editors to safely update different files without
/// conflicts.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PersistedFileState {
    /// Schema version for future migrations
    pub version: u32,

    /// The file state (cursor, scroll, etc.)
    pub state: SerializedFileState,

    /// Timestamp when last saved (Unix epoch seconds)
    pub saved_at: u64,
}

impl PersistedFileState {
    fn new(state: SerializedFileState) -> Self {
        Self {
            version: FILE_WORKSPACE_VERSION,
            state,
            saved_at: SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap_or_default()
                .as_secs(),
        }
    }
}

/// True when `path` matches one of the `editor.ephemeral_file_patterns`
/// entries — files rewritten behind the editor's back, git's scratch files
/// (`.git/COMMIT_EDITMSG`, `MERGE_MSG`, …) by default. Their persisted byte
/// offsets are stale by the time they would be restored (#2761), so such
/// files are skipped on save *and* on load; the load side also neutralizes
/// state written before this gate existed.
pub fn is_ephemeral_file(path: &Path, patterns: &[String]) -> bool {
    crate::primitives::glob_match::matches_any_entry(patterns, path)
}

/// Per-file workspace storage for scroll/cursor positions
///
/// Unlike project workspaces which store file states relative to a working directory,
/// this stores file states by machine and absolute path so they persist across projects.
/// This means opening the same file from different projects (or without a project)
/// will restore the same scroll/cursor position.
///
/// Each file's state is stored in a separate JSON file at
/// `$XDG_DATA_HOME/fresh/file_states/{encoded_path}.json` to avoid conflicts
/// between concurrent editors, another machine's in a folder of its own
/// there. States are loaded lazily when opening files
/// and saved immediately when closing files or saving the workspace.
pub struct PersistedFileWorkspace;

impl PersistedFileWorkspace {
    /// The directory for file state files under the data directory `data_dir`.
    fn states_dir_in(data_dir: &Path) -> PathBuf {
        data_dir.join("file_states")
    }

    /// The state file path for a source file on `machine`, under the data
    /// directory `data_dir`; none for a machine nothing is kept for
    /// ([`Machine::is_named_for_good`]).
    fn state_file_path_in(
        data_dir: &Path,
        machine: &Machine,
        source_path: &Path,
    ) -> Option<PathBuf> {
        if !machine.is_named_for_good() {
            return None;
        }
        let states = Self::states_dir_in(data_dir);
        let (dir, canonical) = match machine {
            Machine::ThisComputer => {
                let canonical = source_path.canonical();
                (states, canonical.unwrap_or_else(|_| source_path.into()))
            }
            machine => {
                let name = serde_json::json!(machine).to_string();
                let name = workspace_root_key(&encode_path_for_filename(Path::new(&name)), "");
                (states.join(name), source_path.into())
            }
        };
        // A deep path's encoding can pass `NAME_MAX` (#3787): such a name is
        // folded as a workspace file's root is. Every name that fits keeps its
        // exact spelling, and one that doesn't could never have been saved,
        // so this one key finds both what older releases wrote and new files.
        let encoded = encode_path_for_filename(&canonical);
        let filename = format!("{}.json", workspace_root_key(&encoded, ".json"));
        Some(dir.join(filename))
    }

    /// Load the state for the file at an absolute path on `machine` (from disk).
    /// `ephemeral_patterns` is `editor.ephemeral_file_patterns`.
    pub fn load(
        machine: &Machine,
        path: &Path,
        ephemeral_patterns: &[String],
    ) -> Option<SerializedFileState> {
        Self::load_in(&get_data_dir().ok()?, machine, path, ephemeral_patterns)
    }

    /// [`Self::load`] from the data directory `data_dir` (the workspace
    /// server's, which is the editor's on its machine).
    pub fn load_in(
        data_dir: &Path,
        machine: &Machine,
        path: &Path,
        ephemeral_patterns: &[String],
    ) -> Option<SerializedFileState> {
        // Never restore state an older build may have persisted (#2761).
        if is_ephemeral_file(path, ephemeral_patterns) {
            return None;
        }
        Self::read_state(&Self::state_file_path_in(data_dir, machine, path)?)
    }

    /// The state kept in the file `state_path` (none there, unreadable, or
    /// of a newer version: none).
    fn read_state(state_path: &Path) -> Option<SerializedFileState> {
        if !state_path.exists() {
            return None;
        }

        let content = match std::fs::read_to_string(state_path) {
            Ok(c) => c,
            Err(_) => return None,
        };

        let persisted: PersistedFileState = match serde_json::from_str(&content) {
            Ok(p) => p,
            Err(_) => return None,
        };

        // Check version compatibility
        if persisted.version > FILE_WORKSPACE_VERSION {
            return None;
        }

        Some(persisted.state)
    }

    /// Save the state for the file at an absolute path on `machine` (to disk,
    /// atomic write). `ephemeral_patterns` is `editor.ephemeral_file_patterns`.
    pub fn save(
        machine: &Machine,
        path: &Path,
        state: SerializedFileState,
        ephemeral_patterns: &[String],
    ) {
        let saved = get_data_dir()
            .and_then(|dir| Self::save_in(&dir, machine, path, state, ephemeral_patterns));
        match saved {
            Ok(()) => tracing::trace!("File state saved for {:?}", path),
            Err(e) => tracing::warn!("Failed to save file state for {:?}: {}", path, e),
        }
    }

    /// [`Self::save`] into the data directory `data_dir`, saying why it
    /// could not be written. An ephemeral file's state is not kept (`Ok`),
    /// nor one on a machine nothing is kept for.
    pub fn save_in(
        data_dir: &Path,
        machine: &Machine,
        path: &Path,
        state: SerializedFileState,
        ephemeral_patterns: &[String],
    ) -> io::Result<()> {
        if is_ephemeral_file(path, ephemeral_patterns) {
            return Ok(());
        }
        match Self::state_file_path_in(data_dir, machine, path) {
            Some(file) => Self::write_state(&file, state),
            None => Ok(()),
        }
    }

    /// Keep `state` in the file `state_path`, atomically.
    fn write_state(state_path: &Path, state: SerializedFileState) -> io::Result<()> {
        // Ensure directory exists
        if let Some(parent) = state_path.parent() {
            std::fs::create_dir_all(parent)?;
        }

        let persisted = PersistedFileState::new(state);
        let content = serde_json::to_string_pretty(&persisted)?;

        // Write atomically: temp file + rename
        let temp_path = state_path.with_extension("json.tmp");
        let mut file = std::fs::File::create(&temp_path)?;
        file.write_all(content.as_bytes())?;
        file.sync_all()?;
        std::fs::rename(&temp_path, state_path)
    }

    /// The state file of the unnamed buffer whose unsaved text is kept in
    /// recovery entry `recovery_id`, under the data directory `data_dir`:
    /// named by the key a workspace keeps an unnamed buffer's state under
    /// ([`unnamed_state_key`]).
    fn unnamed_state_file_in(data_dir: &Path, recovery_id: &str) -> PathBuf {
        let key = unnamed_state_key(recovery_id);
        Self::states_dir_in(data_dir).join(format!("{}.json", key.display()))
    }

    /// The state kept for the unnamed buffer of recovery entry
    /// `recovery_id` (an untitled document of the workspace server, which
    /// no workspace file lists), from the data directory `data_dir`.
    pub fn load_unnamed_in(data_dir: &Path, recovery_id: &str) -> Option<SerializedFileState> {
        Self::read_state(&Self::unnamed_state_file_in(data_dir, recovery_id))
    }

    /// Keep `state` for the unnamed buffer of recovery entry
    /// `recovery_id`, in the data directory `data_dir`.
    pub fn save_unnamed_in(
        data_dir: &Path,
        recovery_id: &str,
        state: SerializedFileState,
    ) -> io::Result<()> {
        Self::write_state(&Self::unnamed_state_file_in(data_dir, recovery_id), state)
    }

    /// Forget the state kept for the unnamed buffer of recovery entry
    /// `recovery_id` (its unsaved text was saved or given up), in the data
    /// directory `data_dir`. None kept is no error.
    pub fn remove_unnamed_in(data_dir: &Path, recovery_id: &str) -> io::Result<()> {
        match std::fs::remove_file(Self::unnamed_state_file_in(data_dir, recovery_id)) {
            Err(e) if e.kind() != io::ErrorKind::NotFound => Err(e),
            _ => Ok(()),
        }
    }
}

/// What an unnamed buffer's state is kept under in a workspace's
/// `file_states` (and, for the workspace server's untitled documents, in
/// the per-file store): its recovery entry's id, as no path names it.
pub fn unnamed_state_key(recovery_id: &str) -> PathBuf {
    PathBuf::from(format!("{UNNAMED_STATE_PREFIX}{recovery_id}"))
}

/// The recovery id of the unnamed buffer whose state `key` names
/// ([`unnamed_state_key`]); none for a file's key.
pub fn unnamed_state_recovery_id(key: &str) -> Option<&str> {
    key.strip_prefix(UNNAMED_STATE_PREFIX)
}

const UNNAMED_STATE_PREFIX: &str = "__unnamed__";

// ============================================================================
// Workspace file management
// ============================================================================

/// Get the workspaces directory
pub fn get_workspaces_dir() -> io::Result<PathBuf> {
    Ok(get_data_dir()?.join("workspaces"))
}

// The encoder lives in `fresh-editor-core` (`config_io` needs it to name
// per-workspace config files); re-exported here so the old path resolves.
pub use fresh_editor_core::path_encode::encode_path_for_filename;

/// Decode a filename back to the original path (for debugging/tooling)
#[allow(dead_code)]
pub fn decode_filename_to_path(encoded: &str) -> Option<PathBuf> {
    if encoded == "root" {
        return Some(PathBuf::from("/"));
    }
    // A name the encoder had to fold to fit `NAME_MAX` keeps only the head of
    // the path plus a digest, so there is no path to give back. The encoder
    // can never emit a literal `~` (a real one becomes `%7E`), which is what
    // makes its presence a reliable answer rather than a guess. Callers
    // already handle `None` by falling back to the name itself.
    if encoded.contains('~') {
        return None;
    }

    let mut result = String::with_capacity(encoded.len() + 1);
    // Re-add leading slash that was stripped during encoding
    result.push('/');

    let mut chars = encoded.chars().peekable();

    while let Some(c) = chars.next() {
        if c == '%' {
            // Read two hex digits
            let hex: String = chars.by_ref().take(2).collect();
            if hex.len() == 2 {
                if let Ok(byte) = u8::from_str_radix(&hex, 16) {
                    result.push(byte as char);
                }
            }
        } else if c == '_' {
            result.push('/');
        } else {
            result.push(c);
        }
    }

    Some(PathBuf::from(result))
}

/// The filesystem's limit on one file name (`NAME_MAX`).
const MAX_FILE_NAME_LEN: usize = 255;

/// Longest id [`generate_stable_id`] can mint: `ws-`, 128-bit nanoseconds and
/// a 64-bit sequence number in hex.
const MAX_STABLE_ID_LEN: usize = 3 + 32 + 1 + 16;

/// What [`Workspace::save`] adds to the name for its temp file
/// (`….json` → `….json.tmp`), which has to fit as well.
const SAVE_TEMP_EXTRA_LEN: usize = ".tmp".len();

/// What a workspace file name keeps of its root when the whole encoding
/// doesn't fit: room for `.<longest id>.json` and the temp suffix after it,
/// so every workspace of one long root shares a single prefix whatever its id.
const FOLDED_ROOT_KEY_LEN: usize =
    MAX_FILE_NAME_LEN - SAVE_TEMP_EXTRA_LEN - 1 - MAX_STABLE_ID_LEN - ".json".len();

/// The root part of a workspace file name, for a name ending in `suffix`.
///
/// The encoded root is used whole whenever the name (and its save temp
/// file) fits — which is every name an earlier release could have saved, so
/// existing workspace files keep loading. Only a name that would exceed
/// `NAME_MAX` (deep worktree paths, whose own name already embeds the repo
/// path) gets the folded `<head>~<hash>` key instead; before, saving it failed
/// with "File name too long" and the workspace was lost on restart (#3787).
fn workspace_root_key(encoded: &str, suffix: &str) -> String {
    if encoded.len() + suffix.len() + SAVE_TEMP_EXTRA_LEN <= MAX_FILE_NAME_LEN {
        encoded.to_string()
    } else {
        folded_root_key(encoded)
    }
}

/// The folded form of [`workspace_root_key`].
fn folded_root_key(encoded: &str) -> String {
    fresh_editor_core::path_encode::fold_to_len(encoded, FOLDED_ROOT_KEY_LEN)
}

/// Every root key a workspace file for `encoded` can carry: the whole
/// encoding, and the folded one when it differs.
fn workspace_root_keys(encoded: &str) -> Vec<String> {
    let folded = folded_root_key(encoded);
    if folded == encoded {
        vec![encoded.to_string()]
    } else {
        vec![encoded.to_string(), folded]
    }
}

/// Legacy (pre-stable-id) workspace file path for a working directory:
/// the filename is the encoded canonical root. Still used as the write
/// fallback for snapshots without a `stable_id`, and by the one-time
/// `windows.json` migration. Reads must NOT assume this name — see
/// [`find_workspace_file_by_root`].
pub fn get_workspace_path(working_dir: &Path) -> io::Result<PathBuf> {
    let canonical = working_dir
        .canonical()
        .unwrap_or_else(|_| working_dir.to_path_buf());
    let encoded = encode_path_for_filename(&canonical);
    let filename = format!("{}.json", workspace_root_key(&encoded, ".json"));
    Ok(get_workspaces_dir()?.join(filename))
}

/// Make a stable id filename-safe. The minted alphabet (`ws-<hex>-<hex>`)
/// already is; this is a defensive net so a hand-edited file can never
/// smuggle path separators or dots into a workspace filename (dots are the
/// root/id delimiter — see [`workspace_path_for`]).
fn sanitize_stable_id(stable_id: &fresh_core::WindowId) -> String {
    stable_id
        .as_str()
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '-' || c == '_' {
                c
            } else {
                '_'
            }
        })
        .collect()
}

/// Workspace file path for a workspace with a durable id:
/// `workspaces/<encoded-root>.<stable_id>.json`.
///
/// The encoded root is a *locator index*, not the identity — lookup
/// prefilters on it without reading file contents, while `stable_id`
/// is what distinguishes the workspace (and, in the future, same-root
/// siblings). Content (`working_dir` inside the file) stays authoritative
/// wherever names collide.
pub fn workspace_path_for(
    working_dir: &Path,
    stable_id: &fresh_core::WindowId,
) -> io::Result<PathBuf> {
    Ok(workspace_path_in(
        &get_workspaces_dir()?,
        working_dir,
        stable_id,
    ))
}

/// [`workspace_path_for`] in the workspaces directory `dir`.
pub fn workspace_path_in(
    dir: &Path,
    working_dir: &Path,
    stable_id: &fresh_core::WindowId,
) -> PathBuf {
    let canonical = working_dir
        .canonical()
        .unwrap_or_else(|_| working_dir.to_path_buf());
    let encoded = encode_path_for_filename(&canonical);
    let suffix = format!(".{}.json", sanitize_stable_id(stable_id));
    let filename = format!("{}{suffix}", workspace_root_key(&encoded, &suffix));
    dir.join(filename)
}

/// The stable ids of the workspaces saved for `root`: read from the names
/// of its `<encoded root>.<id>.json` files (an id never holds a dot, which
/// keeps `/a`'s files apart from `/a.b`'s), plus the id recorded inside a
/// pre-stable-id `<encoded root>.json`. Recovery uses it to leave an entry
/// stamped for one of them to that workspace.
pub fn workspace_ids_for_root(root: &Path) -> std::collections::HashSet<fresh_core::WindowId> {
    let mut ids = std::collections::HashSet::new();
    let Ok(dir) = get_workspaces_dir() else {
        return ids;
    };
    let canonical = root.canonical().unwrap_or_else(|_| root.to_path_buf());
    let encoded = encode_path_for_filename(&canonical);
    let keys = workspace_root_keys(&encoded);
    let Ok(entries) = std::fs::read_dir(&dir) else {
        return ids;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        let Some(name) = name.to_str() else {
            continue;
        };
        for key in &keys {
            let Some(rest) = name
                .strip_prefix(key.as_str())
                .and_then(|rest| rest.strip_prefix('.'))
                .and_then(|rest| rest.strip_suffix(".json"))
            else {
                continue;
            };
            if !rest.is_empty() && !rest.contains('.') {
                ids.insert(fresh_core::WindowId::from_string(rest));
            }
        }
    }
    let legacy = dir.join(format!("{}.json", workspace_root_key(&encoded, ".json")));
    if let Some(id) = std::fs::read_to_string(legacy)
        .ok()
        .and_then(|content| serde_json::from_str::<serde_json::Value>(&content).ok())
        .and_then(|val| {
            val.get("stable_id")?
                .as_str()
                .map(fresh_core::WindowId::from_string)
        })
    {
        ids.insert(id);
    }
    ids
}

/// The unnamed buffers the saved workspaces on `root` other than `except`
/// place in their layouts, by recovery id: the unsaved work those
/// workspaces come back with, which another window on the root leaves to
/// them.
pub fn unnamed_refs_for_root(
    root: &Path,
    except: &fresh_core::WindowId,
) -> std::collections::HashSet<String> {
    let mut refs = std::collections::HashSet::new();
    for id in workspace_ids_for_root(root) {
        if &id == except {
            continue;
        }
        let Ok(path) = workspace_path_for(root, &id) else {
            continue;
        };
        if let Ok(Some(workspace)) = Workspace::load_from_path(&path, root) {
            refs.extend(workspace.unnamed_buffers.into_iter().map(|r| r.recovery_id));
        }
    }
    refs
}

/// The files the saved workspaces on `root` of `machine` other than `except` place in
/// their layouts, as absolute paths (canonical where the file exists): the
/// files whose unsaved work those workspaces come back with, which another
/// workspace on the root leaves to them, as it does their unnamed buffers
/// ([`unnamed_refs_for_root`]).
pub fn files_placed_for_root(
    root: &Path,
    machine: &Machine,
    except: &fresh_core::WindowId,
) -> std::collections::HashSet<PathBuf> {
    let canonical_root = root.canonical().unwrap_or_else(|_| root.to_path_buf());
    let mut files = std::collections::HashSet::new();
    for id in workspace_ids_for_root(root) {
        if &id == except {
            continue;
        }
        let Ok(path) = workspace_path_for(root, &id) else {
            continue;
        };
        let Ok(Some(workspace)) = Workspace::load_from_path(&path, root) else {
            continue;
        };
        if workspace.authority_spec.machine() != *machine {
            continue;
        }
        let tabs = workspace.split_states.values().flat_map(|split| {
            split
                .open_tabs
                .iter()
                .filter_map(|tab| match tab {
                    SerializedTabRef::File(file) => Some(file),
                    SerializedTabRef::Terminal(_) | SerializedTabRef::Unnamed(_) => None,
                })
                .chain(&split.open_files)
        });
        for file in tabs.chain(&workspace.external_files) {
            let file = canonical_root.join(file);
            files.insert(file.canonical().unwrap_or(file));
        }
    }
    files
}

/// The stable ids of every saved workspace, whatever its root, read from
/// the names of the `<encoded root>.<id>.json` files: an id never holds a
/// dot, and an encoded root never ends in one. Recovery uses it to tell an
/// entry stamped for some other project's workspace from one whose
/// workspace was never saved.
pub fn all_workspace_ids() -> std::collections::HashSet<fresh_core::WindowId> {
    let mut ids = std::collections::HashSet::new();
    let Ok(entries) = get_workspaces_dir().and_then(std::fs::read_dir) else {
        return ids;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        let Some(stem) = name.to_str().and_then(|n| n.strip_suffix(".json")) else {
            continue;
        };
        if let Some((_, id)) = stem.rsplit_once('.') {
            if !id.is_empty() {
                ids.insert(fresh_core::WindowId::from_string(id));
            }
        }
    }
    ids
}

/// Identity fields of a candidate workspace file for one directory.
struct WorkspaceFileIdentity {
    path: PathBuf,
    saved_at: u64,
    stable_id: Option<fresh_core::WindowId>,
    /// The machine its folder is on; none when its backend can't be read.
    machine: Option<Machine>,
}

/// All workspace files claiming `working_dir`: the legacy root-keyed name
/// plus every `<encoded-root>.<id>.json` sibling. Filenames are only a
/// prefilter — an encoded root can be a prefix of another's (e.g. `/a`
/// vs `/a.b`), so each candidate's recorded `working_dir` is verified
/// before it counts. Unparseable files are skipped (a torn write just
/// means "not a workspace").
fn candidate_files_for_root(working_dir: &Path) -> io::Result<Vec<WorkspaceFileIdentity>> {
    candidate_files_in(&get_workspaces_dir()?, working_dir)
}

/// [`candidate_files_for_root`] in the workspaces directory `dir`.
fn candidate_files_in(dir: &Path, working_dir: &Path) -> io::Result<Vec<WorkspaceFileIdentity>> {
    let target = working_dir
        .canonical()
        .unwrap_or_else(|_| working_dir.to_path_buf());
    let encoded = encode_path_for_filename(&target);
    let legacy_name = format!("{}.json", workspace_root_key(&encoded, ".json"));
    let id_prefixes: Vec<String> = workspace_root_keys(&encoded)
        .into_iter()
        .map(|key| format!("{key}."))
        .collect();

    let entries = match std::fs::read_dir(dir) {
        Ok(e) => e,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
        Err(e) => return Err(e),
    };
    let mut found = Vec::new();
    for entry in entries.flatten() {
        let name = entry.file_name();
        let Some(name) = name.to_str() else {
            continue;
        };
        if name != legacy_name
            && !(id_prefixes.iter().any(|p| name.starts_with(p.as_str()))
                && name.ends_with(".json"))
        {
            continue;
        }
        let path = entry.path();
        let Ok(content) = std::fs::read_to_string(&path) else {
            continue;
        };
        let Ok(val) = serde_json::from_str::<serde_json::Value>(&content) else {
            // A name-matching file that won't parse is a corrupt (or
            // foreign) workspace snapshot. It's dropped from the candidate
            // set — `load` then reports "no session" and the editor starts
            // fresh rather than erroring — but surface it, or a damaged sole
            // workspace file vanishes into a silent empty start with no clue
            // why the layout was lost.
            tracing::warn!(
                "Ignoring unparseable workspace file {:?} while resolving {:?}",
                path,
                working_dir
            );
            // Move it out of the way, keeping every byte under a new name.
            // Left where it is, it is a file this directory can never use
            // again and never stops finding: the window takes a fresh
            // identity and saves beside it, so each damaged start leaves
            // another dead file claiming the same root. Renaming is also
            // what lets a reader tell the live workspace from the wreckage.
            let aside = path.with_extension("json.corrupt");
            match std::fs::rename(&path, &aside) {
                Ok(()) => tracing::warn!("Moved it aside to {:?}", aside),
                Err(e) => tracing::warn!("Could not move {:?} aside: {e}", path),
            }
            continue;
        };
        // Authoritative check: the file must itself claim this directory.
        let claimed = val
            .get("working_dir")
            .and_then(|v| v.as_str())
            .map(PathBuf::from);
        let Some(claimed) = claimed else {
            continue;
        };
        // Compare canonical-to-canonical, but accept a verbatim raw match
        // too. A one-sided `canonicalize` failure (a symlink that resolves
        // for the lookup path but not for the stored string, or vice versa)
        // would otherwise leave one side canonical and the other raw and
        // drop a file whose recorded `working_dir` equals the lookup path
        // exactly — losing a valid saved session.
        let claimed_canonical = claimed.canonical().unwrap_or_else(|_| claimed.clone());
        if claimed_canonical != target && claimed != working_dir {
            continue;
        }
        found.push(WorkspaceFileIdentity {
            path,
            saved_at: val.get("saved_at").and_then(|v| v.as_u64()).unwrap_or(0),
            stable_id: val
                .get("stable_id")
                .and_then(|v| v.as_str())
                .map(fresh_core::WindowId::from_string),
            machine: match val.get("authority_spec") {
                None => Some(Machine::ThisComputer),
                Some(spec) => SessionAuthoritySpec::deserialize(spec)
                    .ok()
                    .map(|spec| spec.machine()),
            },
        });
    }
    Ok(found)
}

/// Ranking key used to arbitrate between multiple workspace files that
/// claim the same canonical root (a legacy root-keyed file plus its
/// re-keyed successor, mid-migration): the freshest snapshot wins —
/// highest `saved_at`, with a stable-id-bearing file breaking a
/// same-timestamp tie so a same-second migration can't resurrect the
/// pre-migration id-less copy.
///
/// This is the single source of truth for that rule. Boot-time session
/// discovery (`registry::discover_sessions`) and the
/// per-root read chokepoint ([`find_workspace_file_by_root`]) feed the two
/// separate `stable_id` adoption sites, and MUST rank identically — if they
/// disagreed on which file is authoritative for a root, a window could adopt
/// one identity at boot and a different one at materialize. Keep both callers
/// routed through here.
pub fn workspace_freshness_rank(saved_at: u64, has_stable_id: bool) -> (u64, bool) {
    (saved_at, has_stable_id)
}

/// Find the workspace file for `working_dir`. When more than one file
/// claims the directory the freshest snapshot wins — see
/// [`workspace_freshness_rank`].
pub fn find_workspace_file_by_root(working_dir: &Path) -> io::Result<Option<PathBuf>> {
    freshest_file_for_root(working_dir, None)
}

/// [`find_workspace_file_by_root`]; with `machine`, only of its folder: the
/// same path on another is another folder (#4090).
fn freshest_file_for_root(
    working_dir: &Path,
    machine: Option<&Machine>,
) -> io::Result<Option<PathBuf>> {
    let mut best: Option<WorkspaceFileIdentity> = None;
    for ident in candidate_files_for_root(working_dir)? {
        if machine.is_some() && machine != ident.machine.as_ref() {
            continue;
        }
        let newer = match &best {
            None => true,
            Some(b) => {
                workspace_freshness_rank(ident.saved_at, ident.stable_id.is_some())
                    > workspace_freshness_rank(b.saved_at, b.stable_id.is_some())
            }
        };
        if newer {
            best = Some(ident);
        }
    }
    Ok(best.map(|b| b.path))
}

/// Workspace error types
#[derive(Debug)]
pub enum WorkspaceError {
    Io(anyhow::Error),
    Json(serde_json::Error),
    WorkdirMismatch { expected: PathBuf, found: PathBuf },
    VersionTooNew { version: u32, max_supported: u32 },
}

impl std::fmt::Display for WorkspaceError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Io(e) => write!(f, "Workspace error: {}", e),
            Self::Json(e) => write!(f, "JSON error: {}", e),
            Self::WorkdirMismatch { expected, found } => {
                write!(
                    f,
                    "Working directory mismatch: expected {:?}, found {:?}",
                    expected, found
                )
            }
            WorkspaceError::VersionTooNew {
                version,
                max_supported,
            } => {
                write!(
                    f,
                    "Workspace version {} is newer than supported (max: {})",
                    version, max_supported
                )
            }
        }
    }
}

impl std::error::Error for WorkspaceError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io(e) => e.source(),
            Self::Json(e) => Some(e),
            _ => None,
        }
    }
}

impl From<io::Error> for WorkspaceError {
    fn from(e: io::Error) -> Self {
        WorkspaceError::Io(e.into())
    }
}

impl From<anyhow::Error> for WorkspaceError {
    fn from(e: anyhow::Error) -> Self {
        WorkspaceError::Io(e)
    }
}

impl From<serde_json::Error> for WorkspaceError {
    fn from(e: serde_json::Error) -> Self {
        WorkspaceError::Json(e)
    }
}

impl Workspace {
    /// Load workspace for a working directory (if exists).
    ///
    /// Resolution goes by the `working_dir` recorded inside each workspace
    /// file (filenames are stable-id-keyed; legacy files are root-keyed) —
    /// see [`find_workspace_file_by_root`].
    pub fn load(working_dir: &Path) -> Result<Option<Workspace>, WorkspaceError> {
        Self::load_freshest(working_dir, None)
    }

    /// [`Self::load`]; with `machine`, for a window on its folder: a
    /// workspace at the same path on another is not its own.
    pub(crate) fn load_freshest(
        working_dir: &Path,
        machine: Option<&Machine>,
    ) -> Result<Option<Workspace>, WorkspaceError> {
        let Some(path) = freshest_file_for_root(working_dir, machine)? else {
            tracing::debug!("No workspace file found for {:?}", working_dir);
            return Ok(None);
        };
        Self::load_from_path(&path, working_dir)
    }

    /// Load the workspace with a specific durable identity at `working_dir`
    /// (`workspaces/<encoded-root>.<stable_id>.json`). Unlike [`Self::load`],
    /// which resolves the freshest file for a root, this targets one exact
    /// co-tenant — the way each window restores *its own* persisted layout when
    /// several workspaces share a root. Falls back to the root-keyed lookup
    /// when the id-keyed file is absent (a legacy snapshot the window adopts):
    /// one of the folder on `machine`.
    pub fn load_by_id(
        working_dir: &Path,
        stable_id: &fresh_core::WindowId,
        machine: &Machine,
    ) -> Result<Option<Workspace>, WorkspaceError> {
        let path = workspace_path_for(working_dir, stable_id)?;
        if path.exists() {
            return Self::load_from_path(&path, working_dir);
        }
        // No id-keyed file yet: the window may be adopting a legacy root-keyed
        // snapshot (its next save re-keys it under this id).
        Self::load_freshest(working_dir, Some(machine))
    }

    /// Read, parse, and validate a workspace file at `path`, checking it
    /// claims `expected_working_dir` and isn't from a newer schema.
    fn load_from_path(
        path: &Path,
        expected_working_dir: &Path,
    ) -> Result<Option<Workspace>, WorkspaceError> {
        if !path.exists() {
            tracing::debug!("Workspace file does not exist: {:?}", path);
            return Ok(None);
        }

        tracing::debug!("Loading workspace from {:?}", path);
        let content = std::fs::read_to_string(path)?;
        let workspace: Workspace = serde_json::from_str(&content)?;

        tracing::debug!(
            "Loaded workspace: version={}, split_states={}, active_split={}",
            workspace.version,
            workspace.split_states.len(),
            workspace.active_split_id
        );

        // Validate working_dir matches (canonicalize both for comparison)
        let expected = expected_working_dir
            .canonical()
            .unwrap_or_else(|_| expected_working_dir.to_path_buf());
        let found = workspace
            .working_dir
            .canonical()
            .unwrap_or_else(|_| workspace.working_dir.clone());

        if expected != found {
            tracing::warn!(
                "Workspace working_dir mismatch: expected {:?}, found {:?}",
                expected,
                found
            );
            return Err(WorkspaceError::WorkdirMismatch { expected, found });
        }

        // Check version compatibility
        if workspace.version > WORKSPACE_VERSION {
            tracing::warn!(
                "Workspace version {} is newer than supported {}",
                workspace.version,
                WORKSPACE_VERSION
            );
            return Err(WorkspaceError::VersionTooNew {
                version: workspace.version,
                max_supported: WORKSPACE_VERSION,
            });
        }

        Ok(Some(workspace))
    }

    /// `true` when this workspace snapshot doesn't reference any
    /// real buffer content — every split's open_tabs is empty, and
    /// there are no terminals, no unnamed buffers, and no external
    /// files. Virtual buffers (Dashboard, plugin scratch buffers)
    /// are stripped during serialisation, so a Dashboard-only quit
    /// produces a snapshot that looks identical to a truly empty
    /// one. Used by `save_workspace` to refuse to clobber a real
    /// on-disk workspace with such a snapshot.
    pub fn has_no_real_content(&self) -> bool {
        self.terminals.is_empty()
            && self.external_files.is_empty()
            && self.unnamed_buffers.is_empty()
            && self.split_states.values().all(|s| s.open_tabs.is_empty())
    }

    /// `true` when this snapshot has no file/unnamed content that a
    /// Dashboard-only quit should preserve. Unlike [`Self::has_no_real_content`],
    /// terminals do NOT count as preservable: a terminal is live runtime
    /// state, so once the user closes it the on-disk entry is stale and must
    /// not block `save_workspace` from writing the now-empty snapshot (which
    /// would otherwise resurrect the closed terminal on the next restart).
    pub fn has_no_preservable_content(&self) -> bool {
        self.external_files.is_empty()
            && self.unnamed_buffers.is_empty()
            && self.split_states.values().all(|s| {
                s.open_tabs
                    .iter()
                    .all(|t| matches!(t, SerializedTabRef::Terminal(_)))
            })
    }

    /// Save workspace to file using atomic write (temp file + rename)
    ///
    /// This ensures the workspace file is never left in a corrupted state:
    /// 1. Write to a temporary file in the same directory
    /// 2. Sync to disk (fsync)
    /// 3. Atomically rename to the final path
    pub fn save(&self) -> Result<(), WorkspaceError> {
        // Storage is keyed by the durable workspace id (with the encoded
        // root as a filename-level locator); only snapshots that never
        // passed through a `Window` (no `stable_id`) fall back to the
        // legacy root-derived name.
        let path = match &self.stable_id {
            Some(id) => workspace_path_for(&self.working_dir, id)?,
            None => get_workspace_path(&self.working_dir)?,
        };
        tracing::debug!("Saving workspace to {:?}", path);

        // Ensure directory exists
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)?;
        }

        // The server's part of the file (`registry`: the dock folder, pin,
        // times, agents and trust it keeps) stays as the server wrote it.
        let layout = match serde_json::to_value(self)? {
            serde_json::Value::Object(o) => o,
            _ => serde_json::Map::new(),
        };
        crate::workspace_server::host::registry::update_file(
            &crate::model::filesystem::StdFileSystem,
            &path,
            |file| {
                let registry = file.remove("registry");
                *file = layout;
                if let Some(r) = registry {
                    file.insert("registry".into(), r);
                }
            },
        )?;
        tracing::info!("Workspace saved to {:?}", path);

        // Migration completion: retire ONLY the legacy root-keyed file this
        // window re-keyed away from. A rival `<root>.<otherid>.json` is NOT a
        // duplicate now — workspaces may co-tenant one root (a tab extracted
        // into its own window over the same project), each keyed by its own
        // durable id — so a sibling id-file is a live peer, not stale, and must
        // not be swept. The legacy id-less file has no such peer: it is the
        // single pre-migration snapshot, superseded the moment any id-keyed
        // file lands (write-new then delete-old, so a crash between leaves both
        // and lookup arbitration picks the newest). Best-effort; `NotFound`
        // (another co-tenant already retired it) is not an error.
        if self.stable_id.is_some() {
            if let Ok(legacy) = get_workspace_path(&self.working_dir) {
                if legacy != path && legacy.exists() {
                    tracing::info!(
                        "Retiring legacy workspace file {:?} (re-keyed to {:?})",
                        legacy,
                        path
                    );
                    if let Err(e) = std::fs::remove_file(&legacy) {
                        if e.kind() != io::ErrorKind::NotFound {
                            tracing::debug!("Could not retire legacy workspace file: {e}");
                        }
                    }
                }
            }
        }

        Ok(())
    }

    /// Delete *every* workspace file claiming a directory — every co-tenant
    /// identity plus any legacy root-keyed file. This is the whole-root
    /// teardown (the project directory itself is going away); to close a
    /// single session that shares its root with others, use
    /// [`Self::delete_by_id`] instead so its peers survive.
    ///
    /// Best-effort per file: a `NotFound` (another process — e.g. a
    /// concurrent checkpoint retiring the legacy file — unlinked it between
    /// our scan and our `remove_file`) is not an error, and any other
    /// per-file failure is recorded but does not abort the loop. Aborting on
    /// the first error was a resurrection bug: it could leave a snapshot
    /// behind for the next boot to rediscover. The first hard error (if any)
    /// is returned after every candidate has been attempted.
    pub fn delete(working_dir: &Path) -> Result<(), WorkspaceError> {
        Self::delete_in(&get_workspaces_dir()?, working_dir)
    }

    /// [`Self::delete`] in the workspaces directory `dir` (a registry's:
    /// the workspace server forgets a folder's workspaces with it).
    pub fn delete_in(dir: &Path, working_dir: &Path) -> Result<(), WorkspaceError> {
        let mut first_err: Option<io::Error> = None;
        for ident in candidate_files_in(dir, working_dir)? {
            if let Err(e) = std::fs::remove_file(&ident.path) {
                if e.kind() == io::ErrorKind::NotFound {
                    continue;
                }
                tracing::warn!("Failed to delete workspace file {:?}: {e}", ident.path);
                if first_err.is_none() {
                    first_err = Some(e);
                }
            }
        }
        match first_err {
            Some(e) => Err(e.into()),
            None => Ok(()),
        }
    }

    /// Delete a single workspace identity's file
    /// (`workspaces/<encoded-root>.<stable_id>.json`), leaving any co-tenant
    /// workspaces on the same root untouched. Used when one session is closed
    /// or killed. Best-effort: `NotFound` is success (already gone).
    pub fn delete_by_id(
        working_dir: &Path,
        stable_id: &fresh_core::WindowId,
    ) -> Result<(), WorkspaceError> {
        let path = workspace_path_for(working_dir, stable_id)?;
        match std::fs::remove_file(&path) {
            Ok(()) => Ok(()),
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(e) => Err(e.into()),
        }
    }

    /// Create a new workspace with current timestamp
    pub fn new(working_dir: PathBuf) -> Self {
        Self {
            version: WORKSPACE_VERSION,
            working_dir,
            split_layout: SerializedSplitNode::Leaf {
                file_path: None,
                split_id: 0,
                label: None,
                unnamed_recovery_id: None,
                role: None,
            },
            active_split_id: 0,
            split_states: HashMap::new(),
            config_overrides: WorkspaceConfigOverrides::default(),
            file_explorer: FileExplorerState::default(),
            histories: WorkspaceHistories::default(),
            search_overrides: None,
            legacy_search_options: None,
            bookmarks: HashMap::new(),
            closed_files: Vec::new(),
            terminals: Vec::new(),
            external_files: Vec::new(),
            read_only_files: Vec::new(),
            unnamed_buffers: Vec::new(),
            plugin_global_state: HashMap::new(),
            saved_at: SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap_or_default()
                .as_secs(),
            last_focused_at: None,
            label: None,
            session_plugin_state: HashMap::new(),
            authority_spec: crate::services::authority::SessionAuthoritySpec::Local,
            stable_id: None,
        }
    }

    /// Update the saved_at timestamp to now
    pub fn touch(&mut self) {
        self.saved_at = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_secs();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_workspace_path_percent_encoding() {
        // Test basic path encoding - readable with underscores for separators
        let encoded = encode_path_for_filename(Path::new("/home/user/project"));
        assert_eq!(encoded, "home_user_project");
        assert!(!encoded.contains('/')); // No slashes in encoded output

        // Round-trip: encode then decode should give original path
        let decoded = decode_filename_to_path(&encoded).unwrap();
        assert_eq!(decoded, PathBuf::from("/home/user/project"));

        // Different paths should give different encodings
        let path1 = get_workspace_path(Path::new("/home/user/project")).unwrap();
        let path2 = get_workspace_path(Path::new("/home/user/other")).unwrap();
        assert_ne!(path1, path2);

        // Same path should give same encoding
        let path1_again = get_workspace_path(Path::new("/home/user/project")).unwrap();
        assert_eq!(path1, path1_again);

        // Filename should end with .json and be readable
        let filename = path1.file_name().unwrap().to_str().unwrap();
        assert!(filename.ends_with(".json"));
        assert!(filename.starts_with("home_user_project"));
    }

    #[test]
    fn test_percent_encoding_edge_cases() {
        // Path with dashes (should pass through)
        let encoded = encode_path_for_filename(Path::new("/home/user/my-project"));
        assert_eq!(encoded, "home_user_my-project");

        // Path with spaces (percent-encoded)
        let encoded = encode_path_for_filename(Path::new("/home/user/my project"));
        assert_eq!(encoded, "home_user_my%20project");
        let decoded = decode_filename_to_path(&encoded).unwrap();
        assert_eq!(decoded, PathBuf::from("/home/user/my project"));

        // Path with underscores (percent-encoded to avoid collision with /)
        let encoded = encode_path_for_filename(Path::new("/home/user/my_project"));
        assert_eq!(encoded, "home_user_my%5Fproject");
        let decoded = decode_filename_to_path(&encoded).unwrap();
        assert_eq!(decoded, PathBuf::from("/home/user/my_project"));

        // Root path
        let encoded = encode_path_for_filename(Path::new("/"));
        assert_eq!(encoded, "root");
    }

    #[test]
    fn test_workspace_serialization() {
        let workspace = Workspace::new(PathBuf::from("/home/user/test"));
        let json = serde_json::to_string(&workspace).unwrap();
        let restored: Workspace = serde_json::from_str(&json).unwrap();

        assert_eq!(workspace.version, restored.version);
        assert_eq!(workspace.working_dir, restored.working_dir);
    }

    #[test]
    fn test_workspace_config_overrides_skip_none() {
        let overrides = WorkspaceConfigOverrides::default();
        let json = serde_json::to_string(&overrides).unwrap();

        // Empty overrides should serialize to empty object
        assert_eq!(json, "{}");
    }

    #[test]
    fn test_workspace_config_overrides_with_values() {
        let overrides = WorkspaceConfigOverrides {
            line_wrap: Some(false),
            ..Default::default()
        };
        let json = serde_json::to_string(&overrides).unwrap();

        assert!(json.contains("line_wrap"));
        assert!(!json.contains("line_numbers")); // None values skipped
    }

    #[test]
    fn test_split_layout_serialization() {
        // Create a nested split layout
        let layout = SerializedSplitNode::Split {
            direction: SerializedSplitDirection::Vertical,
            first: Box::new(SerializedSplitNode::Leaf {
                file_path: Some(PathBuf::from("src/main.rs")),
                split_id: 1,
                label: None,
                unnamed_recovery_id: None,
                role: None,
            }),
            second: Box::new(SerializedSplitNode::Leaf {
                file_path: Some(PathBuf::from("src/lib.rs")),
                split_id: 2,
                label: None,
                unnamed_recovery_id: None,
                role: None,
            }),
            ratio: 0.5,
            split_id: 0,
        };

        let json = serde_json::to_string(&layout).unwrap();
        let restored: SerializedSplitNode = serde_json::from_str(&json).unwrap();

        // Verify the restored layout matches
        match restored {
            SerializedSplitNode::Split {
                direction,
                ratio,
                split_id,
                ..
            } => {
                assert!(matches!(direction, SerializedSplitDirection::Vertical));
                assert_eq!(ratio, 0.5);
                assert_eq!(split_id, 0);
            }
            _ => panic!("Expected Split node"),
        }
    }

    #[test]
    fn test_file_state_serialization() {
        let file_state = SerializedFileState {
            cursor: SerializedCursor {
                position: 1234,
                anchor: Some(1000),
                sticky_column: 15,
            },
            additional_cursors: vec![SerializedCursor {
                position: 5000,
                anchor: None,
                sticky_column: 0,
            }],
            scroll: SerializedScroll {
                top_byte: 500,
                top_view_line_offset: 2,
                left_column: 10,
            },
            view_mode: SerializedViewMode::Source,
            compose_width: None,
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
            paragraph_direction: None,
            plugin_state: HashMap::new(),
            folds: Vec::new(),
        };

        let json = serde_json::to_string(&file_state).unwrap();
        let restored: SerializedFileState = serde_json::from_str(&json).unwrap();

        assert_eq!(restored.cursor.position, 1234);
        assert_eq!(restored.cursor.anchor, Some(1000));
        assert_eq!(restored.cursor.sticky_column, 15);
        assert_eq!(restored.additional_cursors.len(), 1);
        assert_eq!(restored.scroll.top_byte, 500);
        assert_eq!(restored.scroll.left_column, 10);
    }

    #[test]
    fn test_bookmark_serialization() {
        let mut bookmarks = HashMap::new();
        bookmarks.insert(
            'a',
            SerializedBookmark {
                file_path: PathBuf::from("src/main.rs"),
                position: 1234,
            },
        );
        bookmarks.insert(
            'b',
            SerializedBookmark {
                file_path: PathBuf::from("src/lib.rs"),
                position: 5678,
            },
        );

        let json = serde_json::to_string(&bookmarks).unwrap();
        let restored: HashMap<char, SerializedBookmark> = serde_json::from_str(&json).unwrap();

        assert_eq!(restored.len(), 2);
        assert_eq!(restored.get(&'a').unwrap().position, 1234);
        assert_eq!(
            restored.get(&'b').unwrap().file_path,
            PathBuf::from("src/lib.rs")
        );
    }

    #[test]
    fn test_search_options_serialization() {
        let options = SearchOptions {
            case_sensitive: true,
            whole_word: true,
            use_regex: false,
            confirm_each: true,
        };

        let json = serde_json::to_string(&options).unwrap();
        let restored: SearchOptions = serde_json::from_str(&json).unwrap();

        assert!(restored.case_sensitive);
        assert!(restored.whole_word);
        assert!(!restored.use_regex);
        assert!(restored.confirm_each);
    }

    /// Reading a superseded value, field by field: a field at the old
    /// default yields no opinion; anything else is carried across.
    ///
    /// `case_sensitive` is the field the whole design turns on. It was the
    /// old default, so `true` there is indistinguishable from "untouched"
    /// and must yield `None` — otherwise the fold-case default of issue
    /// #3212 reaches only workspaces nobody has ever opened. Its
    /// neighbours are the opposite case: discarding them would throw away
    /// information the file plainly carries.
    #[test]
    fn reading_a_legacy_value_keeps_only_what_it_is_evidence_for() {
        // Untouched by the user: every field at its old default, so the
        // file is evidence of nothing and every option defers.
        let untouched = LEGACY_SEARCH_DEFAULTS.legacy_overrides();
        assert!(
            untouched.is_empty(),
            "an untouched old file must claim nothing, `case_sensitive: true` included"
        );

        // Deliberately turned OFF: differs from the old default, so it is
        // carried across even though it happens to match today's preset.
        let case_off = SearchOptions {
            case_sensitive: false,
            ..LEGACY_SEARCH_DEFAULTS
        }
        .legacy_overrides();
        assert_eq!(case_off.case_sensitive, Some(false));

        // Each unambiguous toggle survives on its own, and — the point of
        // per-field overrides — without dragging its neighbours along.
        let word = SearchOptions {
            whole_word: true,
            ..LEGACY_SEARCH_DEFAULTS
        }
        .legacy_overrides();
        assert_eq!(
            word.whole_word,
            Some(true),
            "a whole-word search they set up"
        );
        assert_eq!(
            word.case_sensitive, None,
            "its ambiguous neighbour still has no opinion"
        );
        assert_eq!(word.use_regex, None);
        assert_eq!(word.confirm_each, None);

        assert_eq!(
            SearchOptions {
                use_regex: true,
                ..LEGACY_SEARCH_DEFAULTS
            }
            .legacy_overrides()
            .use_regex,
            Some(true)
        );
        assert_eq!(
            SearchOptions {
                confirm_each: true,
                ..LEGACY_SEARCH_DEFAULTS
            }
            .legacy_overrides()
            .confirm_each,
            Some(true)
        );
    }

    /// A workspace remembers the option its user changed and *only* that
    /// one, so a later `editor.search` change still reaches the rest.
    ///
    /// Persisting all four whenever one diverges is the trap the
    /// superseded key fell into: the three nobody touched would be frozen
    /// against every future config change, silently. `Action::QueryReplace`
    /// sets `confirm_each` programmatically and nothing clears it, so
    /// running that command once would have been enough to freeze a
    /// workspace's case sensitivity against the very default this all
    /// exists to deliver.
    #[test]
    fn a_workspace_remembers_only_the_options_that_left_the_preset() {
        let preset = crate::config::SearchConfig::default();

        // Query Replace has been run: confirm_each is on, nothing else
        // was touched.
        let after_query_replace = SearchOptions {
            confirm_each: true,
            ..SearchOptions::default()
        };
        let o = SearchOverrides::between(&preset, &after_query_replace);
        assert_eq!(o.confirm_each, Some(true));
        assert_eq!(
            (o.case_sensitive, o.whole_word, o.use_regex),
            (None, None, None),
            "the three untouched options must stay open to the preset"
        );

        // Nothing diverges at all: no key is written.
        assert!(SearchOverrides::between(&preset, &SearchOptions::default()).is_empty());

        // And a preset that is itself case-sensitive makes `true` the
        // unremarkable value and `false` the choice.
        let cs = crate::config::SearchConfig {
            case_sensitive: true,
            ..crate::config::SearchConfig::default()
        };
        assert_eq!(
            SearchOverrides::between(
                &cs,
                &SearchOptions {
                    case_sensitive: true,
                    ..SearchOptions::default()
                }
            )
            .case_sensitive,
            None
        );
        assert_eq!(
            SearchOverrides::between(&cs, &SearchOptions::default()).case_sensitive,
            Some(false)
        );
    }

    /// The superseded `search_options` key is read, but never as a
    /// wholesale choice: it survives into `legacy_search_options` for the
    /// restore to sift, and is never written back.
    ///
    /// Driven through the real `load_from_path`, because "serde reads the
    /// old name into the legacy field and skips it on write" is a property
    /// of the whole load path, not of a hand-built value.
    #[test]
    fn the_superseded_key_is_read_but_never_written() {
        let temp = std::env::temp_dir().join(format!(
            "fresh_search_overrides_test_{}",
            std::process::id()
        ));
        std::fs::create_dir_all(&temp).unwrap();
        let workspace_file = temp.join("workspace.json");

        let mut old = serde_json::to_value(Workspace::new(temp.clone())).unwrap();
        old.as_object_mut().unwrap().insert(
            "search_options".to_string(),
            serde_json::json!({
                "case_sensitive": true,
                "whole_word": true,
                "use_regex": false,
                "confirm_each": false,
            }),
        );
        std::fs::write(&workspace_file, serde_json::to_string(&old).unwrap()).unwrap();

        let loaded = Workspace::load_from_path(&workspace_file, &temp)
            .expect("an old file still loads — the version did not move")
            .expect("and is not empty");
        assert!(
            loaded.search_overrides.is_none(),
            "the old key is not an override on its own"
        );
        let legacy = loaded
            .legacy_search_options
            .as_ref()
            .expect("but it is read, so the restore can sift it");
        assert!(legacy.case_sensitive && legacy.whole_word);

        // And it is never written back, so it drops out of the file.
        let round_tripped = serde_json::to_value(&loaded).unwrap();
        assert!(
            !round_tripped
                .as_object()
                .unwrap()
                .contains_key("search_options"),
            "the superseded key must not be re-emitted"
        );

        std::fs::remove_dir_all(&temp).ok();
    }

    /// Nothing of its own to say serialises to nothing at all, so the key
    /// is absent rather than present-and-null — an older Fresh reading
    /// this file sees no `search_options` and falls back to its own
    /// defaults instead of tripping over an unexpected shape.
    #[test]
    fn a_workspace_with_no_override_writes_no_key() {
        let json = serde_json::to_value(Workspace::new(PathBuf::from("/home/user/proj"))).unwrap();
        assert!(
            !json.as_object().unwrap().contains_key("search_overrides"),
            "an absent override must not be written at all"
        );
    }

    #[test]
    fn test_full_workspace_round_trip() {
        let mut workspace = Workspace::new(PathBuf::from("/home/user/myproject"));

        // Configure split layout
        workspace.split_layout = SerializedSplitNode::Split {
            direction: SerializedSplitDirection::Horizontal,
            first: Box::new(SerializedSplitNode::Leaf {
                file_path: Some(PathBuf::from("README.md")),
                split_id: 1,
                label: None,
                unnamed_recovery_id: None,
                role: None,
            }),
            second: Box::new(SerializedSplitNode::Leaf {
                file_path: Some(PathBuf::from("Cargo.toml")),
                split_id: 2,
                label: None,
                unnamed_recovery_id: None,
                role: None,
            }),
            ratio: 0.6,
            split_id: 0,
        };
        workspace.active_split_id = 1;

        // Add split state
        workspace.split_states.insert(
            1,
            SerializedSplitViewState {
                open_tabs: vec![
                    SerializedTabRef::File(PathBuf::from("README.md")),
                    SerializedTabRef::File(PathBuf::from("src/lib.rs")),
                ],
                active_tab_index: Some(0),
                open_files: vec![PathBuf::from("README.md"), PathBuf::from("src/lib.rs")],
                active_file_index: 0,
                file_states: HashMap::new(),
            },
        );

        // Add bookmarks
        workspace.bookmarks.insert(
            'm',
            SerializedBookmark {
                file_path: PathBuf::from("src/main.rs"),
                position: 100,
            },
        );

        // Set search options
        workspace.search_overrides = Some(SearchOverrides {
            case_sensitive: Some(true),
            use_regex: Some(true),
            ..SearchOverrides::default()
        });

        // Serialize and deserialize
        let json = serde_json::to_string_pretty(&workspace).unwrap();
        let restored: Workspace = serde_json::from_str(&json).unwrap();

        // Verify everything matches
        assert_eq!(restored.version, WORKSPACE_VERSION);
        assert_eq!(restored.working_dir, PathBuf::from("/home/user/myproject"));
        assert_eq!(restored.active_split_id, 1);
        assert!(restored.bookmarks.contains_key(&'m'));
        let restored_options = restored.search_overrides.expect("saved search options");
        assert_eq!(restored_options.case_sensitive, Some(true));
        assert_eq!(restored_options.use_regex, Some(true));

        // Verify split state
        let split_state = restored.split_states.get(&1).unwrap();
        assert_eq!(split_state.open_files.len(), 2);
        assert_eq!(split_state.open_files[0], PathBuf::from("README.md"));
    }

    /// Point the workspace store at a temp dir for this thread.
    struct DataDirGuard(Option<PathBuf>);
    impl DataDirGuard {
        fn new(dir: &Path) -> Self {
            Self(fresh_editor_core::data_dir::set_data_dir_override(Some(
                dir.to_path_buf(),
            )))
        }
    }
    impl Drop for DataDirGuard {
        fn drop(&mut self) {
            fresh_editor_core::data_dir::set_data_dir_override(self.0.take());
        }
    }

    /// A root whose encoding is `len`-ish bytes: `_` encodes to `%5F`, which
    /// is how worktree paths (which embed a slugified repo path) get long.
    fn root_of_encoded_len(len: usize) -> PathBuf {
        let mut path = String::from("/w");
        while encode_path_for_filename(Path::new(&path)).len() + 3 <= len {
            path.push('_');
        }
        PathBuf::from(path)
    }

    /// #4090: a window with no workspace of its own yet takes over one last
    /// used at its folder, but not one of the same path on another machine;
    /// nor does a remote window take this computer's.
    #[test]
    fn a_window_takes_over_no_workspace_of_the_same_path_elsewhere() {
        use crate::services::authority::{
            RemoteAgentSpec, RemoteTransportSpec, SessionAuthoritySpec,
        };
        let temp = tempfile::TempDir::new().unwrap();
        let _guard = DataDirGuard::new(temp.path());
        let root = temp.path().join("project");
        let new_window = generate_stable_id();
        let here = Machine::ThisComputer;
        let found = |machine: &Machine| {
            Workspace::load_by_id(&root, &new_window, machine)
                .unwrap()
                .and_then(|w| w.stable_id)
        };

        let mut remote = Workspace::new(root.clone());
        remote.stable_id = Some(generate_stable_id());
        remote.authority_spec = SessionAuthoritySpec::RemoteAgent(RemoteAgentSpec {
            transport: RemoteTransportSpec::Ssh {
                user: None,
                host: "far.invalid".into(),
                port: None,
                identity_file: None,
                remote_path: None,
                extra_args: Vec::new(),
            },
            base_env: Vec::new(),
            window: true,
            label: None,
            command: None,
            adopt_window: None,
        });
        remote.save().unwrap();
        let far = remote.authority_spec.machine();
        let other = Machine::Ssh {
            user: None,
            host: "other.invalid".into(),
            port: None,
            extra_args: Vec::new(),
        };
        assert_eq!(found(&here), None);
        assert_eq!(found(&other), None);
        assert_eq!(found(&far), remote.stable_id);

        let mut local = Workspace::new(root.clone());
        local.stable_id = Some(generate_stable_id());
        local.save().unwrap();
        assert_eq!(found(&here), local.stable_id);
        assert_eq!(found(&far), remote.stable_id);
    }

    /// #3787: a worktree workspace under a deep path saves and loads again,
    /// instead of failing with "File name too long".
    #[test]
    fn a_workspace_under_a_deep_path_saves_and_loads() {
        let temp = tempfile::TempDir::new().unwrap();
        let _guard = DataDirGuard::new(temp.path());
        let root = root_of_encoded_len(240);
        let id = generate_stable_id();

        let mut workspace = Workspace::new(root.clone());
        workspace.stable_id = Some(id.clone());
        workspace.save().expect("a deep root must save");

        let path = workspace_path_for(&root, &id).unwrap();
        let name = path.file_name().unwrap().to_str().unwrap().to_string();
        assert!(name.len() + 4 <= 255, "{} bytes: {name}", name.len());
        assert!(path.exists());

        let loaded = Workspace::load_by_id(&root, &id, &Machine::ThisComputer)
            .unwrap()
            .expect("found by id");
        assert_eq!(loaded.working_dir, root);
        let loaded = Workspace::load(&root).unwrap().expect("found by root");
        assert_eq!(loaded.stable_id.as_ref(), Some(&id));
        assert!(workspace_ids_for_root(&root).contains(&id));
    }

    #[cfg(unix)]
    #[test]
    fn a_saved_workspace_is_readable_by_its_owner_only() {
        use std::os::unix::fs::PermissionsExt;
        let temp = tempfile::TempDir::new().unwrap();
        let _guard = DataDirGuard::new(temp.path());
        let root = PathBuf::from("/w/private");
        let id = generate_stable_id();
        let mut workspace = Workspace::new(root.clone());
        workspace.stable_id = Some(id.clone());
        workspace.save().unwrap();
        let path = workspace_path_for(&root, &id).unwrap();
        let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
        assert_eq!(mode, 0o600, "workspace file mode is {mode:o}");
    }

    /// #3787: a file under a deep path keeps its per-file state, instead of
    /// failing to save it with "File name too long".
    #[test]
    fn file_state_under_a_deep_path_saves_and_loads() {
        let temp = tempfile::TempDir::new().unwrap();
        let _guard = DataDirGuard::new(temp.path());
        let state = |position: usize| -> SerializedFileState {
            serde_json::from_value(serde_json::json!({
                "cursor": {"position": position},
                "scroll": {"top_byte": 0},
            }))
            .unwrap()
        };

        let deep = root_of_encoded_len(250).join("f.txt");
        PersistedFileWorkspace::save(&Machine::ThisComputer, &deep, state(7), &[]);
        let loaded = PersistedFileWorkspace::load(&Machine::ThisComputer, &deep, &[])
            .expect("saved and found");
        assert_eq!(loaded.cursor.position, 7);
        let name =
            PersistedFileWorkspace::state_file_path_in(temp.path(), &Machine::ThisComputer, &deep)
                .unwrap();
        let name = name.file_name().unwrap().to_str().unwrap();
        assert!(name.len() + 4 <= 255, "{} bytes: {name}", name.len());

        // A path whose name fits keeps the exact name older releases wrote.
        let shallow = PathBuf::from("/w/short/f.txt");
        PersistedFileWorkspace::save(&Machine::ThisComputer, &shallow, state(3), &[]);
        let expected = format!("{}.json", encode_path_for_filename(&shallow));
        assert!(temp.path().join("file_states").join(expected).exists());
        assert_eq!(
            PersistedFileWorkspace::load(&Machine::ThisComputer, &shallow, &[])
                .unwrap()
                .cursor
                .position,
            3
        );

        // The same path on another machine is another file.
        let far = |host: &str| Machine::Ssh {
            user: None,
            host: host.into(),
            port: None,
            extra_args: Vec::new(),
        };
        let kept = |m: &Machine| PersistedFileWorkspace::load(m, &shallow, &[]);
        assert!(kept(&far("a")).is_none());
        PersistedFileWorkspace::save(&far("a"), &shallow, state(5), &[]);
        assert_eq!(kept(&far("a")).unwrap().cursor.position, 5);
        assert!(kept(&far("b")).is_none());
        assert_eq!(kept(&Machine::ThisComputer).unwrap().cursor.position, 3);

        // Whose files a server's address names, another run can't tell.
        let server = Machine::WorkspaceServer {
            addr: "127.0.0.1:4000".into(),
        };
        PersistedFileWorkspace::save(&server, &shallow, state(6), &[]);
        assert!(kept(&server).is_none());
    }

    /// The fold only touches names that could not be saved: a name an earlier
    /// release wrote (one that fits) keeps its exact spelling, so existing
    /// workspace files still load.
    #[test]
    fn workspace_names_that_fit_are_unchanged() {
        let temp = tempfile::TempDir::new().unwrap();
        let _guard = DataDirGuard::new(temp.path());
        let id = &fresh_core::WindowId::from_string("ws-18a2b3c4d5e6f708-3");
        for len in [20, 150, 200, 220] {
            let root = root_of_encoded_len(len);
            let encoded = encode_path_for_filename(&root);
            let name = format!("{encoded}.{id}.json");
            if name.len() + 4 > 255 {
                continue;
            }
            assert_eq!(
                workspace_path_for(&root, id).unwrap(),
                get_workspaces_dir().unwrap().join(&name),
            );
            assert_eq!(
                get_workspace_path(&root).unwrap(),
                get_workspaces_dir()
                    .unwrap()
                    .join(format!("{encoded}.json")),
            );
        }
    }

    #[test]
    fn test_workspace_file_save_load() {
        use std::fs;

        // Create a temporary directory for testing
        let temp_dir = std::env::temp_dir().join("fresh_workspace_test");
        drop(fs::remove_dir_all(&temp_dir)); // Clean up from previous runs
        fs::create_dir_all(&temp_dir).unwrap();

        let workspace_path = temp_dir.join("test_workspace.json");

        // Create a workspace
        let mut workspace = Workspace::new(temp_dir.clone());
        workspace.search_overrides = Some(SearchOverrides {
            case_sensitive: Some(true),
            ..SearchOverrides::default()
        });
        workspace.bookmarks.insert(
            'x',
            SerializedBookmark {
                file_path: PathBuf::from("test.txt"),
                position: 42,
            },
        );

        // Save it directly to test path
        let content = serde_json::to_string_pretty(&workspace).unwrap();
        let temp_path = workspace_path.with_extension("json.tmp");
        let mut file = std::fs::File::create(&temp_path).unwrap();
        std::io::Write::write_all(&mut file, content.as_bytes()).unwrap();
        file.sync_all().unwrap();
        std::fs::rename(&temp_path, &workspace_path).unwrap();

        // Load it back
        let loaded_content = fs::read_to_string(&workspace_path).unwrap();
        let loaded: Workspace = serde_json::from_str(&loaded_content).unwrap();

        // Verify
        assert_eq!(loaded.working_dir, temp_dir);
        assert_eq!(
            loaded
                .search_overrides
                .expect("saved search options")
                .case_sensitive,
            Some(true)
        );
        assert_eq!(loaded.bookmarks.get(&'x').unwrap().position, 42);

        // Cleanup
        drop(fs::remove_dir_all(&temp_dir));
    }

    #[test]
    fn test_workspace_version_check() {
        let workspace = Workspace::new(PathBuf::from("/test"));
        assert_eq!(workspace.version, WORKSPACE_VERSION);

        // Serialize with a future version number
        let mut json_value: serde_json::Value = serde_json::to_value(&workspace).unwrap();
        json_value["version"] = serde_json::json!(999);

        let json = serde_json::to_string(&json_value).unwrap();
        let restored: Workspace = serde_json::from_str(&json).unwrap();

        // Should still deserialize, but version is 999
        assert_eq!(restored.version, 999);
    }

    #[test]
    fn test_empty_workspace_histories() {
        let histories = WorkspaceHistories::default();
        let json = serde_json::to_string(&histories).unwrap();

        // Empty histories should serialize to empty object (due to skip_serializing_if)
        assert_eq!(json, "{}");

        // But should deserialize back correctly
        let restored: WorkspaceHistories = serde_json::from_str(&json).unwrap();
        assert!(restored.search.is_empty());
        assert!(restored.replace.is_empty());
    }

    #[test]
    fn test_file_explorer_state_percent_round_trip() {
        let state = FileExplorerState {
            visible: true,
            width: crate::config::ExplorerWidth::Percent(25),
            side: crate::config::FileExplorerSide::Left,
            expanded_dirs: vec![
                PathBuf::from("src"),
                PathBuf::from("src/app"),
                PathBuf::from("tests"),
            ],
            scroll_offset: 5,
            show_hidden_files: Some(true),
            show_gitignored_files: Some(false),
            ..FileExplorerState::default()
        };

        let json = serde_json::to_string(&state).unwrap();
        let restored: FileExplorerState = serde_json::from_str(&json).unwrap();

        assert!(restored.visible);
        assert_eq!(restored.width, crate::config::ExplorerWidth::Percent(25));
        assert_eq!(restored.expanded_dirs.len(), 3);
        assert_eq!(restored.scroll_offset, 5);
        assert_eq!(restored.restored_show_hidden(), Some(true));
        assert_eq!(restored.restored_show_gitignored(), Some(false));
    }

    /// A saved `false` is restored as `false` (overriding a config default of
    /// `true`), not dropped in favour of the config.
    #[test]
    fn test_file_explorer_state_saved_false_round_trips() {
        let state = FileExplorerState {
            show_hidden_files: Some(false),
            show_gitignored_files: Some(false),
            ..FileExplorerState::default()
        };
        let json = serde_json::to_string(&state).unwrap();
        assert!(json.contains("\"show_hidden_files\":false"), "{json}");
        let restored: FileExplorerState = serde_json::from_str(&json).unwrap();
        assert_eq!(restored.restored_show_hidden(), Some(false));
        assert_eq!(restored.restored_show_gitignored(), Some(false));
    }

    /// A workspace with nothing to say about the toggles leaves them to the
    /// config default, and writes nothing for them.
    #[test]
    fn test_file_explorer_state_missing_toggles_fall_back_to_config() {
        let restored: FileExplorerState =
            serde_json::from_str(r#"{ "visible": true, "expanded_dirs": [], "scroll_offset": 0 }"#)
                .unwrap();
        assert_eq!(restored.restored_show_hidden(), None);
        assert_eq!(restored.restored_show_gitignored(), None);

        let json = serde_json::to_string(&FileExplorerState::default().with_legacy_keys()).unwrap();
        assert!(!json.contains("show_hidden"), "{json}");
        assert!(!json.contains("show_gitignored"), "{json}");
    }

    /// An older build reads only the superseded keys, defaulting to `false`:
    /// writing them for a toggle that is on keeps it on across a downgrade.
    #[test]
    fn test_file_explorer_state_writes_legacy_keys_for_older_builds() {
        let state = FileExplorerState {
            show_hidden_files: Some(true),
            show_gitignored_files: Some(false),
            ..FileExplorerState::default()
        }
        .with_legacy_keys();
        let json = serde_json::to_string(&state).unwrap();

        #[derive(serde::Deserialize)]
        struct OlderBuild {
            #[serde(default)]
            show_hidden: bool,
            #[serde(default)]
            show_gitignored: bool,
        }
        let older: OlderBuild = serde_json::from_str(&json).unwrap();
        assert!(older.show_hidden, "{json}");
        assert!(!older.show_gitignored, "{json}");

        let restored: FileExplorerState = serde_json::from_str(&json).unwrap();
        assert_eq!(restored.restored_show_hidden(), Some(true));
        assert_eq!(restored.restored_show_gitignored(), Some(false));
    }

    /// The superseded `show_hidden` / `show_gitignored` keys were written as
    /// `false` even when the explorer had never been built, so only their
    /// `true` is restored; their `false` leaves the config default.
    #[test]
    fn test_file_explorer_state_legacy_toggle_keys() {
        let restored: FileExplorerState = serde_json::from_str(
            r#"{ "visible": true, "expanded_dirs": [], "scroll_offset": 0,
                 "show_hidden": true, "show_gitignored": false }"#,
        )
        .unwrap();
        assert_eq!(restored.restored_show_hidden(), Some(true));
        assert_eq!(restored.restored_show_gitignored(), None);

        // The new keys win over the old ones, and the next save rewrites the
        // old ones from them.
        let restored: FileExplorerState = serde_json::from_str(
            r#"{ "visible": true, "expanded_dirs": [], "scroll_offset": 0,
                 "show_hidden": true, "show_hidden_files": false }"#,
        )
        .unwrap();
        assert_eq!(restored.restored_show_hidden(), Some(false));
        let json = serde_json::to_string(&restored.with_legacy_keys()).unwrap();
        assert!(!json.contains("\"show_hidden\""), "{json}");
    }

    #[test]
    fn test_file_explorer_state_columns_round_trip() {
        let state = FileExplorerState {
            visible: true,
            width: crate::config::ExplorerWidth::Columns(42),
            side: crate::config::FileExplorerSide::Left,
            expanded_dirs: vec![],
            scroll_offset: 0,
            ..FileExplorerState::default()
        };
        let json = serde_json::to_string(&state).unwrap();
        let restored: FileExplorerState = serde_json::from_str(&json).unwrap();
        assert_eq!(restored.width, crate::config::ExplorerWidth::Columns(42));
    }

    /// Legacy workspace files named the field `width_percent` and
    /// stored the value as a float fraction in `0.0..=1.0`. Both must
    /// still load (via serde `alias` and the `ExplorerWidth`
    /// deserializer).
    #[test]
    fn test_file_explorer_state_legacy_width_percent_alias() {
        let json = r#"{
            "visible": true,
            "width_percent": 0.3,
            "expanded_dirs": [],
            "scroll_offset": 0,
            "show_hidden": false,
            "show_gitignored": false
        }"#;
        let restored: FileExplorerState = serde_json::from_str(json).unwrap();
        assert_eq!(restored.width, crate::config::ExplorerWidth::Percent(30));
    }

    /// The shipped default must cover everything under a `.git` directory
    /// (linked worktrees included) and nothing that merely looks like it.
    #[test]
    fn test_default_ephemeral_patterns_match_git_internals_only() {
        let defaults = crate::config::default_ephemeral_file_patterns();
        let matches = |p: &str| is_ephemeral_file(Path::new(p), &defaults);

        assert!(matches("/repo/.git/COMMIT_EDITMSG"));
        assert!(matches(".git/MERGE_MSG"));
        assert!(matches("/repo/.git/TAG_EDITMSG"));
        assert!(matches(
            "/main/.git/worktrees/wt/rebase-merge/git-rebase-todo"
        ));
        // Windows separators (CONTRIBUTING §Cross-Platform).
        assert!(matches("C:\\repo\\.git\\COMMIT_EDITMSG"));

        assert!(!matches("/repo/src/main.rs"));
        assert!(!matches("COMMIT_EDITMSG"));
        assert!(!matches("/repo/.github/workflows/ci.yml"));
        assert!(!matches("/repo/notes/.gitignore"));
        assert!(!matches("C:\\repo\\.github\\workflows\\ci.yml"));
    }

    /// The list is data, not a hard-coded git rule: a custom entry excludes
    /// a non-git file, and replacing the defaults stops excluding git's.
    #[test]
    fn test_ephemeral_patterns_are_configurable() {
        let custom = vec!["*.generated.rs".to_string(), "build/**".to_string()];

        assert!(is_ephemeral_file(
            Path::new("/repo/src/schema.generated.rs"),
            &custom
        ));
        assert!(is_ephemeral_file(Path::new("build/out/app.js"), &custom));
        assert!(!is_ephemeral_file(Path::new("/repo/src/main.rs"), &custom));
        assert!(!is_ephemeral_file(
            Path::new("/repo/.git/COMMIT_EDITMSG"),
            &custom
        ));

        // A literal entry matches the file name exactly, anywhere.
        let literal = vec!["COMMIT_EDITMSG".to_string()];
        assert!(is_ephemeral_file(Path::new("COMMIT_EDITMSG"), &literal));
        assert!(is_ephemeral_file(
            Path::new("/anywhere/COMMIT_EDITMSG"),
            &literal
        ));
        assert!(!is_ephemeral_file(
            Path::new("/x/COMMIT_EDITMSG.bak"),
            &literal
        ));

        // An empty list disables the exclusion entirely.
        assert!(!is_ephemeral_file(
            Path::new("/repo/.git/COMMIT_EDITMSG"),
            &[]
        ));
    }

    /// Regression for #2761: the global per-file store must neither persist
    /// nor restore state for a path matching the ephemeral patterns.
    #[test]
    fn test_persisted_file_workspace_skips_ephemeral_files() {
        let temp = tempfile::TempDir::new().unwrap();
        let git_dir = temp.path().join("repo").join(".git");
        std::fs::create_dir_all(&git_dir).unwrap();
        let msg_path = git_dir.join("COMMIT_EDITMSG");
        std::fs::write(&msg_path, "First commit message\n").unwrap();

        let state = SerializedFileState {
            cursor: SerializedCursor {
                position: 15,
                anchor: None,
                sticky_column: 0,
            },
            additional_cursors: Vec::new(),
            scroll: SerializedScroll {
                top_byte: 0,
                top_view_line_offset: 0,
                left_column: 0,
            },
            view_mode: Default::default(),
            compose_width: None,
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
            paragraph_direction: None,
            plugin_state: std::collections::HashMap::new(),
            folds: Vec::new(),
        };

        let patterns = crate::config::default_ephemeral_file_patterns();
        PersistedFileWorkspace::save(&Machine::ThisComputer, &msg_path, state.clone(), &patterns);
        assert!(
            PersistedFileWorkspace::load(&Machine::ThisComputer, &msg_path, &patterns).is_none(),
            "state saved for a .git-internal file must never be restored"
        );

        // Same store, a non-git file, excluded purely by configuration.
        let scratch = temp.path().join("codegen.tmp");
        std::fs::write(&scratch, "generated\n").unwrap();
        let custom = vec!["*.tmp".to_string()];
        PersistedFileWorkspace::save(&Machine::ThisComputer, &scratch, state, &custom);
        assert!(
            PersistedFileWorkspace::load(&Machine::ThisComputer, &scratch, &custom).is_none(),
            "a configured pattern must exclude a non-git file from the store"
        );
    }
}
