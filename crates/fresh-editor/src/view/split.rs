/// Split view system for displaying multiple buffers simultaneously
///
/// Design Philosophy (following Emacs model):
/// - A split is a tree structure: either a leaf (single buffer) or a node (horizontal/vertical split)
/// - Each split has a fixed size (in percentage or absolute lines/columns)
/// - Splits can be nested arbitrarily deep
/// - Only one split is "active" at a time (receives input)
/// - Splits can display the same buffer multiple times (useful for viewing different parts)
///
/// Example split layouts:
/// ```text
/// ┌────────────────────┐      ┌──────────┬─────────┐
/// │                    │      │          │         │
/// │   Single buffer    │      │  Buffer  │ Buffer  │
/// │                    │      │    A     │    B    │
/// └────────────────────┘      └──────────┴─────────┘
///   (no split)                  (vertical split)
///
/// ┌────────────────────┐      ┌──────────┬─────────┐
/// │     Buffer A       │      │          │ Buffer C│
/// ├────────────────────┤      │  Buffer  ├─────────┤
/// │     Buffer B       │      │    A     │ Buffer D│
/// └────────────────────┘      └──────────┴─────────┘
///  (horizontal split)          (mixed splits)
/// ```
use crate::model::buffer::Buffer;
use crate::model::cursor::Cursors;
use crate::model::event::{BufferId, ContainerId, LeafId, SplitDirection, SplitId};
use crate::state::ViewMode;
use crate::view::folding::FoldManager;
use crate::view::viewport::Viewport;
use fresh_markers::marker::MarkerList;
use ratatui::layout::Rect;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

/// A tab target — what a tab entry in a split's tab bar points to.
///
/// The tab bar contains a mix of regular buffer tabs and group tabs.
/// Group tabs point to a `SplitNode::Grouped` node by its `LeafId`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum TabTarget {
    /// A regular buffer tab
    Buffer(BufferId),
    /// A buffer group tab — points to a `SplitNode::Grouped` node's `split_id`
    Group(LeafId),
}

impl TabTarget {
    pub fn as_buffer(self) -> Option<BufferId> {
        match self {
            Self::Buffer(id) => Some(id),
            Self::Group(_) => None,
        }
    }
}

/// Role tag for special-purpose leaves in the split tree.
///
/// At most one leaf in the tree carries any given role (this is the
/// invariant that makes "tagged singleton dock" work — see
/// `docs/internal/tui-editor-layout-design.md`, Section 2).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum SplitRole {
    /// The Utility Dock — diagnostics, search-replace results, terminal,
    /// quickfix, and other panel-like utilities all swap into this leaf
    /// instead of spawning new splits.
    UtilityDock,
}

/// A node in the split tree
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum SplitNode {
    /// Leaf node: displays a single buffer
    Leaf {
        /// Which buffer to display
        buffer_id: BufferId,
        /// Unique ID for this split pane
        split_id: LeafId,
        /// Optional role tag (e.g. UtilityDock). At most one leaf in
        /// the tree may carry any given role; the dispatcher routes
        /// tagged buffer creation to the existing tagged leaf.
        #[serde(default)]
        role: Option<SplitRole>,
    },
    /// Internal node: contains two child splits
    Split {
        /// Direction of the split
        direction: SplitDirection,
        /// First child (top or left)
        first: Box<Self>,
        /// Second child (bottom or right)
        second: Box<Self>,
        /// Size ratio (0.0 to 1.0) - how much space the first child gets
        /// 0.5 = equal split, 0.3 = first gets 30%, etc.
        ratio: f32,
        /// Unique ID for this split container
        split_id: ContainerId,
        /// If set, first child gets exactly this many rows/cols instead of using ratio
        #[serde(default)]
        fixed_first: Option<u16>,
        /// If set, second child gets exactly this many rows/cols instead of using ratio
        #[serde(default)]
        fixed_second: Option<u16>,
    },
    /// A grouped subtree that appears as a single tab entry in its parent
    /// split's tab bar. When that tab is active, the subtree is expanded
    /// and rendered inside the parent split's content area. When inactive,
    /// the node is skipped during rect computation.
    Grouped {
        /// Unique ID used as a tab target (see `TabTarget::Group`).
        /// Behaves like a `LeafId` — identifies this node uniquely.
        split_id: LeafId,
        /// Display name shown in the tab bar
        name: String,
        /// The nested layout to render when this tab is active
        layout: Box<Self>,
        /// The preferred active leaf within the layout (for focus when activating)
        active_inner_leaf: LeafId,
    },
}

/// Per-buffer view state within a split.
///
/// Each buffer opened in a split gets its own `BufferViewState` stored in the
/// split's `keyed_states` map. This ensures that switching buffers within a split
/// preserves cursor position, scroll state, view mode, and compose settings
/// independently for each buffer.
#[derive(Debug)]
pub struct BufferViewState {
    /// Independent cursor set (supports multi-cursor)
    pub cursors: Cursors,

    /// Independent scroll position
    pub viewport: Viewport,

    /// View mode (Source/Compose) for this buffer in this split
    pub view_mode: ViewMode,

    /// Optional compose width for centering/wrapping
    pub compose_width: Option<u16>,

    /// Column guides (e.g., tables)
    pub compose_column_guides: Option<Vec<u16>>,

    /// Vertical ruler positions (initialized from config, mutable per-buffer)
    pub rulers: Vec<usize>,

    /// Per-split line number visibility.
    /// This is the single source of truth for whether line numbers are shown
    /// in this split. Initialized from config when the split is created.
    /// Compose mode forces this to false; leaving compose restores from config.
    pub show_line_numbers: bool,

    /// Per-split current line highlight visibility.
    /// When true, the line containing the cursor gets a distinct background color.
    /// Initialized from config when the split is created.
    pub highlight_current_line: bool,

    /// Explicit per-buffer override for line-number visibility.
    /// `None` = follow the global `editor.line_numbers` default; `Some(v)` =
    /// the user pinned this buffer via "Toggle Line Numbers (Current Buffer)"
    /// or vi's `:set number` / `:set nonumber`.
    /// Persisted per-file so the choice survives a restart without freezing
    /// untouched buffers at a stale global value (cf. issue #474). `show_line_numbers`
    /// remains the rendered source of truth; this only records intent + drives
    /// persistence and re-application when the global default changes underneath.
    pub line_numbers_override: Option<bool>,

    /// Plugin-supplied line-number default for this (split, buffer), set via
    /// `setLineNumbersDefault`. `None` = no plugin opinion. Markdown compose
    /// uses it to drop the gutter from a document preview.
    ///
    /// Exactly the arrangement `fold_indicators_plugin_override` uses, and for
    /// the same reasons: kept apart from the user's own pin so that a mode
    /// re-entering itself can never overwrite a deliberate choice (issue
    /// #2931), and deliberately **not** persisted, so a transient opinion
    /// cannot outlive itself in the saved workspace. It loses to the pin in
    /// [`BufferViewState::line_numbers_visible`], which is what keeps "Toggle
    /// Line Numbers (Current Buffer)" — and `:set number` — working while a
    /// mode is hiding the gutter.
    pub line_numbers_plugin_override: Option<bool>,

    /// Explicit per-buffer override for line wrap (analogue of
    /// `line_numbers_override`). `viewport.line_wrap_enabled` stays the rendered
    /// source of truth.
    pub line_wrap_override: Option<bool>,

    /// Explicit per-buffer override for the current-line highlight (analogue of
    /// `line_numbers_override`). `highlight_current_line` stays the rendered
    /// source of truth; this records the intent so the editor-wide toggle can
    /// tell a pinned buffer from one that is merely following the default.
    pub highlight_current_line_override: Option<bool>,
    /// Explicit per-(split, buffer) indentation-guide override, set by
    /// "Toggle Indentation Guides (Current Buffer)". `None` = follow the
    /// plugin override / language gate / global resolution (see
    /// [`resolve_indentation_guide_mode`](crate::config::resolve_indentation_guide_mode)).
    /// Persisted in the per-file workspace state. Distinct from
    /// `EditorState::indentation_guide_override`, the plugin-facing knob.
    pub indentation_guide_user_override: Option<bool>,
    /// Explicit per-(split, buffer) fold-indicator override, set by "Toggle
    /// Folding Indicators (Current Buffer)". `None` = show them (the default;
    /// there is no global setting). `Some(false)` hides the gutter fold
    /// arrows in this split without touching existing folds. Persisted in the
    /// per-file workspace state.
    pub fold_indicators_override: Option<bool>,
    /// Plugin-supplied fold-indicator default for this (split, buffer), set
    /// via `setFoldIndicators`. `None` = no plugin opinion. Markdown compose
    /// uses it to drop the gutter arrows from a document preview.
    ///
    /// Deliberately separate from `fold_indicators_override` and deliberately
    /// **not** persisted: it is a mode's transient opinion, not a preference.
    /// Keeping the two apart means compose can never overwrite a choice the
    /// user made, can never leak a forced value into the saved workspace, and
    /// needs no save/restore dance to put things back when it exits — the
    /// user's setting is still sitting there untouched. It loses to that
    /// setting in `fold_indicators_visible`, so the toggle action keeps
    /// working while composing.
    pub fold_indicators_plugin_override: Option<bool>,

    /// Whether a plugin set this view's line wrap (`setLineWrap`). A group
    /// panel showing a file follows `editor.line_wrap` unless it did: Compare
    /// Files keeps its two panes unwrapped so their rows line up.
    pub line_wrap_set_by_plugin: bool,

    /// Plugin-managed state (arbitrary key-value pairs).
    /// Plugins can store per-buffer-per-split state here via the `setViewState`/`getViewState` API.
    /// Persisted across sessions via workspace serialization.
    pub plugin_state: std::collections::HashMap<String, serde_json::Value>,

    /// Collapsed folding ranges for this buffer/view.
    pub folds: FoldManager,
}

/// Editor display settings applied to a fresh [`BufferViewState`] via
/// [`BufferViewState::apply_config_defaults`]. Grouping the flags into one
/// struct keeps the call under the argument-count limit and names each
/// boolean at every call site.
#[derive(Clone)]
pub struct ViewConfigDefaults {
    pub line_numbers: bool,
    pub highlight_current_line: bool,
    pub line_wrap: bool,
    pub wrap_indent: bool,
    pub wrap_column: Option<usize>,
    pub rulers: Vec<usize>,
    pub scroll_offset: usize,
}

impl ViewConfigDefaults {
    /// The global `editor.*` display settings, for a seeding path with no
    /// buffer to hand: `line_wrap` and `wrap_column` come from the global keys.
    /// A path that has the buffer resolves those two against its language
    /// instead — see `Window::view_config_defaults_for_buffer`.
    pub fn from_editor_config(editor: &crate::config::EditorConfig) -> Self {
        Self {
            line_numbers: editor.line_numbers,
            highlight_current_line: editor.highlight_current_line,
            line_wrap: editor.line_wrap,
            wrap_indent: editor.wrap_indent,
            wrap_column: editor.wrap_column,
            rulers: editor.rulers.clone(),
            scroll_offset: editor.scroll_offset,
        }
    }
}

impl BufferViewState {
    /// Resolve fold ranges and ensure the primary cursor is visible.
    ///
    /// This is the preferred entry point for all non-rendering callers — it
    /// resolves hidden fold byte ranges from the marker list and passes them
    /// to `viewport.ensure_visible` so that line counting skips folded lines.
    pub fn ensure_cursor_visible(&mut self, buffer: &mut Buffer, marker_list: &MarkerList) {
        let hidden: Vec<(usize, usize)> = self
            .folds
            .resolved_ranges(buffer, marker_list)
            .into_iter()
            .map(|r| (r.start_byte, r.end_byte))
            .collect();
        let cursor = *self.cursors.primary();
        self.viewport.ensure_visible(buffer, &cursor, &hidden);
    }

    /// Create a new buffer view state with defaults
    pub fn new(width: u16, height: u16) -> Self {
        Self {
            cursors: Cursors::new(),
            viewport: Viewport::new(width, height),
            view_mode: ViewMode::Source,
            compose_width: None,
            compose_column_guides: None,
            rulers: Vec::new(),
            show_line_numbers: true,
            highlight_current_line: true,
            line_numbers_override: None,
            line_numbers_plugin_override: None,
            line_wrap_set_by_plugin: false,
            line_wrap_override: None,
            highlight_current_line_override: None,
            indentation_guide_user_override: None,
            fold_indicators_override: None,
            fold_indicators_plugin_override: None,
            plugin_state: std::collections::HashMap::new(),
            folds: FoldManager::new(),
        }
    }

    /// Apply editor config defaults for display settings.
    ///
    /// Sets `show_line_numbers`, `highlight_current_line`, `line_wrap`,
    /// `wrap_column`, and `rulers` from the given config values. Call this after
    /// creating a new `BufferViewState` (via `new()` or `ensure_buffer_state()`)
    /// to ensure the view respects the user's settings.
    ///
    /// Explicit per-buffer pins win over the defaults. `ensure_buffer_state`
    /// returns an *existing* view state when there is one, so several call
    /// sites reach a buffer the user has already pinned — re-stamping the
    /// global value there would silently undo "Toggle X (Current Buffer)" the
    /// next time that buffer was activated. Fields with no override
    /// (`None`, the case for every freshly created view state) are unaffected.
    /// Whether the gutter should draw fold arrows in this split.
    ///
    /// The user's own toggle wins outright; a plugin (markdown compose)
    /// supplies the default when they have not expressed one; failing both,
    /// they show. That ordering is what lets "Toggle Folding Indicators"
    /// still do something while a mode is hiding them.
    pub fn fold_indicators_visible(&self) -> bool {
        self.fold_indicators_override
            .or(self.fold_indicators_plugin_override)
            .unwrap_or(true)
    }

    /// Whether the gutter should draw line numbers in this split, given the
    /// global `editor.line_numbers` default.
    ///
    /// Same precedence as [`Self::fold_indicators_visible`], and for the same
    /// reason: the user's own pin wins outright, a plugin (markdown compose)
    /// supplies the default when they have not expressed one, and failing both
    /// the global setting decides. That ordering is what lets "Toggle Line
    /// Numbers (Current Buffer)" still do something while a mode is hiding the
    /// gutter — and what stops the mode from erasing the pin when it re-enters
    /// itself on the next `buffer_activated` (issue #2931).
    ///
    /// `show_line_numbers` stays the rendered source of truth; call this to
    /// (re)compute it whenever any of the three inputs changes.
    pub fn line_numbers_visible(&self, default_line_numbers: bool) -> bool {
        self.line_numbers_override
            .or(self.line_numbers_plugin_override)
            .unwrap_or(default_line_numbers)
    }

    pub fn apply_config_defaults(&mut self, defaults: ViewConfigDefaults) {
        let ViewConfigDefaults {
            line_numbers,
            highlight_current_line,
            line_wrap,
            wrap_indent,
            wrap_column,
            rulers,
            scroll_offset,
        } = defaults;
        self.show_line_numbers = self.line_numbers_visible(line_numbers);
        self.highlight_current_line = self
            .highlight_current_line_override
            .unwrap_or(highlight_current_line);
        self.viewport.line_wrap_enabled = self.line_wrap_override.unwrap_or(line_wrap);
        self.viewport.wrap_indent = wrap_indent;
        self.viewport.wrap_column = wrap_column;
        self.rulers = rulers;
        self.viewport.set_scroll_offset(scroll_offset);
    }

    /// Activate page view (compose mode) with an optional page width.
    ///
    /// This sets the view mode to Compose, disables builtin line wrap
    /// (the compose plugin handles wrapping), hides line numbers,
    /// and optionally sets the compose width for centering.
    pub fn activate_page_view(&mut self, page_width: Option<usize>) {
        self.view_mode = ViewMode::PageView;
        self.show_line_numbers = false;
        self.viewport.line_wrap_enabled = false;
        if let Some(width) = page_width {
            self.compose_width = Some(width as u16);
        }
    }

    /// Leave page view for the source, whose line wrap is the user's again:
    /// their pin, else `default_wrap`. Compose had set it for its own rows.
    pub fn leave_page_view(&mut self, default_wrap: bool) {
        if self.view_mode != ViewMode::PageView {
            return;
        }
        self.view_mode = ViewMode::Source;
        self.line_wrap_set_by_plugin = false;
        self.viewport.line_wrap_enabled = self.line_wrap_override.unwrap_or(default_wrap);
    }

    /// Whether this view is in page view (compose mode), which is what decides
    /// whether compose's decorations — soft breaks, `composeOnly` lines — are
    /// drawn in it, and so whether its scroll math counts them.
    pub fn is_page_view(&self) -> bool {
        self.view_mode == ViewMode::PageView
    }

    /// Whether this view takes part in horizontal scroll sync: gives its
    /// column to, and takes one from, the panes it is scroll-synced with.
    ///
    /// A wrapped view has no horizontal scroll, nor does one with horizontal
    /// scroll switched off (a plugin widget panel). Page view turns builtin
    /// wrap off, but only because the compose plugin wraps every line to the
    /// page width itself: a column copied from a source pane would shift those
    /// rows off screen, and its own column (normally 0) would drag the source
    /// pane back.
    pub fn shares_horizontal_scroll(&self) -> bool {
        !self.viewport.line_wrap_enabled
            && self.viewport.horizontal_scroll_enabled
            && self.view_mode != ViewMode::PageView
    }
}

impl Clone for BufferViewState {
    fn clone(&self) -> Self {
        Self {
            cursors: self.cursors.clone(),
            viewport: self.viewport.clone(),
            view_mode: self.view_mode.clone(),
            compose_width: self.compose_width,
            compose_column_guides: self.compose_column_guides.clone(),
            rulers: self.rulers.clone(),
            show_line_numbers: self.show_line_numbers,
            highlight_current_line: self.highlight_current_line,
            line_numbers_override: self.line_numbers_override,
            // Carried like `view_mode` and the fold-indicator opinion below: a
            // split cloned from a composing one is composing too, and should
            // hide its gutter for the same reason.
            line_numbers_plugin_override: self.line_numbers_plugin_override,
            line_wrap_override: self.line_wrap_override,
            line_wrap_set_by_plugin: self.line_wrap_set_by_plugin,
            highlight_current_line_override: self.highlight_current_line_override,
            indentation_guide_user_override: self.indentation_guide_user_override,
            fold_indicators_override: self.fold_indicators_override,
            // Carried like `view_mode`: a split cloned from a composing one
            // is composing too, and should hide its arrows for the same reason.
            fold_indicators_plugin_override: self.fold_indicators_plugin_override,
            plugin_state: self.plugin_state.clone(),
            // Fold markers are per-view; clones start with no folded ranges.
            folds: FoldManager::new(),
        }
    }
}

/// Which of its tabs a pane is showing.
///
/// **A pane shows exactly one tab.** It is a buffer, or it is a buffer group
/// — and a pane showing a group keeps the buffer tab it showed before, to go
/// back to when the group is left. That buffer is *behind* the group: kept
/// with its view state, and not on screen. The enum is the one statement of
/// which: there is no buffer field that reads as shown while a group is, no
/// group without a focused panel for keys to go to, and no focused panel
/// without a group.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Shown {
    /// The pane shows this buffer.
    Buffer(BufferId),
    /// The pane shows a buffer group.
    Group {
        /// The group's leaf — `TabTarget::Group(group)`, and the key of its
        /// layout in the window's grouped subtrees.
        group: LeafId,
        /// The group's panel that has the keyboard: a leaf of the group's
        /// own layout, with a view state of its own.
        panel: LeafId,
        /// The pane's buffer tab, not on screen while the group is.
        behind: BufferId,
    },
}

impl Shown {
    /// The pane's buffer tab: the one shown, or the one behind the group.
    pub fn buffer_tab(self) -> BufferId {
        match self {
            Self::Buffer(b) | Self::Group { behind: b, .. } => b,
        }
    }

    /// The buffer on screen in the pane — `None` while a group is.
    pub fn buffer(self) -> Option<BufferId> {
        match self {
            Self::Buffer(b) => Some(b),
            Self::Group { .. } => None,
        }
    }

    /// The tab this is, as the tab bar names it.
    pub fn target(self) -> TabTarget {
        match self {
            Self::Buffer(b) => TabTarget::Buffer(b),
            Self::Group { group, .. } => TabTarget::Group(group),
        }
    }
}

/// Per-split view state (independent of buffer content)
///
/// Following the Emacs model where each window (split) has its own:
/// - Point (cursor position) - independent per split
/// - Window-start (scroll position) - independent per split
/// - Tabs (open buffers) - independent per split
///
/// Buffer-specific state (cursors, viewport, view_mode, compose settings) is
/// kept per buffer, keyed by `BufferId`. **None of it is reached implicitly.**
/// A pane showing a group tab still has a buffer tab behind the group, and
/// that buffer's cursors and viewport are not on screen; so the pane's
/// buffer state is asked for by name — `shown_state` for the buffer on
/// screen (none while a group is), `buffer_tab_state` for the pane's buffer
/// tab whether or not it is on screen.
#[derive(Debug, Clone)]
pub struct SplitViewState {
    /// Which tab this pane shows (`Shown`).
    shown: Shown,

    /// Per-buffer view state map. The buffer tab always has an entry, which
    /// is why the map is private: nothing outside can drop it.
    keyed_states: HashMap<BufferId, BufferViewState>,

    /// List of tab targets open in this split's tab bar (in order).
    /// Each entry is either a regular buffer or a grouped subtree.
    /// The one displayed is `shown`.
    pub open_buffers: Vec<TabTarget>,

    /// Focus history stack for this split (most recent at end).
    /// Tracks both buffer tabs and group tabs so that "Switch to Previous
    /// Tab" and close-buffer replacement both work across tab types.
    pub focus_history: Vec<TabTarget>,

    /// Sync group ID for synchronized scrolling
    /// Splits with the same sync_group will scroll together
    pub sync_group: Option<u32>,

    /// When set, this split renders a composite view (e.g., side-by-side diff).
    /// The split's buffer_id is the focused source buffer, but rendering uses
    /// the composite layout. This makes the source buffer the "active buffer"
    /// so normal keybindings work directly.
    pub composite_view: Option<BufferId>,

    /// When true, suppress per-split chrome (tab bar, close/maximize buttons).
    /// Used for splits within a buffer group where the group provides its own tab.
    pub suppress_chrome: bool,

    /// When true, hide tilde markers (~) for empty rows in this split.
    /// Used for panels where empty space should be blank, not marked.
    pub hide_tilde: bool,

    /// Groups shown in a buffer's tab instead of the buffer (`show_in_tab`):
    /// `(buffer, group, panel)`, `panel` being the group's panel to give the
    /// keyboard to when the tab is shown again.
    tab_groups: Vec<(BufferId, LeafId, LeafId)>,
}

impl SplitViewState {
    /// Create a new split view state with an initial buffer open
    pub fn with_buffer(width: u16, height: u16, buffer_id: BufferId) -> Self {
        let buf_state = BufferViewState::new(width, height);
        let mut keyed_states = HashMap::new();
        keyed_states.insert(buffer_id, buf_state);
        Self {
            shown: Shown::Buffer(buffer_id),
            keyed_states,
            open_buffers: vec![TabTarget::Buffer(buffer_id)],
            focus_history: Vec::new(),
            sync_group: None,
            composite_view: None,
            suppress_chrome: false,
            hide_tilde: false,
            tab_groups: Vec::new(),
        }
    }

    /// Which tab this pane shows.
    pub fn shown(&self) -> Shown {
        self.shown
    }

    /// The buffer on screen in this pane — `None` while it shows a group.
    pub fn shown_buffer(&self) -> Option<BufferId> {
        self.shown.buffer()
    }

    /// This pane's buffer tab: the buffer it shows, or — while it shows a
    /// group — the one behind the group, which is **not on screen**. For
    /// what is on screen, `shown_buffer`.
    pub fn buffer_tab(&self) -> BufferId {
        self.shown.buffer_tab()
    }

    /// The group this pane shows and the panel of it that has the keyboard.
    pub fn shown_group(&self) -> Option<(LeafId, LeafId)> {
        match self.shown {
            Shown::Group { group, panel, .. } => Some((group, panel)),
            Shown::Buffer(_) => None,
        }
    }

    /// The group this pane shows, if it shows one.
    pub fn shown_group_tab(&self) -> Option<LeafId> {
        self.shown_group().map(|(group, _)| group)
    }

    /// The view state of the buffer on screen — `None` while the pane shows
    /// a group, whose panels have view states of their own.
    pub fn shown_state(&self) -> Option<&BufferViewState> {
        let b = self.shown.buffer()?;
        self.keyed_states.get(&b)
    }

    /// The same, mutably.
    pub fn shown_state_mut(&mut self) -> Option<&mut BufferViewState> {
        let b = self.shown.buffer()?;
        self.keyed_states.get_mut(&b)
    }

    /// The view state of this pane's buffer tab (`buffer_tab`) — on screen
    /// only when no group is.
    pub fn buffer_tab_state(&self) -> &BufferViewState {
        self.keyed_states
            .get(&self.shown.buffer_tab())
            .expect("the buffer tab always has an entry in keyed_states")
    }

    /// The same, mutably.
    pub fn buffer_tab_state_mut(&mut self) -> &mut BufferViewState {
        self.keyed_states
            .get_mut(&self.shown.buffer_tab())
            .expect("the buffer tab always has an entry in keyed_states")
    }

    /// Make `new_buffer_id` this pane's buffer tab, **without leaving a
    /// group with a tab of its own**: while one is shown, the new buffer goes
    /// behind it. Otherwise the pane is on the new buffer's tab, which shows
    /// the buffer or the group shown in it (`show_in_tab`). To leave a group
    /// with a tab of its own, `show_buffer`.
    ///
    /// If the new buffer has a saved state, it is restored. Otherwise a
    /// default `BufferViewState` is created with the split's current
    /// viewport dimensions.
    pub fn set_buffer_tab(&mut self, new_buffer_id: BufferId) {
        if new_buffer_id == self.buffer_tab() {
            return;
        }
        self.ensure_buffer_state(new_buffer_id);
        self.shown = match self.shown {
            // A group with a tab of its own stays on screen.
            Shown::Group { group, panel, .. } if self.tab_of_group(group).is_none() => {
                Shown::Group {
                    group,
                    panel,
                    behind: new_buffer_id,
                }
            }
            // Otherwise the pane is on the new buffer's tab.
            _ => self.on_tab(new_buffer_id),
        };
    }

    /// Show `buffer_id`'s tab in this pane: it becomes the buffer tab, and a
    /// group the pane was showing in a tab of its own is left. The tab shows
    /// the buffer, or the group shown in it (`show_in_tab`).
    pub fn show_buffer(&mut self, buffer_id: BufferId) {
        self.set_buffer_tab(buffer_id);
        self.shown = self.on_tab(buffer_id);
    }

    /// Show group `group` in this pane, with `panel` — one of the group's
    /// leaves — taking the keyboard: in its own tab, the buffer tab going
    /// behind it, or in the buffer's tab it is shown in.
    pub fn show_group(&mut self, group: LeafId, panel: LeafId) {
        if let Some(buffer) = self.tab_of_group(group) {
            self.set_buffer_tab(buffer);
        }
        self.shown = Shown::Group {
            group,
            panel,
            behind: self.buffer_tab(),
        };
        self.focus_group_panel(panel);
    }

    /// Give the keyboard to `panel` of the group this pane shows. Nothing
    /// happens when the pane shows no group: a panel is only focused inside
    /// one.
    pub fn focus_group_panel(&mut self, panel: LeafId) {
        if let Shown::Group {
            group, panel: p, ..
        } = &mut self.shown
        {
            *p = panel;
            let group = *group;
            for (_, g, p) in &mut self.tab_groups {
                if *g == group {
                    *p = panel;
                }
            }
        }
    }

    /// Stop showing `group`, if this pane shows it: the buffer tab behind it
    /// comes back on screen.
    pub fn leave_group(&mut self, group: LeafId) {
        if let Shown::Group {
            group: g, behind, ..
        } = self.shown
        {
            if g == group {
                // Back to what the buffer's tab shows.
                self.shown = self.on_tab(behind);
            }
        }
    }

    /// Get the view state for a specific buffer (if it exists)
    pub fn buffer_state(&self, buffer_id: BufferId) -> Option<&BufferViewState> {
        self.keyed_states.get(&buffer_id)
    }

    /// Get a mutable reference to the view state for a specific buffer (if it exists)
    pub fn buffer_state_mut(&mut self, buffer_id: BufferId) -> Option<&mut BufferViewState> {
        self.keyed_states.get_mut(&buffer_id)
    }

    /// Every buffer this pane keeps a view state for, with that state.
    pub fn buffer_states(&self) -> impl Iterator<Item = (&BufferId, &BufferViewState)> {
        self.keyed_states.iter()
    }

    /// The same, mutably.
    pub fn buffer_states_mut(&mut self) -> impl Iterator<Item = (&BufferId, &mut BufferViewState)> {
        self.keyed_states.iter_mut()
    }

    /// Whether this pane keeps a view state for `buffer_id`.
    pub fn has_buffer_state(&self, buffer_id: BufferId) -> bool {
        self.keyed_states.contains_key(&buffer_id)
    }

    /// Put `state` in as `buffer_id`'s view state, replacing any.
    pub fn insert_buffer_state(&mut self, buffer_id: BufferId, state: BufferViewState) {
        self.keyed_states.insert(buffer_id, state);
    }

    /// Take `buffer_id`'s view state out — never the buffer tab's, which
    /// the pane needs to keep.
    pub fn take_buffer_state(&mut self, buffer_id: BufferId) -> Option<BufferViewState> {
        if buffer_id == self.buffer_tab() {
            return None;
        }
        self.keyed_states.remove(&buffer_id)
    }

    /// Keep only the view states `keep` accepts — and the buffer tab's,
    /// always.
    pub fn retain_buffer_states(&mut self, mut keep: impl FnMut(BufferId) -> bool) {
        let tab = self.buffer_tab();
        self.keyed_states.retain(|b, _| *b == tab || keep(*b));
    }

    /// Ensure a buffer has keyed state, creating a default if needed.
    /// Returns a mutable reference to the buffer's view state.
    pub fn ensure_buffer_state(&mut self, buffer_id: BufferId) -> &mut BufferViewState {
        let (width, height) = {
            let tab = self.buffer_tab_state();
            (tab.viewport.width, tab.viewport.height)
        };
        self.keyed_states
            .entry(buffer_id)
            .or_insert_with(|| BufferViewState::new(width, height))
    }

    /// Add a buffer to this split's tabs (if not already present)
    pub fn add_buffer(&mut self, buffer_id: BufferId) {
        if !self.has_buffer(buffer_id) {
            self.open_buffers.push(TabTarget::Buffer(buffer_id));
        }
    }

    /// Remove a buffer from this split's tabs and clean up its keyed state
    ///
    /// `focus_history` is this split's tab LRU, so it goes with the tab: a
    /// buffer that is no longer a tab here must not stay a candidate for
    /// "what should this split show next" (`resolve_close_replacement`).
    /// Done here rather than at each call site because every one of them —
    /// a tab closing, a phantom tab being dropped after a panel moves to its
    /// own split, a buffer migrating to another window — means the same
    /// thing, and the sites that forgot the second call are what let a dock
    /// panel get pulled into the editor split.
    pub fn remove_buffer(&mut self, buffer_id: BufferId) {
        self.open_buffers
            .retain(|t| *t != TabTarget::Buffer(buffer_id));
        // A group shown in the tab goes with it (the editor then closes it:
        // `Editor::close_groups_out_of_tabs`), and off the screen if it was
        // on: the pane is back on the buffer, as if it had shown the buffer.
        if let Some(group) = self.group_in_tab(buffer_id) {
            self.tab_groups.retain(|(_, g, _)| *g != group);
            if self.shown_group_tab() == Some(group) {
                self.shown = Shown::Buffer(buffer_id);
            }
        }
        self.remove_from_history(buffer_id);
        // Clean up keyed state (but never the buffer tab's)
        self.take_buffer_state(buffer_id);
    }

    /// Check if a buffer is open in this split
    pub fn has_buffer(&self, buffer_id: BufferId) -> bool {
        self.open_buffers.contains(&TabTarget::Buffer(buffer_id))
    }

    /// Add a group tab to this split's tabs (if not already present)
    pub fn add_group(&mut self, leaf_id: LeafId) {
        if !self.has_group(leaf_id) {
            self.open_buffers.push(TabTarget::Group(leaf_id));
        }
    }

    /// Remove a group from this split — its tab, or the buffer tab it is
    /// shown in, which shows the buffer again — and stop showing it, if this
    /// pane does.
    pub fn remove_group(&mut self, leaf_id: LeafId) {
        self.open_buffers
            .retain(|t| *t != TabTarget::Group(leaf_id));
        self.tab_groups.retain(|(_, g, _)| *g != leaf_id);
        self.leave_group(leaf_id);
    }

    /// Show `group` in `buffer`'s tab, instead of the buffer, with `panel`
    /// taking the keyboard; and show that tab. The tab stays the buffer's in
    /// every way (its name, its place, closing it): only what it shows
    /// changes. `remove_group` gives the tab back to the buffer.
    pub fn show_in_tab(&mut self, buffer: BufferId, group: LeafId, panel: LeafId) {
        self.tab_groups
            .retain(|(b, g, _)| *b != buffer && *g != group);
        self.tab_groups.push((buffer, group, panel));
        self.show_buffer(buffer);
    }

    /// The buffer whose tab `group` is shown in here, if it is.
    pub fn tab_of_group(&self, group: LeafId) -> Option<BufferId> {
        self.tab_groups
            .iter()
            .find(|(_, g, _)| *g == group)
            .map(|(b, _, _)| *b)
    }

    /// The group shown in `buffer`'s tab here, if one is.
    pub fn group_in_tab(&self, buffer: BufferId) -> Option<LeafId> {
        self.tab_groups
            .iter()
            .find(|(b, _, _)| *b == buffer)
            .map(|(_, g, _)| *g)
    }

    /// What `buffer`'s tab shows: the group shown in it, or the buffer.
    fn on_tab(&self, buffer: BufferId) -> Shown {
        match self.tab_groups.iter().find(|(b, _, _)| *b == buffer) {
            Some(&(_, group, panel)) => Shown::Group {
                group,
                panel,
                behind: buffer,
            },
            None => Shown::Buffer(buffer),
        }
    }

    /// Whether this split holds `leaf_id`: in a tab of its own, or in a
    /// buffer's tab (`show_in_tab`).
    pub fn has_group(&self, leaf_id: LeafId) -> bool {
        self.open_buffers.contains(&TabTarget::Group(leaf_id))
            || self.tab_of_group(leaf_id).is_some()
    }

    /// Iterate over only the buffer-tab ids in open_buffers (skipping groups).
    pub fn buffer_tab_ids(&self) -> impl Iterator<Item = BufferId> + '_ {
        self.open_buffers.iter().filter_map(|t| t.as_buffer())
    }

    /// Collect buffer-tab ids as a Vec<BufferId> (skipping groups).
    /// Convenience for call sites that need ownership / indexing.
    pub fn buffer_tab_ids_vec(&self) -> Vec<BufferId> {
        self.buffer_tab_ids().collect()
    }

    /// The tab this pane shows, as the tab bar names it.
    pub fn active_target(&self) -> TabTarget {
        match self.shown {
            // A group shown in a buffer's tab is on that tab.
            Shown::Group { group, behind, .. } if self.tab_of_group(group).is_some() => {
                TabTarget::Buffer(behind)
            }
            shown => shown.target(),
        }
    }

    /// Push a tab target to the focus history (LRU-style).
    /// If the target is already in history, it's moved to the end.
    pub fn push_focus(&mut self, target: TabTarget) {
        self.focus_history.retain(|t| *t != target);
        self.focus_history.push(target);
        if self.focus_history.len() > 50 {
            self.focus_history.remove(0);
        }
    }

    /// Get the most recently focused tab target (without removing it)
    pub fn previous_tab(&self) -> Option<TabTarget> {
        self.focus_history.last().copied()
    }

    /// Remove a buffer from the focus history (called when buffer is closed)
    pub fn remove_from_history(&mut self, buffer_id: BufferId) {
        self.focus_history
            .retain(|t| *t != TabTarget::Buffer(buffer_id));
    }

    /// Remove a group from the focus history (called when group is closed)
    pub fn remove_group_from_history(&mut self, leaf_id: LeafId) {
        self.focus_history
            .retain(|t| *t != TabTarget::Group(leaf_id));
    }
}

impl SplitNode {
    /// Create a new leaf node
    pub fn leaf(buffer_id: BufferId, split_id: SplitId) -> Self {
        Self::Leaf {
            buffer_id,
            split_id: LeafId(split_id),
            role: None,
        }
    }

    /// Get this leaf's role, if any.
    pub fn role(&self) -> Option<SplitRole> {
        match self {
            Self::Leaf { role, .. } => *role,
            _ => None,
        }
    }

    /// Set this leaf's role. No-op for non-leaf nodes.
    pub fn set_role(&mut self, new_role: Option<SplitRole>) {
        if let Self::Leaf { role, .. } = self {
            *role = new_role;
        }
    }

    /// Create a new split node with two children
    pub fn split(
        direction: SplitDirection,
        first: SplitNode,
        second: SplitNode,
        ratio: f32,
        split_id: SplitId,
    ) -> Self {
        SplitNode::Split {
            direction,
            first: Box::new(first),
            second: Box::new(second),
            // Keep the stored ratio a valid fraction; the absolute
            // minimum-pane-size guard is applied at layout time
            // (see `clamp_first_to_min`), not as a fixed percentage floor.
            ratio: ratio.clamp(0.0, 1.0),
            split_id: ContainerId(split_id),
            fixed_first: None,
            fixed_second: None,
        }
    }

    /// Get the split ID for this node
    pub fn id(&self) -> SplitId {
        match self {
            Self::Leaf { split_id, .. } => split_id.0,
            Self::Split { split_id, .. } => split_id.0,
            Self::Grouped { split_id, .. } => split_id.0,
        }
    }

    /// Get the buffer ID if this is a leaf node
    pub fn buffer_id(&self) -> Option<BufferId> {
        match self {
            Self::Leaf { buffer_id, .. } => Some(*buffer_id),
            Self::Split { .. } | Self::Grouped { .. } => None,
        }
    }

    /// Find a split by ID (returns mutable reference).
    /// Grouped nodes are found by their `split_id`, and their inner
    /// layout is searched as well.
    pub fn find_mut(&mut self, target_id: SplitId) -> Option<&mut Self> {
        if self.id() == target_id {
            return Some(self);
        }

        match self {
            Self::Leaf { .. } => None,
            Self::Split { first, second, .. } => first
                .find_mut(target_id)
                .or_else(|| second.find_mut(target_id)),
            Self::Grouped { layout, .. } => layout.find_mut(target_id),
        }
    }

    /// Find a split by ID (returns immutable reference).
    /// Grouped nodes are found by their `split_id`, and their inner
    /// layout is searched as well.
    pub fn find(&self, target_id: SplitId) -> Option<&Self> {
        if self.id() == target_id {
            return Some(self);
        }

        match self {
            Self::Leaf { .. } => None,
            Self::Split { first, second, .. } => {
                first.find(target_id).or_else(|| second.find(target_id))
            }
            Self::Grouped { layout, .. } => layout.find(target_id),
        }
    }

    /// Find the parent container of a given split node.
    /// For a node inside a Grouped subtree, returns the container within
    /// the subtree (not the Grouped node itself).
    pub fn parent_container_of(&self, target_id: SplitId) -> Option<ContainerId> {
        match self {
            Self::Leaf { .. } => None,
            Self::Split {
                split_id,
                first,
                second,
                ..
            } => {
                if first.id() == target_id || second.id() == target_id {
                    Some(*split_id)
                } else {
                    first
                        .parent_container_of(target_id)
                        .or_else(|| second.parent_container_of(target_id))
                }
            }
            Self::Grouped { layout, .. } => layout.parent_container_of(target_id),
        }
    }

    /// The leaves this subtree shows, in the tree's order — first child before
    /// second, so left to right and top to bottom — without their rectangles.
    ///
    /// **The model answers which; layout answers where.** This subtree used
    /// to lay itself out to say where its leaves are, in a scratch `Ui<()>`
    /// that was a second layout of the grid the frame had already laid out.
    /// Where a pane is comes off that frame's tree now
    /// (`view::shell::geometry::PaneRects`, retained per window), and the
    /// partition never changes which leaves there are — so what the model
    /// still answers is this.
    pub fn visible_leaves(&self) -> Vec<(LeafId, BufferId)> {
        match self {
            Self::Leaf {
                buffer_id,
                split_id,
                ..
            } => vec![(*split_id, *buffer_id)],
            Self::Split { first, second, .. } => {
                let mut out = first.visible_leaves();
                out.extend(second.visible_leaves());
                out
            }
            Self::Grouped { layout, .. } => layout.visible_leaves(),
        }
    }

    /// Collect all split IDs in the tree
    pub fn all_split_ids(&self) -> Vec<SplitId> {
        let mut ids = vec![self.id()];
        match self {
            Self::Leaf { .. } => ids,
            Self::Split { first, second, .. } => {
                ids.extend(first.all_split_ids());
                ids.extend(second.all_split_ids());
                ids
            }
            Self::Grouped { layout, .. } => {
                ids.extend(layout.all_split_ids());
                ids
            }
        }
    }

    /// Collect only leaf split IDs (visible buffer splits, not container nodes).
    /// For Grouped nodes, returns the inner layout's leaves.
    pub fn leaf_split_ids(&self) -> Vec<LeafId> {
        match self {
            Self::Leaf { split_id, .. } => vec![*split_id],
            Self::Split { first, second, .. } => {
                let mut ids = first.leaf_split_ids();
                ids.extend(second.leaf_split_ids());
                ids
            }
            Self::Grouped { layout, .. } => layout.leaf_split_ids(),
        }
    }

    /// Count the number of leaf nodes (visible buffers).
    /// Grouped subtrees count their inner leaves.
    pub fn count_leaves(&self) -> usize {
        match self {
            Self::Leaf { .. } => 1,
            Self::Split { first, second, .. } => first.count_leaves() + second.count_leaves(),
            Self::Grouped { layout, .. } => layout.count_leaves(),
        }
    }
}

/// Minimum usable pane width, in columns.
///
/// A vertical split's separator eats one column; each child then needs enough
/// room to show a (truncated) tab label plus a little content. Ten columns
/// keeps a short filename tab and a handful of content cells legible, which is
/// about the floor for a pane to be worth showing at all.
pub const MIN_PANE_WIDTH: u16 = 10;

/// Minimum usable pane height, in rows.
///
/// A pane spends one row on its tab bar; three rows leaves the tab bar plus two
/// content rows, the smallest height where a pane is still usable rather than
/// just a header.
pub const MIN_PANE_HEIGHT: u16 = 3;

/// Clamp the first child's cell size so neither child of a split renders below
/// `min` cells.
///
/// `total` is the space shared by both children (the separator has already been
/// subtracted). Normally the first child is clamped to `[min, total - min]`, so
/// whatever the first child takes, the sibling keeps at least `min`. This is the
/// real guard on split sizing: the stored ratio is free to be anything in
/// `[0, 1]` (a plugin may ask for `0.99`), but at layout time the effective size
/// is pinned so the sibling never drops below the minimum.
///
/// Small-container fallback: when the container cannot give *both* children the
/// minimum (`total < 2 * min`), there is no size that satisfies the constraint.
/// Rather than collapse or hide a pane, we split the available space evenly
/// (`total / 2`) as a best effort so both panes stay as usable as the cramped
/// container allows. This never panics (e.g. `total == 0` yields `0`).
fn clamp_first_to_min(first: u16, total: u16, min: u16) -> u16 {
    if total < min.saturating_mul(2) {
        // Not enough room for both minimums — degrade to an even split.
        total / 2
    } else {
        first.clamp(min, total - min)
    }
}

/// Split a rectangle into two parts based on direction and ratio
/// Leaves 1 character space for the separator line between splits
#[cfg(test)]
fn split_rect(rect: Rect, direction: SplitDirection, ratio: f32) -> (Rect, Rect) {
    split_rect_ext(rect, direction, ratio, None, None)
}

pub(crate) fn split_rect_ext(
    rect: Rect,
    direction: SplitDirection,
    ratio: f32,
    fixed_first: Option<u16>,
    fixed_second: Option<u16>,
) -> (Rect, Rect) {
    match direction {
        SplitDirection::Horizontal => {
            // Split into top and bottom, with 1 line for separator
            let total_height = rect.height.saturating_sub(1); // Reserve 1 line for separator
            let first_height = if let Some(f) = fixed_first {
                f.min(total_height)
            } else if let Some(s) = fixed_second {
                total_height.saturating_sub(s.min(total_height))
            } else {
                // Convert the ratio to cells, then pin it so neither child
                // renders below the absolute minimum height (the sibling
                // always keeps at least MIN_PANE_HEIGHT rows).
                let raw = (total_height as f32 * ratio).round() as u16;
                clamp_first_to_min(raw, total_height, MIN_PANE_HEIGHT)
            };
            let second_height = total_height.saturating_sub(first_height);

            let first = Rect {
                x: rect.x,
                y: rect.y,
                width: rect.width,
                height: first_height,
            };

            let second = Rect {
                x: rect.x,
                y: rect.y + first_height + 1, // +1 for separator
                width: rect.width,
                height: second_height,
            };

            (first, second)
        }
        SplitDirection::Vertical => {
            // Split into left and right, with 1 column for separator
            let total_width = rect.width.saturating_sub(1); // Reserve 1 column for separator
            let first_width = if let Some(f) = fixed_first {
                f.min(total_width)
            } else if let Some(s) = fixed_second {
                total_width.saturating_sub(s.min(total_width))
            } else {
                // Convert the ratio to cells, then pin it so neither child
                // renders below the absolute minimum width (the sibling
                // always keeps at least MIN_PANE_WIDTH columns).
                let raw = (total_width as f32 * ratio).round() as u16;
                clamp_first_to_min(raw, total_width, MIN_PANE_WIDTH)
            };
            let second_width = total_width.saturating_sub(first_width);

            let first = Rect {
                x: rect.x,
                y: rect.y,
                width: first_width,
                height: rect.height,
            };

            let second = Rect {
                x: rect.x + first_width + 1, // +1 for separator
                y: rect.y,
                width: second_width,
                height: rect.height,
            };

            (first, second)
        }
    }
}

/// Manager for the split view system
///
/// **The buffers it names are buffer *tabs*, not what is on screen.** A
/// leaf's `buffer_id` is its pane's buffer tab (`SplitViewState::buffer_tab`),
/// kept in step with the view state by `Window::set_pane_buffer`. While the
/// pane shows a buffer group the tab is behind the group, and the tree cannot
/// tell: it holds no view states. So `visible_leaves`, `splits_for_buffer`,
/// `buffer_for_split`, `get_buffer_id` and `active_buffer_id` answer "which
/// buffer tab", and a caller asking what a pane *shows* asks the view state
/// (`SplitViewState::shown`) or the window (`Window::panes`,
/// `Window::buffer_panes`, `Window::effective_active_pair`).
#[derive(Debug)]
pub struct SplitManager {
    /// Root of the split tree
    root: SplitNode,

    /// Currently active split (receives input) — always a leaf
    active_split: LeafId,

    /// Next split ID to assign
    next_split_id: usize,

    /// Currently maximized split (if any). When set, only this split is visible.
    maximized_split: Option<SplitId>,

    /// Labels for leaf splits (e.g., "sidebar" to mark managed splits)
    labels: HashMap<SplitId, String>,

    /// LRU of leaves that have been the active split, oldest first.
    /// `set_active_split` pushes the new active and promotes any
    /// existing entry; `last_focused_where` lets callers query the
    /// history with an arbitrary predicate (e.g. "last leaf without
    /// `SplitRole::UtilityDock`" for file-open routing). Stale
    /// entries (leaves that have since been closed) are filtered at
    /// read time, not eagerly pruned.
    focus_history: Vec<LeafId>,
}

/// Cap on `SplitManager::focus_history` length. Mirrors the same cap
/// used by `SplitViewState::focus_history` (per-split tab focus).
const FOCUS_HISTORY_CAP: usize = 50;

impl SplitManager {
    /// Create a new split manager with a single buffer
    pub fn new(buffer_id: BufferId) -> Self {
        let split_id = SplitId(0);
        Self {
            root: SplitNode::leaf(buffer_id, split_id),
            active_split: LeafId(split_id),
            next_split_id: 1,
            maximized_split: None,
            labels: HashMap::new(),
            focus_history: vec![LeafId(split_id)],
        }
    }

    /// Get the root split node
    pub fn root(&self) -> &SplitNode {
        &self.root
    }

    /// Allocate a new unique split ID
    pub fn allocate_split_id(&mut self) -> SplitId {
        let id = SplitId(self.next_split_id);
        self.next_split_id += 1;
        id
    }

    /// Get the currently active split ID
    pub fn active_split(&self) -> LeafId {
        self.active_split
    }

    /// Set the active split (must be a leaf)
    pub fn set_active_split(&mut self, split_id: LeafId) -> bool {
        // Verify the split exists
        if self.root.find(split_id.into()).is_some() {
            self.active_split = split_id;
            // Promote (or insert) the new active leaf in the focus
            // LRU. Same dedup-and-push pattern as
            // `SplitViewState::focus_history` for tab focus.
            self.focus_history.retain(|leaf| *leaf != split_id);
            self.focus_history.push(split_id);
            if self.focus_history.len() > FOCUS_HISTORY_CAP {
                self.focus_history.remove(0);
            }
            true
        } else {
            false
        }
    }

    /// Role of a leaf split, or `None` if the leaf has no role tag or
    /// the id doesn't reference a leaf.
    pub fn leaf_role(&self, split_id: LeafId) -> Option<SplitRole> {
        self.root.find(split_id.into()).and_then(|node| node.role())
    }

    /// Walk the focus history newest-first and return the first leaf
    /// that satisfies `predicate` and still exists in the tree. Stale
    /// entries (leaves closed since they were focused) are skipped.
    ///
    /// Generic by design: callers compose the dock/role/label/buffer
    /// rule they care about. File-open routing uses
    /// `|leaf| mgr.leaf_role(leaf) != Some(SplitRole::UtilityDock)`;
    /// future panel-aware features can pass their own filters
    /// without touching this method.
    pub fn last_focused_where<F>(&self, mut predicate: F) -> Option<LeafId>
    where
        F: FnMut(LeafId) -> bool,
    {
        self.focus_history
            .iter()
            .rev()
            .copied()
            .find(|leaf| self.root.find((*leaf).into()).is_some() && predicate(*leaf))
    }

    /// The buffer tab of the active split (if it's a leaf) — behind the
    /// group, not on screen, while the split shows one. See `SplitManager`.
    pub fn active_buffer_id(&self) -> Option<BufferId> {
        self.root
            .find(self.active_split.into())
            .and_then(|node| node.buffer_id())
    }

    /// The buffer tab of a specific split (if it's a leaf) — not what it
    /// shows while it shows a group. See `SplitManager`.
    pub fn get_buffer_id(&self, split_id: SplitId) -> Option<BufferId> {
        self.root.find(split_id).and_then(|node| node.buffer_id())
    }

    /// Update the buffer ID of the active split
    pub fn set_active_buffer_id(&mut self, new_buffer_id: BufferId) -> bool {
        if let Some(SplitNode::Leaf { buffer_id, .. }) =
            self.root.find_mut(self.active_split.into())
        {
            *buffer_id = new_buffer_id;
            return true;
        }
        false
    }

    /// Update the buffer ID of a specific leaf split
    pub fn set_split_buffer(&mut self, leaf_id: LeafId, new_buffer_id: BufferId) {
        match self.root.find_mut(leaf_id.into()) {
            Some(SplitNode::Leaf { buffer_id, .. }) => {
                *buffer_id = new_buffer_id;
            }
            Some(SplitNode::Split { .. }) => {
                unreachable!("LeafId {:?} points to a container", leaf_id)
            }
            Some(SplitNode::Grouped { .. }) => {
                unreachable!("LeafId {:?} points to a Grouped node", leaf_id)
            }
            None => {
                unreachable!("LeafId {:?} not found in split tree", leaf_id)
            }
        }
    }

    // allocate_split_id is defined as pub earlier in this impl block

    /// Split the currently active pane
    pub fn split_active(
        &mut self,
        direction: SplitDirection,
        new_buffer_id: BufferId,
        ratio: f32,
    ) -> Result<LeafId, String> {
        self.split_active_positioned(direction, new_buffer_id, ratio, false)
    }

    pub fn split_active_positioned(
        &mut self,
        direction: SplitDirection,
        new_buffer_id: BufferId,
        ratio: f32,
        before: bool,
    ) -> Result<LeafId, String> {
        let active_id: SplitId = self.active_split.into();

        // Find the parent of the active split
        let result =
            self.replace_split_with_split(active_id, direction, new_buffer_id, ratio, before);

        if let Ok(new_split_id) = &result {
            // Set the new split as active
            self.active_split = *new_split_id;
        }
        result
    }

    /// Split the root of the tree (rather than the active leaf), so the
    /// new leaf becomes a sibling of the entire existing layout. Used
    /// by the Utility Dock so the dock spans the full width below any
    /// pre-existing horizontal-axis splits, instead of nesting under
    /// whichever pane happened to be active.
    ///
    /// `ratio` controls the first child's proportion. `before = false`
    /// places the new leaf after (right/bottom) the existing root.
    pub fn split_root_positioned(
        &mut self,
        direction: SplitDirection,
        new_buffer_id: BufferId,
        ratio: f32,
        before: bool,
    ) -> Result<LeafId, String> {
        let root_id = self.root.id();
        let result =
            self.replace_split_with_split(root_id, direction, new_buffer_id, ratio, before);
        if let Ok(new_split_id) = &result {
            self.active_split = *new_split_id;
        }
        result
    }

    /// Replace a split with a new split container.
    /// When `before` is true, the new buffer is placed as the first child (left/top).
    fn replace_split_with_split(
        &mut self,
        target_id: SplitId,
        direction: SplitDirection,
        new_buffer_id: BufferId,
        ratio: f32,
        before: bool,
    ) -> Result<LeafId, String> {
        // Pre-allocate all IDs before any borrowing
        let temp_id = self.allocate_split_id();
        let new_split_id = self.allocate_split_id();
        let new_leaf_id = self.allocate_split_id();

        // Special case: if target is root, replace root
        if self.root.id() == target_id {
            let old_root =
                std::mem::replace(&mut self.root, SplitNode::leaf(new_buffer_id, temp_id));
            let new_leaf = SplitNode::leaf(new_buffer_id, new_leaf_id);

            let (first, second) = if before {
                (new_leaf, old_root)
            } else {
                (old_root, new_leaf)
            };

            self.root = SplitNode::split(direction, first, second, ratio, new_split_id);

            return Ok(LeafId(new_leaf_id));
        }

        // Find and replace the target node
        if let Some(node) = self.root.find_mut(target_id) {
            let old_node = std::mem::replace(node, SplitNode::leaf(new_buffer_id, temp_id));
            let new_leaf = SplitNode::leaf(new_buffer_id, new_leaf_id);

            let (first, second) = if before {
                (new_leaf, old_node)
            } else {
                (old_node, new_leaf)
            };

            *node = SplitNode::split(direction, first, second, ratio, new_split_id);

            Ok(LeafId(new_leaf_id))
        } else {
            Err(format!("Split {:?} not found", target_id))
        }
    }

    /// Close a split pane (if not the last one)
    pub fn close_split(&mut self, split_id: LeafId) -> Result<(), String> {
        // Can't close if it's the only split
        if self.root.count_leaves() <= 1 {
            return Err("Cannot close the last split".to_string());
        }

        // Can't close if it's the root and root is a leaf
        if self.root.id() == split_id.into() && self.root.buffer_id().is_some() {
            return Err("Cannot close the only split".to_string());
        }

        // If the split being closed is maximized, unmaximize first
        if self.maximized_split == Some(split_id.into()) {
            self.maximized_split = None;
        }

        // Collect all split IDs that will be removed (the target and its children)
        let removed_ids: Vec<SplitId> = self
            .root
            .find(split_id.into())
            .map(|node| node.all_split_ids())
            .unwrap_or_default();

        // Find the parent of the split to close
        // This requires a parent-tracking traversal
        let result = self.remove_split_node(split_id.into());

        if result.is_ok() {
            // Clean up labels for all removed splits
            for id in &removed_ids {
                self.labels.remove(id);
            }

            // If we closed the active split, update active_split to another split
            if self.active_split == split_id {
                let leaf_ids = self.root.leaf_split_ids();
                if let Some(&first_leaf) = leaf_ids.first() {
                    self.active_split = first_leaf;
                }
            }

            // A collapse can strand the dock's role on the sole root leaf,
            // which is now an ordinary editor pane (#2415).
            self.clear_root_leaf_role();
        }

        result
    }

    /// Remove a split node from the tree
    fn remove_split_node(&mut self, target_id: SplitId) -> Result<(), String> {
        // Special case: removing root
        if self.root.id() == target_id {
            if let SplitNode::Split { first, .. } = &self.root {
                // Replace root with the other child
                // Choose first child arbitrarily
                self.root = (**first).clone();
                return Ok(());
            }
        }

        // Recursively find and remove
        Self::remove_child_static(&mut self.root, target_id)
    }

    /// Helper to remove a child from a split node (static to avoid borrow issues)
    fn remove_child_static(node: &mut SplitNode, target_id: SplitId) -> Result<(), String> {
        match node {
            SplitNode::Leaf { .. } => Err("Target not found".to_string()),
            SplitNode::Grouped { layout, .. } => Self::remove_child_static(layout, target_id),
            SplitNode::Split { first, second, .. } => {
                // Check if either child is the target
                if first.id() == target_id {
                    // Replace this node with the second child
                    *node = (**second).clone();
                    Ok(())
                } else if second.id() == target_id {
                    // Replace this node with the first child
                    *node = (**first).clone();
                    Ok(())
                } else {
                    // Recurse into children
                    Self::remove_child_static(first, target_id)
                        .or_else(|_| Self::remove_child_static(second, target_id))
                }
            }
        }
    }

    /// Adjust the split ratio of a container
    pub fn adjust_ratio(&mut self, container_id: ContainerId, delta: f32) {
        match self.root.find_mut(container_id.into()) {
            Some(SplitNode::Split { ratio, .. }) => {
                // Store the raw fraction; layout enforces the absolute
                // minimum pane size, so resizing can approach the edge and
                // simply stops when the sibling would drop below the minimum.
                *ratio = (*ratio + delta).clamp(0.0, 1.0);
            }
            Some(SplitNode::Leaf { .. }) => {
                unreachable!("ContainerId {:?} points to a leaf", container_id)
            }
            Some(SplitNode::Grouped { .. }) => {
                unreachable!("ContainerId {:?} points to a Grouped node", container_id)
            }
            None => {
                unreachable!("ContainerId {:?} not found in split tree", container_id)
            }
        }
    }

    /// Find the parent container of a leaf
    pub fn parent_container_of(&self, leaf_id: LeafId) -> Option<ContainerId> {
        self.root.parent_container_of(leaf_id.into())
    }

    /// Which leaves are visible, in the tree's order, without asking where
    /// they are: only the maximized leaf when one is maximized (and it still
    /// exists), otherwise every leaf of the tree.
    ///
    /// **The set does not depend on the box.** Which leaves show is a fact
    /// about the tree and the maximized split alone; where they are is the
    /// layout's answer, read off the shell tree that placed them
    /// (`view::shell::geometry::PaneRects`, which `Window::visible_panes`
    /// pairs with this list). The model used to answer both at once by laying
    /// the grid out again in a box the caller supplied, and a caller that
    /// wanted only the set had to invent a rectangle to get it — an invented
    /// input whose value cannot matter is a claim that it might.
    pub fn visible_leaves(&self) -> Vec<(LeafId, BufferId)> {
        if let Some(maximized_id) = self.maximized_split {
            if let Some(SplitNode::Leaf {
                buffer_id,
                split_id,
                ..
            }) = self.root.find(maximized_id)
            {
                return vec![(*split_id, *buffer_id)];
            }
        }
        self.root.visible_leaves()
    }

    /// Get the current ratio of a split container
    pub fn get_ratio(&self, split_id: SplitId) -> Option<f32> {
        if let Some(SplitNode::Split { ratio, .. }) = self.root.find(split_id) {
            Some(*ratio)
        } else {
            None
        }
    }

    /// Set the exact ratio of a split container.
    ///
    /// Returns `true` if `container_id` resolved to a resizable `Split`
    /// node and the ratio was applied, `false` otherwise (a leaf,
    /// grouped, or unknown id). Plugin-supplied split ids are always
    /// leaves, so this must never panic on a non-`Split` node — it
    /// mirrors `set_fixed_size`'s graceful `if let` no-op (issue #2770).
    #[must_use]
    pub fn set_ratio(&mut self, container_id: ContainerId, new_ratio: f32) -> bool {
        if let Some(SplitNode::Split { ratio, .. }) = self.root.find_mut(container_id.into()) {
            // Store the plugin-supplied fraction as-is (within [0, 1]).
            // A request like 0.99 is honored as a ratio, but layout pins the
            // effective size so the sibling keeps at least the minimum pane
            // size instead of being clamped to a fixed 90%.
            *ratio = new_ratio.clamp(0.0, 1.0);
            true
        } else {
            false
        }
    }

    /// Distribute all visible splits evenly
    /// This sets the ratios of all container splits so that leaf splits get equal space
    pub fn distribute_splits_evenly(&mut self) {
        Self::distribute_node_evenly(&mut self.root);
    }

    /// Recursively distribute a node's splits evenly
    /// Returns the number of leaves in this subtree
    fn distribute_node_evenly(node: &mut SplitNode) -> usize {
        match node {
            SplitNode::Leaf { .. } => 1,
            SplitNode::Grouped { layout, .. } => Self::distribute_node_evenly(layout),
            SplitNode::Split {
                first,
                second,
                ratio,
                ..
            } => {
                let first_leaves = Self::distribute_node_evenly(first);
                let second_leaves = Self::distribute_node_evenly(second);
                let total_leaves = first_leaves + second_leaves;

                // Set ratio so each leaf gets equal space
                // ratio = proportion for first pane. The absolute
                // minimum-pane-size guard is applied at layout time, so we
                // store the exact proportion here (clamped only to [0, 1]).
                *ratio = (first_leaves as f32 / total_leaves as f32).clamp(0.0, 1.0);

                total_leaves
            }
        }
    }

    /// Navigate to the next split (circular)
    pub fn next_split(&mut self) {
        // Switching away from a maximized split would route focus to a
        // hidden leaf — only the maximized split is rendered — making
        // the cursor disappear (issue #1961). Restore the full layout
        // first. Mirrors the auto-unmaximize in `close_split`.
        self.maximized_split = None;
        let leaf_ids = self.root.leaf_split_ids();
        if let Some(pos) = leaf_ids.iter().position(|id| *id == self.active_split) {
            let next_pos = (pos + 1) % leaf_ids.len();
            self.active_split = leaf_ids[next_pos];
        }
    }

    /// Navigate to the previous split (circular)
    pub fn prev_split(&mut self) {
        // See `next_split` for why we clear the maximized state.
        self.maximized_split = None;
        let leaf_ids = self.root.leaf_split_ids();
        if let Some(pos) = leaf_ids.iter().position(|id| *id == self.active_split) {
            let prev_pos = if pos == 0 { leaf_ids.len() } else { pos } - 1;
            self.active_split = leaf_ids[prev_pos];
        }
    }

    /// The buffer group each visible pane is showing, by the pane showing
    /// it — the shape `view::shell::splits::Splits::groups` takes.
    ///
    /// A group's layout lives in `grouped_subtrees`, keyed by the *group's*
    /// leaf, and a pane names the group it shows through its view state's
    /// `shown_group_tab`. This is the one join of the two; the frame's
    /// description and the session preview's offscreen layout both take it.
    pub fn pane_groups(
        &self,
        view_states: &HashMap<LeafId, SplitViewState>,
        grouped_subtrees: &HashMap<LeafId, SplitNode>,
    ) -> HashMap<LeafId, SplitNode> {
        self.visible_leaves()
            .into_iter()
            .filter_map(|(leaf, _)| {
                let group = view_states.get(&leaf)?.shown_group_tab()?;
                Some((leaf, grouped_subtrees.get(&group)?.clone()))
            })
            .collect()
    }

    /// Get all split IDs that display a specific buffer.
    ///
    /// A question about the leaf set, answered from the leaf set. It used to
    /// lay the grid out in a 1×1 probe to get the same list — which put a
    /// scratch layout on the render path once per pane per frame, through
    /// `update_menu_context`'s "same buffer in another split" check.
    pub fn splits_for_buffer(&self, target_buffer_id: BufferId) -> Vec<LeafId> {
        self.root
            .visible_leaves()
            .into_iter()
            .filter(|(_, buffer_id)| *buffer_id == target_buffer_id)
            .map(|(split_id, _)| split_id)
            .collect()
    }

    /// Get the buffer ID for a specific leaf split. See
    /// [`Self::splits_for_buffer`] for why this walks the tree rather than
    /// laying it out.
    pub fn buffer_for_split(&self, target_split_id: LeafId) -> Option<BufferId> {
        self.root
            .visible_leaves()
            .into_iter()
            .find(|(split_id, _)| *split_id == target_split_id)
            .map(|(_, buffer_id)| buffer_id)
    }

    /// Maximize the active split (hide all other splits temporarily)
    /// Returns Ok(()) if successful, Err if there's only one split
    pub fn maximize_split(&mut self) -> Result<(), String> {
        // Can't maximize if there's only one split
        if self.root.count_leaves() <= 1 {
            return Err("Cannot maximize: only one split exists".to_string());
        }

        // Can't maximize if already maximized
        if self.maximized_split.is_some() {
            return Err("A split is already maximized".to_string());
        }

        // Maximize the active split
        self.maximized_split = Some(self.active_split.into());
        Ok(())
    }

    /// Unmaximize the currently maximized split (restore all splits)
    /// Returns Ok(()) if successful, Err if no split is maximized
    pub fn unmaximize_split(&mut self) -> Result<(), String> {
        if self.maximized_split.is_none() {
            return Err("No split is maximized".to_string());
        }

        self.maximized_split = None;
        Ok(())
    }

    /// Check if a split is currently maximized
    pub fn is_maximized(&self) -> bool {
        self.maximized_split.is_some()
    }

    /// Get the currently maximized split ID (if any)
    pub fn maximized_split(&self) -> Option<SplitId> {
        self.maximized_split
    }

    /// Toggle maximize state for the active split
    /// If maximized, unmaximize. If not maximized, maximize.
    /// Returns true if maximized, false if ununmaximized.
    pub fn toggle_maximize(&mut self) -> Result<bool, String> {
        if self.is_maximized() {
            self.unmaximize_split()?;
            Ok(false)
        } else {
            self.maximize_split()?;
            Ok(true)
        }
    }

    /// Toggle maximize state for a specific leaf split.
    ///
    /// Used by the mouse handler so that clicking a split's maximize
    /// button targets that split rather than whichever split happens
    /// to be active. When already maximized, this unmaximizes regardless
    /// of which leaf was passed (only the maximized split's chrome is
    /// visible while maximized, so the click can only land on it).
    pub fn toggle_maximize_for(&mut self, target: LeafId) -> Result<bool, String> {
        if self.is_maximized() {
            self.unmaximize_split()?;
            Ok(false)
        } else {
            if self.root.count_leaves() <= 1 {
                return Err("Cannot maximize: only one split exists".to_string());
            }
            if self.root.find(target.into()).is_none() {
                return Err("Cannot maximize: split not found".to_string());
            }
            self.maximized_split = Some(target.into());
            Ok(true)
        }
    }

    /// Get all leaf split IDs that belong to a specific sync group
    pub fn get_splits_in_group(
        &self,
        group_id: u32,
        view_states: &std::collections::HashMap<LeafId, SplitViewState>,
    ) -> Vec<LeafId> {
        self.root
            .leaf_split_ids()
            .into_iter()
            .filter(|id| {
                view_states
                    .get(id)
                    .and_then(|vs| vs.sync_group)
                    .is_some_and(|g| g == group_id)
            })
            .collect()
    }

    // === Split labels ===

    /// Set a label on a leaf split (e.g., "sidebar")
    pub fn set_label(&mut self, split_id: LeafId, label: String) {
        self.labels.insert(split_id.into(), label);
    }

    /// Remove a label from a split
    pub fn clear_label(&mut self, split_id: SplitId) {
        self.labels.remove(&split_id);
    }

    /// Get the label for a split (if any)
    pub fn get_label(&self, split_id: SplitId) -> Option<&str> {
        self.labels.get(&split_id).map(|s| s.as_str())
    }

    /// Get all split labels (for workspace serialization)
    pub fn labels(&self) -> &HashMap<SplitId, String> {
        &self.labels
    }

    /// Set the role tag on a leaf. No-op if `split_id` is not a leaf.
    /// Caller is responsible for the "at most one leaf per role" invariant
    /// — call `clear_role` on the previous holder first.
    pub fn set_leaf_role(&mut self, split_id: LeafId, new_role: Option<SplitRole>) {
        if let Some(node) = self.root.find_mut(split_id.into()) {
            node.set_role(new_role);
        }
    }

    /// Find the unique leaf carrying the given role, if any.
    pub fn find_leaf_by_role(&self, target: SplitRole) -> Option<LeafId> {
        fn walk(node: &SplitNode, target: SplitRole) -> Option<LeafId> {
            match node {
                SplitNode::Leaf {
                    role: Some(r),
                    split_id,
                    ..
                } if *r == target => Some(*split_id),
                SplitNode::Leaf { .. } => None,
                SplitNode::Split { first, second, .. } => {
                    walk(first, target).or_else(|| walk(second, target))
                }
                SplitNode::Grouped { layout, .. } => walk(layout, target),
            }
        }
        walk(&self.root, target)
    }

    /// Clear any leaf currently carrying the given role. Returns the leaf
    /// id whose role was cleared, if one was found. Used to enforce the
    /// "at most one leaf per role" invariant when transferring a role.
    pub fn clear_role(&mut self, target: SplitRole) -> Option<LeafId> {
        let leaf = self.find_leaf_by_role(target)?;
        self.set_leaf_role(leaf, None);
        Some(leaf)
    }

    /// Enforce the invariant that the root leaf never carries a role tag.
    ///
    /// A role tag (the Utility Dock) only means anything on a leaf *beside*
    /// editor splits. Once a collapse leaves it as the sole root leaf, a
    /// stale tag routes every later dock open into it as a full-window tab,
    /// and workspace persistence makes that permanent (#2415). Returns
    /// whether a tag was cleared.
    pub fn clear_root_leaf_role(&mut self) -> bool {
        if let SplitNode::Leaf { role, .. } = &mut self.root {
            if role.is_some() {
                tracing::info!(
                    "Clearing role {:?} from sole root leaf (a root leaf cannot be a dock)",
                    role
                );
                *role = None;
                return true;
            }
        }
        false
    }

    /// Find the first leaf split with the given label
    pub fn find_split_by_label(&self, label: &str) -> Option<LeafId> {
        self.root
            .leaf_split_ids()
            .into_iter()
            .find(|id| self.labels.get(&(*id).into()).is_some_and(|l| l == label))
    }

    /// Find the first leaf split without a label
    pub fn find_unlabeled_leaf(&self) -> Option<LeafId> {
        self.root
            .leaf_split_ids()
            .into_iter()
            .find(|id| !self.labels.contains_key(&(*id).into()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Only an unwrapped Source view with horizontal scroll on shares its
    /// column: scroll sync copies a column to (and from) nothing else.
    #[test]
    fn only_an_unwrapped_scrollable_source_view_shares_horizontal_scroll() {
        let unwrapped = || {
            let mut state = BufferViewState::new(80, 24);
            state.viewport.line_wrap_enabled = false;
            state
        };
        assert!(unwrapped().shares_horizontal_scroll());

        let mut wrapped = unwrapped();
        wrapped.viewport.line_wrap_enabled = true;
        assert!(!wrapped.shares_horizontal_scroll());

        let mut panel = unwrapped();
        panel.viewport.horizontal_scroll_enabled = false;
        assert!(!panel.shares_horizontal_scroll());

        let mut page = unwrapped();
        page.activate_page_view(None);
        assert!(!page.shares_horizontal_scroll());
    }

    /// **A pane shows one tab, and the buffer behind a group is not on
    /// screen.** Showing a group leaves no shown buffer and no shown view
    /// state; the buffer tab stays behind it, with its state, to come back
    /// to — and a buffer tab changed meanwhile goes behind the group rather
    /// than onto the screen.
    #[test]
    fn a_pane_showing_a_group_shows_no_buffer() {
        let file = BufferId(1);
        let other = BufferId(2);
        let group = LeafId(SplitId(50));
        let panel = LeafId(SplitId(51));
        let mut vs = SplitViewState::with_buffer(80, 24, file);
        vs.show_group(group, panel);

        assert_eq!(vs.shown_buffer(), None);
        assert!(vs.shown_state().is_none());
        assert_eq!(vs.shown_group(), Some((group, panel)));
        assert_eq!(vs.active_target(), TabTarget::Group(group));
        assert_eq!(vs.buffer_tab(), file, "the file is behind the group");

        vs.set_buffer_tab(other);
        assert_eq!(vs.shown_buffer(), None, "a new buffer tab goes behind");
        assert_eq!(vs.buffer_tab(), other);

        vs.leave_group(group);
        assert_eq!(vs.shown_buffer(), Some(other));
        assert!(vs.shown_state().is_some());
    }

    /// There is no focused panel without a group, and closing the group
    /// takes its focus with it.
    #[test]
    fn a_group_panel_is_focused_only_inside_a_shown_group() {
        let file = BufferId(1);
        let group = LeafId(SplitId(50));
        let mut vs = SplitViewState::with_buffer(80, 24, file);
        vs.focus_group_panel(LeafId(SplitId(51)));
        assert_eq!(vs.shown(), Shown::Buffer(file));

        vs.add_group(group);
        vs.show_group(group, LeafId(SplitId(51)));
        vs.focus_group_panel(LeafId(SplitId(52)));
        assert_eq!(vs.shown_group(), Some((group, LeafId(SplitId(52)))));

        vs.remove_group(group);
        assert_eq!(vs.shown(), Shown::Buffer(file));
        assert_eq!(vs.shown_group(), None);
    }

    /// **A group shown in a buffer's tab leaves the tab the buffer's.** The
    /// pane's tabs are the buffers' only, and the active one is the file's
    /// while its tab shows the group; going to another tab and back shows the
    /// group again, with the panel last focused; removing the group gives the
    /// tab back to the file.
    #[test]
    fn a_group_shown_in_a_buffers_tab_leaves_the_tab_the_buffers() {
        let file = BufferId(1);
        let other = BufferId(2);
        let group = LeafId(SplitId(50));
        let (source, preview) = (LeafId(SplitId(51)), LeafId(SplitId(52)));
        let mut vs = SplitViewState::with_buffer(80, 24, other);
        vs.add_buffer(file);
        vs.show_in_tab(file, group, source);

        assert_eq!(
            vs.open_buffers,
            [TabTarget::Buffer(other), TabTarget::Buffer(file)]
        );
        assert_eq!(vs.active_target(), TabTarget::Buffer(file));
        assert_eq!(vs.shown_group(), Some((group, source)));
        assert!(vs.has_group(group));

        vs.focus_group_panel(preview);
        vs.show_buffer(other);
        assert_eq!(vs.shown(), Shown::Buffer(other));
        vs.show_buffer(file);
        assert_eq!(vs.shown_group(), Some((group, preview)));
        assert_eq!(vs.active_target(), TabTarget::Buffer(file));

        // Switching tabs underneath (`set_buffer_tab`) leaves the tab's group.
        vs.set_buffer_tab(other);
        assert_eq!(vs.shown(), Shown::Buffer(other));

        vs.show_buffer(file);
        vs.remove_group(group);
        assert_eq!(vs.shown(), Shown::Buffer(file));
        assert!(!vs.has_group(group));
        vs.show_buffer(other);
        vs.show_buffer(file);
        assert_eq!(
            vs.shown(),
            Shown::Buffer(file),
            "the tab is the file's again"
        );
    }

    /// A group with a tab of its own is not on a buffer's tab, and a group
    /// in a buffer's tab is gone from the pane with that tab.
    #[test]
    fn a_group_in_a_tab_goes_with_the_tab() {
        let file = BufferId(1);
        let other = BufferId(2);
        let (own, in_tab) = (LeafId(SplitId(50)), LeafId(SplitId(60)));
        let mut vs = SplitViewState::with_buffer(80, 24, file);
        vs.add_buffer(other);
        vs.add_group(own);
        vs.show_group(own, LeafId(SplitId(51)));
        assert_eq!(vs.active_target(), TabTarget::Group(own));

        vs.show_in_tab(file, in_tab, LeafId(SplitId(61)));
        assert_eq!(vs.group_in_tab(file), Some(in_tab));
        vs.show_buffer(other);
        vs.remove_buffer(file);
        assert_eq!(vs.group_in_tab(file), None);
        assert!(!vs.has_group(in_tab));
        assert!(vs.has_group(own), "the group with its own tab stays");
    }

    /// A group with a tab of its own opened over a buffer's tab that shows
    /// a group: closing it goes back to what that tab shows, the group.
    #[test]
    fn leaving_a_group_goes_back_to_what_the_tab_shows() {
        let file = BufferId(1);
        let (in_tab, own) = (LeafId(SplitId(50)), LeafId(SplitId(60)));
        let mut vs = SplitViewState::with_buffer(80, 24, file);
        vs.show_in_tab(file, in_tab, LeafId(SplitId(51)));
        vs.add_group(own);
        vs.show_group(own, LeafId(SplitId(61)));
        assert_eq!(vs.active_target(), TabTarget::Group(own));

        vs.remove_group(own);
        assert_eq!(vs.shown_group(), Some((in_tab, LeafId(SplitId(51)))));
        assert_eq!(vs.active_target(), TabTarget::Buffer(file));
    }

    /// Removing the tab a group is shown in takes the group off the screen
    /// with it: the next tab is shown, not the group behind it.
    #[test]
    fn removing_a_tab_takes_its_group_off_the_screen() {
        let file = BufferId(1);
        let other = BufferId(2);
        let group = LeafId(SplitId(50));
        let mut vs = SplitViewState::with_buffer(80, 24, other);
        vs.add_buffer(file);
        vs.show_in_tab(file, group, LeafId(SplitId(51)));

        vs.remove_buffer(file);
        assert_eq!(vs.shown_group(), None);
        vs.set_buffer_tab(other);
        assert_eq!(vs.shown(), Shown::Buffer(other));
        assert!(!vs.has_group(group));
    }

    /// The buffer tab's view state cannot be dropped from outside, whether
    /// the tab is shown or behind a group.
    #[test]
    fn the_buffer_tab_keeps_its_view_state() {
        let file = BufferId(1);
        let other = BufferId(2);
        let mut vs = SplitViewState::with_buffer(80, 24, file);
        vs.ensure_buffer_state(other);
        vs.show_group(LeafId(SplitId(50)), LeafId(SplitId(51)));

        assert!(vs.take_buffer_state(file).is_none());
        vs.retain_buffer_states(|_| false);
        vs.remove_buffer(file);
        assert!(vs.has_buffer_state(file));
        assert!(!vs.has_buffer_state(other));
        // Still reachable by name, for switching back.
        let _ = vs.buffer_tab_state();
    }

    /// The two fold-indicator overrides are a precedence, not a single flag:
    /// a plugin supplies the default, the user's own toggle overrules it, and
    /// with neither set the arrows show. Getting this backwards would either
    /// let compose mode silently discard a deliberate setting, or leave
    /// "Toggle Folding Indicators" doing nothing while composing.
    #[test]
    fn test_fold_indicator_precedence() {
        let mut vs = BufferViewState::new(80, 24);
        assert!(vs.fold_indicators_visible(), "default is on");

        vs.fold_indicators_plugin_override = Some(false);
        assert!(
            !vs.fold_indicators_visible(),
            "a plugin can hide them when the user has no opinion",
        );

        vs.fold_indicators_override = Some(true);
        assert!(
            vs.fold_indicators_visible(),
            "the user's own choice overrules the plugin's",
        );

        vs.fold_indicators_plugin_override = None;
        assert!(
            vs.fold_indicators_visible(),
            "withdrawing the plugin's opinion leaves the user's choice standing",
        );

        vs.fold_indicators_override = Some(false);
        vs.fold_indicators_plugin_override = Some(true);
        assert!(
            !vs.fold_indicators_visible(),
            "a user who hid them keeps them hidden whatever the plugin says",
        );
    }

    #[test]
    fn test_create_split_manager() {
        let buffer_id = BufferId(0);
        let manager = SplitManager::new(buffer_id);

        assert_eq!(manager.active_buffer_id(), Some(buffer_id));
        assert_eq!(manager.root().count_leaves(), 1);
    }

    #[test]
    fn test_horizontal_split() {
        let buffer_a = BufferId(0);
        let buffer_b = BufferId(1);

        let mut manager = SplitManager::new(buffer_a);
        let result = manager.split_active(SplitDirection::Horizontal, buffer_b, 0.5);

        assert!(result.is_ok());
        assert_eq!(manager.root().count_leaves(), 2);
    }

    #[test]
    fn test_vertical_split() {
        let buffer_a = BufferId(0);
        let buffer_b = BufferId(1);

        let mut manager = SplitManager::new(buffer_a);
        let result = manager.split_active(SplitDirection::Vertical, buffer_b, 0.5);

        assert!(result.is_ok());
        assert_eq!(manager.root().count_leaves(), 2);
    }

    #[test]
    fn test_nested_splits() {
        let buffer_a = BufferId(0);
        let buffer_b = BufferId(1);
        let buffer_c = BufferId(2);

        let mut manager = SplitManager::new(buffer_a);

        // Split horizontally
        manager
            .split_active(SplitDirection::Horizontal, buffer_b, 0.5)
            .unwrap();

        // Split the second pane vertically
        manager
            .split_active(SplitDirection::Vertical, buffer_c, 0.5)
            .unwrap();

        assert_eq!(manager.root().count_leaves(), 3);
    }

    #[test]
    fn test_close_split() {
        let buffer_a = BufferId(0);
        let buffer_b = BufferId(1);

        let mut manager = SplitManager::new(buffer_a);
        let new_split = manager
            .split_active(SplitDirection::Horizontal, buffer_b, 0.5)
            .unwrap();

        assert_eq!(manager.root().count_leaves(), 2);

        // Close the new split
        let result = manager.close_split(new_split);
        assert!(result.is_ok());
        assert_eq!(manager.root().count_leaves(), 1);
    }

    #[test]
    fn test_cannot_close_last_split() {
        let buffer_a = BufferId(0);
        let mut manager = SplitManager::new(buffer_a);

        let result = manager.close_split(manager.active_split());
        assert!(result.is_err());
    }

    #[test]
    fn test_close_split_clears_role_stranded_on_root_leaf() {
        // Regression for #2415: closing the editor leaf collapses the tree
        // onto the dock leaf, which must shed its role.
        let editor_buffer = BufferId(0);
        let dock_buffer = BufferId(1);

        let mut manager = SplitManager::new(editor_buffer);
        let editor_leaf = manager.active_split();
        let dock_leaf = manager
            .split_root_positioned(SplitDirection::Horizontal, dock_buffer, 0.7, false)
            .unwrap();
        manager.set_leaf_role(dock_leaf, Some(SplitRole::UtilityDock));
        assert_eq!(
            manager.find_leaf_by_role(SplitRole::UtilityDock),
            Some(dock_leaf)
        );

        manager.close_split(editor_leaf).unwrap();

        assert_eq!(manager.root().count_leaves(), 1);
        assert_eq!(
            manager.find_leaf_by_role(SplitRole::UtilityDock),
            None,
            "a sole root leaf must not keep the UtilityDock role"
        );
        assert_eq!(manager.leaf_role(dock_leaf), None);
    }

    #[test]
    fn test_close_split_keeps_dock_role_when_editor_leaves_remain() {
        // The dock is still a panel beside a surviving editor pane (#2415).
        let mut manager = SplitManager::new(BufferId(0));
        let editor_a = manager.active_split();
        let editor_b = manager
            .split_active(SplitDirection::Vertical, BufferId(1), 0.5)
            .unwrap();
        let dock_leaf = manager
            .split_root_positioned(SplitDirection::Horizontal, BufferId(2), 0.7, false)
            .unwrap();
        manager.set_leaf_role(dock_leaf, Some(SplitRole::UtilityDock));

        manager.close_split(editor_b).unwrap();

        assert!(manager.root().leaf_split_ids().contains(&editor_a));
        assert_eq!(
            manager.find_leaf_by_role(SplitRole::UtilityDock),
            Some(dock_leaf),
            "the dock role must survive while another editor leaf exists"
        );
    }

    #[test]
    fn test_clear_root_leaf_role_heals_a_restored_poisoned_tree() {
        // A workspace saved before the collapse invariant existed rebuilds
        // into exactly this shape, so restore calls the sanitizer directly
        // rather than re-deriving it from a close (#2415).
        let mut manager = SplitManager::new(BufferId(0));
        let sole_leaf = manager.active_split();
        manager.set_leaf_role(sole_leaf, Some(SplitRole::UtilityDock));

        assert!(manager.clear_root_leaf_role(), "a role was there to clear");
        assert_eq!(manager.leaf_role(sole_leaf), None);
        assert!(
            !manager.clear_root_leaf_role(),
            "a healthy tree reports nothing to clear"
        );
    }

    #[test]
    fn test_clear_root_leaf_role_leaves_a_real_dock_alone() {
        // The sanitizer runs unconditionally after restore, so it must be
        // inert on a tree whose dock sits beside an editor pane.
        let mut manager = SplitManager::new(BufferId(0));
        let dock_leaf = manager
            .split_root_positioned(SplitDirection::Horizontal, BufferId(1), 0.7, false)
            .unwrap();
        manager.set_leaf_role(dock_leaf, Some(SplitRole::UtilityDock));

        assert!(!manager.clear_root_leaf_role());
        assert_eq!(
            manager.find_leaf_by_role(SplitRole::UtilityDock),
            Some(dock_leaf)
        );
    }

    #[test]
    fn test_set_ratio_on_leaf_is_graceful_noop() {
        // Regression for #2770: a plugin's `setSplitRatio` always arrives
        // with a *leaf* split id (every plugin-visible split id is a leaf).
        // `handle_set_split_ratio` wraps it in a `ContainerId` and calls
        // `set_ratio`, which used to `unreachable!` on a non-Split node and
        // abort the whole editor. It must instead be a graceful no-op that
        // reports failure — mirroring `set_fixed_size`.
        let mut manager = SplitManager::new(BufferId(0));
        let leaf_id: SplitId = manager.active_split().into();

        assert!(
            !manager.set_ratio(ContainerId(leaf_id), 0.7),
            "set_ratio on a leaf split id must return false, not panic"
        );

        // An id that isn't in the tree at all is equally graceful.
        assert!(
            !manager.set_ratio(ContainerId(SplitId(9999)), 0.7),
            "set_ratio on an unknown split id must return false, not panic"
        );
    }

    #[test]
    fn test_set_ratio_on_container_applies_and_clamps() {
        let mut manager = SplitManager::new(BufferId(0));
        manager
            .split_active(SplitDirection::Horizontal, BufferId(1), 0.5)
            .unwrap();

        // After a split the root is a resizable Split container.
        let container_id = manager.root().id();
        assert!(
            manager.set_ratio(ContainerId(container_id), 0.7),
            "set_ratio on a real container must return true"
        );
        assert_eq!(manager.get_ratio(container_id), Some(0.7));

        // The stored ratio is now the raw fraction (only clamped to [0, 1]);
        // the absolute minimum-pane-size guard lives at layout time, not as a
        // fixed percentage floor. A plugin asking for 0.99 keeps 0.99.
        assert!(manager.set_ratio(ContainerId(container_id), 0.99));
        assert_eq!(manager.get_ratio(container_id), Some(0.99));

        // Out-of-range values are still pinned to a valid fraction.
        assert!(manager.set_ratio(ContainerId(container_id), 1.5));
        assert_eq!(manager.get_ratio(container_id), Some(1.0));
        assert!(manager.set_ratio(ContainerId(container_id), -0.5));
        assert_eq!(manager.get_ratio(container_id), Some(0.0));
    }

    #[test]
    fn test_leaf_resolves_to_parent_container_for_ratio() {
        // Follow-up to #2774 (#2770): plugins only ever hold *leaf* split
        // ids, so `setSplitRatio` must resolve a leaf to its parent
        // container. Here we exercise the building blocks
        // (`parent_container_of` + `set_ratio`) that `handle_set_split_ratio`
        // composes.
        let mut manager = SplitManager::new(BufferId(0));
        let new_leaf = manager
            .split_active(SplitDirection::Horizontal, BufferId(1), 0.5)
            .unwrap();
        let new_leaf_id: SplitId = new_leaf.into();

        // The leaf itself is not a container: setting its ratio directly fails.
        assert!(
            !manager.set_ratio(ContainerId(new_leaf_id), 0.75),
            "a leaf split id is not a resizable container"
        );

        // But it resolves to the parent Split container...
        let parent = manager
            .parent_container_of(LeafId(new_leaf_id))
            .expect("a split leaf must have a parent container");

        // ...and setting the parent's ratio applies. The stored ratio is the
        // raw fraction (only clamped to [0, 1]); the absolute minimum-pane-size
        // guard is applied at layout time, so a plugin's 0.99 is preserved and
        // the sibling is kept >= min when the split is actually rendered
        // (see the `split_rect` layout tests), not pinned to a fixed 90%.
        assert!(manager.set_ratio(parent, 0.75));
        assert_eq!(manager.get_ratio(parent.into()), Some(0.75));
        assert!(manager.set_ratio(parent, 0.99));
        assert_eq!(manager.get_ratio(parent.into()), Some(0.99));
    }

    #[test]
    fn test_lone_top_level_leaf_has_no_parent_container() {
        // A single un-split pane has no parent container, so there is no
        // resizable divider — resolution must yield `None` (a graceful
        // `false` no-op in `handle_set_split_ratio`), never a panic.
        let manager = SplitManager::new(BufferId(0));
        let lone_leaf: SplitId = manager.active_split().into();
        assert_eq!(manager.parent_container_of(LeafId(lone_leaf)), None);
    }

    #[test]
    fn test_split_rect_horizontal() {
        let rect = Rect {
            x: 0,
            y: 0,
            width: 100,
            height: 100,
        };

        let (first, second) = split_rect(rect, SplitDirection::Horizontal, 0.5);

        // With 1 line reserved for separator: (100-1)/2 = 49.5 rounds to 50 and 49
        assert_eq!(first.height, 50);
        assert_eq!(second.height, 49);
        assert_eq!(first.width, 100);
        assert_eq!(second.width, 100);
        assert_eq!(first.y, 0);
        assert_eq!(second.y, 51); // first.y + first.height + 1 (separator)
    }

    #[test]
    fn test_split_rect_vertical() {
        let rect = Rect {
            x: 0,
            y: 0,
            width: 100,
            height: 100,
        };

        let (first, second) = split_rect(rect, SplitDirection::Vertical, 0.5);

        // With 1 column reserved for separator: (100-1)/2 = 49.5 rounds to 50 and 49
        assert_eq!(first.width, 50);
        assert_eq!(second.width, 49);
        assert_eq!(first.height, 100);
        assert_eq!(second.height, 100);
        assert_eq!(first.x, 0);
        assert_eq!(second.x, 51); // first.x + first.width + 1 (separator)
    }

    // === Absolute minimum pane-size clamp tests ===

    #[test]
    fn test_clamp_first_to_min_pins_both_children() {
        // Normal case: first child is clamped into [min, total - min].
        assert_eq!(clamp_first_to_min(0, 100, 10), 10); // floor
        assert_eq!(clamp_first_to_min(100, 100, 10), 90); // ceiling (sibling keeps min)
        assert_eq!(clamp_first_to_min(50, 100, 10), 50); // unaffected in-range value
        assert_eq!(clamp_first_to_min(5, 100, 10), 10);
        assert_eq!(clamp_first_to_min(95, 100, 10), 90);
    }

    #[test]
    fn test_clamp_first_to_min_small_container_fallback() {
        // total < 2*min: cannot satisfy both minimums, degrade to even split.
        assert_eq!(clamp_first_to_min(0, 15, 10), 7); // 15/2
        assert_eq!(clamp_first_to_min(15, 15, 10), 7); // request ignored, even split
        assert_eq!(clamp_first_to_min(3, 5, 10), 2); // 5/2
        assert_eq!(clamp_first_to_min(0, 0, 10), 0); // never panics
        assert_eq!(clamp_first_to_min(1, 1, 10), 0);
    }

    #[test]
    fn test_layout_never_renders_child_below_min_width() {
        // An extreme ratio (plugin asks for 0.99) must not starve the sibling:
        // the second child keeps at least MIN_PANE_WIDTH columns.
        let rect = Rect {
            x: 0,
            y: 0,
            width: 100,
            height: 40,
        };
        let (first, second) = split_rect(rect, SplitDirection::Vertical, 0.99);
        assert!(
            second.width >= MIN_PANE_WIDTH,
            "sibling width {} must be >= {}",
            second.width,
            MIN_PANE_WIDTH
        );
        assert!(first.width >= MIN_PANE_WIDTH);
        // total = 99; first pinned to 99 - MIN_PANE_WIDTH = 89, second = 10.
        assert_eq!(first.width, 100 - 1 - MIN_PANE_WIDTH);
        assert_eq!(second.width, MIN_PANE_WIDTH);

        // The symmetric case: ratio 0.0 must leave the first child >= min.
        let (first, second) = split_rect(rect, SplitDirection::Vertical, 0.0);
        assert_eq!(first.width, MIN_PANE_WIDTH);
        assert!(second.width >= MIN_PANE_WIDTH);
    }

    #[test]
    fn test_layout_never_renders_child_below_min_height() {
        let rect = Rect {
            x: 0,
            y: 0,
            width: 80,
            height: 40,
        };
        let (first, second) = split_rect(rect, SplitDirection::Horizontal, 0.99);
        assert!(second.height >= MIN_PANE_HEIGHT);
        assert!(first.height >= MIN_PANE_HEIGHT);
        assert_eq!(second.height, MIN_PANE_HEIGHT);

        let (first, second) = split_rect(rect, SplitDirection::Horizontal, 0.0);
        assert_eq!(first.height, MIN_PANE_HEIGHT);
        assert!(second.height >= MIN_PANE_HEIGHT);
    }

    #[test]
    fn test_layout_small_container_degrades_evenly() {
        // A vertical container too narrow for two MIN_PANE_WIDTH panes
        // (available < 2*min) splits its space evenly instead of hiding one.
        let rect = Rect {
            x: 0,
            y: 0,
            width: 15, // total = 14 after separator, < 2*MIN_PANE_WIDTH (20)
            height: 40,
        };
        let (first, second) = split_rect(rect, SplitDirection::Vertical, 0.99);
        // total = 14 -> first = 7, second = 7. Neither collapses to zero.
        assert_eq!(first.width, 7);
        assert_eq!(second.width, 7);
        assert!(first.width > 0 && second.width > 0);
    }

    // === Split label tests ===

    #[test]
    fn test_set_and_get_label() {
        let mut manager = SplitManager::new(BufferId(0));
        let split = manager.active_split();

        assert_eq!(manager.get_label(split.into()), None);

        manager.set_label(split, "sidebar".to_string());
        assert_eq!(manager.get_label(split.into()), Some("sidebar"));
    }

    #[test]
    fn test_clear_label() {
        let mut manager = SplitManager::new(BufferId(0));
        let split = manager.active_split();

        manager.set_label(split, "sidebar".to_string());
        assert!(manager.get_label(split.into()).is_some());

        manager.clear_label(split.into());
        assert_eq!(manager.get_label(split.into()), None);
    }

    #[test]
    fn test_find_split_by_label() {
        let mut manager = SplitManager::new(BufferId(0));
        let first_split = manager.active_split();

        let second_split = manager
            .split_active(SplitDirection::Vertical, BufferId(1), 0.5)
            .unwrap();

        manager.set_label(first_split, "sidebar".to_string());

        assert_eq!(manager.find_split_by_label("sidebar"), Some(first_split));
        assert_eq!(manager.find_split_by_label("terminal"), None);

        // The second split has no label
        assert_ne!(manager.find_split_by_label("sidebar"), Some(second_split));
    }

    #[test]
    fn test_find_unlabeled_leaf() {
        let mut manager = SplitManager::new(BufferId(0));
        let first_split = manager.active_split();

        let second_split = manager
            .split_active(SplitDirection::Vertical, BufferId(1), 0.5)
            .unwrap();

        // No labels — first leaf returned
        assert!(manager.find_unlabeled_leaf().is_some());

        // Label the first split — unlabeled should return the second
        manager.set_label(first_split, "sidebar".to_string());
        assert_eq!(manager.find_unlabeled_leaf(), Some(second_split));

        // Label both — no unlabeled leaf
        manager.set_label(second_split, "terminal".to_string());
        assert_eq!(manager.find_unlabeled_leaf(), None);
    }

    #[test]
    fn test_close_split_cleans_up_label() {
        let mut manager = SplitManager::new(BufferId(0));
        let _first_split = manager.active_split();

        let second_split = manager
            .split_active(SplitDirection::Vertical, BufferId(1), 0.5)
            .unwrap();

        manager.set_label(second_split, "sidebar".to_string());
        assert_eq!(manager.find_split_by_label("sidebar"), Some(second_split));

        manager.close_split(second_split).unwrap();

        // Label should be cleaned up
        assert_eq!(manager.find_split_by_label("sidebar"), None);
        assert_eq!(manager.get_label(second_split.into()), None);
    }

    #[test]
    fn test_label_overwrite() {
        let mut manager = SplitManager::new(BufferId(0));
        let split = manager.active_split();

        manager.set_label(split, "sidebar".to_string());
        assert_eq!(manager.get_label(split.into()), Some("sidebar"));

        manager.set_label(split, "terminal".to_string());
        assert_eq!(manager.get_label(split.into()), Some("terminal"));
        assert_eq!(manager.find_split_by_label("sidebar"), None);
        assert_eq!(manager.find_split_by_label("terminal"), Some(split));
    }

    #[test]
    fn test_find_unlabeled_leaf_single_split_no_label() {
        let manager = SplitManager::new(BufferId(0));
        // Single unlabeled split — should return it
        assert_eq!(manager.find_unlabeled_leaf(), Some(manager.active_split()));
    }

    #[test]
    fn test_find_unlabeled_leaf_single_split_labeled() {
        let mut manager = SplitManager::new(BufferId(0));
        let split = manager.active_split();
        manager.set_label(split, "only".to_string());
        // Only split is labeled — returns None
        assert_eq!(manager.find_unlabeled_leaf(), None);
    }

    /// Regression test: opening the Utility Dock when a vertical split
    /// already exists must put the dock as a sibling of the *root*, so
    /// it spans the full width below both side-by-side panes — not
    /// nested under whichever pane was active.
    #[test]
    fn test_split_root_positioned_with_existing_vertical_split() {
        // Set up: root is a vertical split with two leaves (left/right).
        let left = BufferId(0);
        let right = BufferId(1);
        let dock = BufferId(2);
        let mut manager = SplitManager::new(left);
        manager
            .split_active(SplitDirection::Vertical, right, 0.5)
            .expect("vertical split");
        // Sanity: root is a vertical Split with two leaves, count = 2.
        assert!(matches!(
            manager.root(),
            SplitNode::Split {
                direction: SplitDirection::Vertical,
                ..
            }
        ));
        assert_eq!(manager.root().count_leaves(), 2);
        // Active leaf is the right pane (vertical split sets the new
        // leaf active). Buggy behavior would split that leaf and nest
        // the dock under it.
        let active_before = manager.active_split();

        // Act: split the *root* horizontally to add the dock.
        let dock_leaf = manager
            .split_root_positioned(SplitDirection::Horizontal, dock, 0.7, false)
            .expect("split_root_positioned");

        // Assert: root is now a Horizontal Split whose first child is
        // the original Vertical split and whose second child is the
        // new dock leaf. The original two leaves remain siblings of
        // each other (still under the inner Vertical split).
        match manager.root() {
            SplitNode::Split {
                direction: SplitDirection::Horizontal,
                first,
                second,
                ..
            } => {
                assert!(
                    matches!(
                        first.as_ref(),
                        SplitNode::Split {
                            direction: SplitDirection::Vertical,
                            ..
                        }
                    ),
                    "first child of new root must be the original Vertical split, got {:?}",
                    first
                );
                match second.as_ref() {
                    SplitNode::Leaf {
                        buffer_id,
                        split_id,
                        ..
                    } => {
                        assert_eq!(*buffer_id, dock, "second child must be the dock leaf");
                        assert_eq!(
                            *split_id, dock_leaf,
                            "split_root_positioned must return the new leaf id"
                        );
                    }
                    other => panic!("expected dock leaf as second child, got {:?}", other),
                }
            }
            other => {
                panic!(
                    "root must be a Horizontal Split after split_root_positioned, got {:?}",
                    other
                );
            }
        }
        // Total leaf count went from 2 → 3.
        assert_eq!(manager.root().count_leaves(), 3);
        // The dock leaf must not be the previously-active leaf — it
        // must be a freshly-created sibling of the root.
        assert_ne!(
            dock_leaf, active_before,
            "dock must be a new sibling of the root, not the previously-active leaf"
        );
    }

    /// Regression test for issue #1961: navigating to the next split
    /// while a split is maximized must unmaximize first, otherwise the
    /// newly-active split is hidden behind the maximized split's
    /// full-viewport rendering and the cursor "disappears".
    #[test]
    fn test_next_split_unmaximizes_when_maximized() {
        let buffer_a = BufferId(0);
        let buffer_b = BufferId(1);

        let mut manager = SplitManager::new(buffer_a);
        manager
            .split_active(SplitDirection::Vertical, buffer_b, 0.5)
            .expect("vertical split");
        let first_active = manager.active_split();

        manager.maximize_split().expect("maximize");
        assert!(manager.is_maximized());

        manager.next_split();

        assert!(
            !manager.is_maximized(),
            "next_split must unmaximize so the newly-active split is visible"
        );
        assert_ne!(
            manager.active_split(),
            first_active,
            "next_split must actually move to a different split"
        );
    }

    /// Companion regression test for issue #1961 covering `prev_split`,
    /// which shares the same hidden-split hazard as `next_split`.
    #[test]
    fn test_prev_split_unmaximizes_when_maximized() {
        let buffer_a = BufferId(0);
        let buffer_b = BufferId(1);

        let mut manager = SplitManager::new(buffer_a);
        manager
            .split_active(SplitDirection::Vertical, buffer_b, 0.5)
            .expect("vertical split");
        let first_active = manager.active_split();

        manager.maximize_split().expect("maximize");
        assert!(manager.is_maximized());

        manager.prev_split();

        assert!(
            !manager.is_maximized(),
            "prev_split must unmaximize so the newly-active split is visible"
        );
        assert_ne!(
            manager.active_split(),
            first_active,
            "prev_split must actually move to a different split"
        );
    }

    #[test]
    fn test_apply_config_defaults_applies_scroll_offset() {
        let mut view_state = BufferViewState::new(80, 24);
        assert_eq!(
            view_state.viewport.scroll_offset, 3,
            "default scroll_offset should be 3"
        );

        view_state.apply_config_defaults(ViewConfigDefaults {
            line_numbers: true,
            highlight_current_line: true,
            line_wrap: false,
            wrap_indent: false,
            wrap_column: None,
            rulers: vec![],
            scroll_offset: 7,
        });
        assert_eq!(
            view_state.viewport.scroll_offset, 7,
            "apply_config_defaults should set scroll_offset on the viewport"
        );
    }
}
