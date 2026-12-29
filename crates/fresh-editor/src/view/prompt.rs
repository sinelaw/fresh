//! Prompt/minibuffer system for user input

use crate::input::commands::Suggestion;
use crate::primitives::grapheme::next_grapheme_boundary;
use crate::primitives::word_navigation::{
    find_next_word_start_str, find_prev_word_start_str, find_word_end_str, find_word_start_str,
};

/// Type of prompt - determines what action to take when user confirms
#[derive(Debug, Clone, PartialEq)]
pub enum PromptType {
    /// Open a file
    OpenFile,
    /// Open a file with a specific encoding (used when detect_encoding is disabled)
    /// Contains the path to open after encoding selection
    OpenFileWithEncoding { path: std::path::PathBuf },
    /// Reload current file with a different encoding
    /// Requires the buffer to have no unsaved modifications
    ReloadWithEncoding,
    /// Switch to a different project folder (change working directory)
    SwitchProject,
    /// Save current buffer to a new file
    SaveFileAs,
    /// Search for text in buffer
    Search,
    /// Search for text in buffer (for replace operation - will prompt for replacement after)
    ReplaceSearch,
    /// Replace text in buffer
    Replace { search: String },
    /// Search for text in buffer (for query-replace - will prompt for replacement after)
    QueryReplaceSearch,
    /// Query replace text in buffer - prompt for replacement text
    QueryReplace { search: String },
    /// Query replace confirmation prompt (y/n/!/q for each match)
    QueryReplaceConfirm,
    /// Quick Open - unified prompt with prefix-based provider routing
    /// Supports file finding (default), commands (>), buffers (#), goto line (:)
    QuickOpen,
    /// Live Grep — project-wide search rendered as a centred floating
    /// overlay (issue #1796). Unlike `Plugin { custom_type }`, this
    /// variant gets first-class layout handling: the renderer draws the
    /// prompt and its suggestion list inside a `PopupPosition::CenteredOverlay`
    /// frame instead of on the bottom minibuffer row, leaving the
    /// underlying split tree untouched.
    LiveGrep,
    /// Go to a specific line number
    GotoLine,
    /// Go to a specific byte offset (large file without line index scan)
    GotoByteOffset,
    /// Confirm whether to scan a large file for exact line numbers before Go To Line
    GotoLineScanConfirm,
    /// Choose an ANSI background file
    SetBackgroundFile,
    /// Set background blend ratio (0-1)
    SetBackgroundBlend,
    /// Plugin-controlled prompt with custom type identifier
    /// The string identifier is used to filter hooks in plugin code
    Plugin { custom_type: String },
    /// A plugin's question in the confirmation dialog (`editor.showConfirm`).
    /// Its answer — a button's id — fires `confirm_result` under this `id`.
    PluginConfirm { id: String },
    /// LSP Rename operation
    /// Stores the original text, start/end positions in buffer, and overlay handle
    LspRename {
        original_text: String,
        start_pos: usize,
        end_pos: usize,
        overlay_handle: crate::view::overlay::OverlayHandle,
    },
    /// Record a macro - prompts for register (0-9)
    RecordMacro,
    /// Play a macro - prompts for register (0-9)
    PlayMacro,
    /// Save a recorded macro to init.ts - prompts for register (0-9)
    SaveMacroToInit,
    /// Promote a recorded macro to an editable init.ts command - prompts for register
    PromoteMacro,
    /// Set a bookmark - prompts for register (0-9)
    SetBookmark,
    /// Jump to a bookmark - prompts for register (0-9)
    JumpToBookmark,
    /// Set page width (empty clears to viewport)
    SetPageWidth,
    /// Add a vertical ruler at a column position
    AddRuler,
    /// Remove a vertical ruler (select from list)
    RemoveRuler,
    /// Set tab size for current buffer
    SetTabSize,
    /// Set line ending format for current buffer
    SetLineEnding,
    /// Set text encoding format for current buffer
    SetEncoding,
    /// Set language/syntax highlighting for current buffer
    SetLanguage,
    /// Stop a running LSP server (select from list)
    StopLspServer,
    /// Restart LSP server(s) (select from list)
    RestartLspServer,
    /// Select a theme (select from list)
    /// Stores the original theme name for restoration on cancel
    SelectTheme { original_theme: String },
    /// Select a keybinding map (select from list)
    SelectKeybindingMap,
    /// Select a cursor style (select from list)
    SelectCursorStyle,
    /// Select a UI locale/language (select from list)
    SelectLocale,
    /// Select a theme for copy with formatting
    CopyWithFormattingTheme,
    /// Confirm reverting a modified file
    ConfirmRevert,
    /// Confirm saving over a file that changed on disk
    ConfirmSaveConflict,
    /// Confirm saving with sudo after permission denied. Holds the save's
    /// temp file, which is deleted when the last copy of this prompt type
    /// drops — however the prompt ends.
    ///
    /// `buffer_id` is the buffer being saved, which the sudo write finalizes
    /// whichever buffer is active by then; with `close_after_save` it is
    /// closed once saved (Save on closing its tab).
    ConfirmSudoSave {
        info: std::sync::Arc<crate::model::buffer::SudoSaveRequired>,
        buffer_id: crate::model::event::BufferId,
        close_after_save: bool,
    },
    /// Restore, show the difference from, or discard the copy an
    /// interrupted in-place save of `dest_path` kept (or decide later)
    ConfirmInterruptedSave { dest_path: std::path::PathBuf },
    /// Confirm overwriting an existing file during SaveAs
    ConfirmOverwriteFile { path: std::path::PathBuf },
    /// Confirm creating parent directories for a save target
    ConfirmCreateDirectory { path: std::path::PathBuf },
    /// Confirm closing a modified buffer (save/discard/cancel)
    /// Stores buffer_id to close after user confirms
    ConfirmCloseBuffer {
        buffer_id: crate::model::event::BufferId,
    },
    /// Confirm quitting with modified buffers
    ConfirmQuitWithModified,
    /// Confirm quitting on a clean session (opt-in via `editor.confirm_quit`).
    /// Issued only when no buffer is modified; otherwise
    /// `ConfirmQuitWithModified` runs instead.
    ConfirmQuit,
    /// Quit from an attached daemon client: Detach, Quit (stopping the
    /// daemon and everything it runs), or Cancel.
    ConfirmQuitDaemon,
    /// File Explorer rename operation
    /// Stores the original path and name for the file/directory being renamed
    FileExplorerRename {
        original_path: std::path::PathBuf,
        original_name: String,
    },
    /// Name a new file or directory in the file explorer.
    ///
    /// Nothing exists yet: the entry is created when this is confirmed, so
    /// cancelling leaves no trace. `parent` is the directory it will land in.
    FileExplorerCreate {
        parent: std::path::PathBuf,
        is_dir: bool,
    },
    /// Confirm deleting a file or directory in the file explorer
    ConfirmDeleteFile {
        path: std::path::PathBuf,
        is_dir: bool,
    },
    /// Confirm overwriting, renaming, or cancelling a paste conflict
    ConfirmPasteConflict {
        src: std::path::PathBuf,
        dst: std::path::PathBuf,
        is_cut: bool,
        /// Whether the clipboard is what `src` came from — see
        /// [`PromptType::ConfirmMultiPasteConflict`]. A drag of one entry asks
        /// this same question, and must not empty a clipboard it never filled.
        from_clipboard: bool,
    },
    /// Rename destination when pasting (user chose 'r' in conflict prompt)
    FileExplorerPasteRename {
        src: std::path::PathBuf,
        dst_dir: std::path::PathBuf,
        is_cut: bool,
        from_clipboard: bool,
    },
    /// Confirm deleting multiple items from the file explorer
    ConfirmMultiDelete { paths: Vec<std::path::PathBuf> },
    /// Confirm a move a drag in the file explorer asked for.
    ///
    /// `pairs` are the entries and the full paths they would land at. Nothing
    /// is moved, and no collision is looked for, until this is answered: the
    /// filesystem is read again then, not trusted from the moment of the drop.
    ConfirmExplorerMove {
        pairs: Vec<(std::path::PathBuf, std::path::PathBuf)>,
    },
    /// Per-conflict prompt for multi-file paste.
    /// `pending[0]` is the conflict currently being shown.
    /// User choices: (o)verwrite this, (O) all, (s)kip this, (S) all, (c)ancel.
    ConfirmMultiPasteConflict {
        safe: Vec<(std::path::PathBuf, std::path::PathBuf)>,
        confirmed: Vec<(std::path::PathBuf, std::path::PathBuf)>,
        pending: Vec<(std::path::PathBuf, std::path::PathBuf)>,
        is_cut: bool,
        /// Whether the clipboard is what these paths came from, and so whether
        /// finishing them empties it. A paste owns it; a drag does not, and
        /// must not discard a cut the reader is still holding.
        from_clipboard: bool,
    },
    /// Confirm loading a large file with non-resynchronizable encoding
    /// (like GB18030, GBK, Shift-JIS, EUC-KR) that requires full file loading
    ConfirmLargeFileEncoding { path: std::path::PathBuf },
    /// Switch to a tab by name (from the current split's open buffers)
    SwitchToTab,
    /// Reopen a file closed in this window (suggestion values are paths)
    RecentFiles,
    /// Bring back an unnamed buffer's unsaved work (suggestion values are
    /// recovery entry ids)
    RecoverUnsavedBuffer,
    /// Run shell command on buffer/selection
    /// If replace is true, replace the input with the output
    /// If replace is false, output goes to a new buffer
    ShellCommand { replace: bool },
    /// Async prompt from plugin (for editor.prompt() API)
    /// The result is returned via callback resolution
    AsyncPrompt,
}

impl PromptType {
    /// Whether a mouse click on a suggestion should immediately confirm.
    ///
    /// Defaults to `true` (matches command palette / file finder UX). Returns
    /// `false` for prompts that pick from a small fixed list and trigger an
    /// expensive or destructive action — there, click should preview the
    /// selection and Enter should commit (issue #1660).
    pub fn click_confirms(&self) -> bool {
        !matches!(self, PromptType::ReloadWithEncoding)
    }

    /// Whether this prompt is one of the search/replace prompts that exposes
    /// the match-mode toggles (case sensitive / whole word / regex).
    ///
    /// This is the single source of truth for "are search options in scope":
    /// it gates both the rendering of the search-options bar and the
    /// `ToggleSearch*` actions, so the toggle keys are inert in unrelated
    /// prompts like the (s)ave/(d)iscard/(C)ancel close confirmation
    /// (otherwise Alt+W there would silently flip whole-word match mode —
    /// see issue with Alt+W leaking into the close-buffer prompt).
    pub fn has_search_options(&self) -> bool {
        matches!(
            self,
            PromptType::Search
                | PromptType::ReplaceSearch
                | PromptType::Replace { .. }
                | PromptType::QueryReplaceSearch
                | PromptType::QueryReplace { .. }
        )
    }
}

/// Prompt state for the minibuffer
#[derive(Debug, Clone)]
pub struct Prompt {
    /// The prompt message (e.g., "Find file: ")
    pub message: String,
    /// The query's text engine — the same single-field `TextEdit`
    /// every text surface uses. Text, caret, and selection all live
    /// here; access goes through the accessors below.
    edit: crate::primitives::text_edit::TextEdit,
    /// What to do when user confirms
    pub prompt_type: PromptType,
    /// Autocomplete suggestions (filtered), in shared storage.
    ///
    /// The list's description holds this handle and converts the rows its
    /// window asks for, so a frame costs the window rather than the list.
    /// Replaced, never edited in place: every writer assigns a new list, so
    /// the allocation's identity is "these suggestions" and
    /// [`Prompt::names_are_paths`] can be kept against it.
    pub suggestions: std::rc::Rc<Vec<Suggestion>>,
    /// Whether [`Self::suggestions`] is the provider's complete answer for
    /// the current input, or was cut off at the provider's row cap.
    ///
    /// Tab's path completion in Quick Open's file finder reasons about the
    /// match set as a whole — it extends the query to the longest prefix
    /// every matching path shares — and a capped list is not that set. The
    /// rows that survived the cap are the top-scoring ones, ordered by fuzzy
    /// score and frecency rather than by the path tree, so they can share a
    /// directory that the rows dropped on the floor do not. Completing there
    /// would overwrite the query with a directory the user never chose and
    /// make every dropped sibling unreachable from that input, so the
    /// completion declines and Tab accepts the highlighted row instead.
    ///
    /// It is set by [`Self::set_suggestions`], which takes it alongside the
    /// list, so it can only ever describe the list it was set for.
    suggestions_incomplete: bool,
    /// [`Prompt::names_are_paths`]'s answer, and the list it was worked out
    /// for (held, so its address cannot be reused by another list).
    names_are_paths_of: std::cell::RefCell<Option<(std::rc::Rc<Vec<Suggestion>>, bool)>>,
    /// Original unfiltered suggestions (for prompts that filter client-side like SwitchToTab)
    pub original_suggestions: Option<Vec<Suggestion>>,
    /// Currently selected suggestion index
    ///
    /// Held by the suggestion's id, not its position
    /// (`view::keyed_selection`): a list that grows or re-ranks keeps the
    /// selection on its suggestion. Read and written through
    /// [`Prompt::selected_suggestion`] and [`Prompt::select_suggestion`].
    selection: crate::view::keyed_selection::KeyedSelection,
    /// The suggestion list's page: its layout records the window it was
    /// given here, and PageUp/PageDown ask it for the row a page away.
    pub pager: std::rc::Rc<fresh_ui::behavior::Pager>,
    /// Tracks the input value when suggestions were last set by a plugin.
    /// Used to skip Rust-side filtering when plugin has already filtered for this input.
    pub suggestions_set_for_input: Option<String>,
    /// When true, navigating suggestions updates the input text (selected) to match.
    /// Used by plugin prompts that want picker-like behavior (e.g. compose width).
    pub sync_input_on_navigate: bool,
    /// When true, the renderer draws the prompt inside a centred
    /// floating overlay (PopupPosition::CenteredOverlay) instead of
    /// the bottom minibuffer row. Set by the live-grep plugin via the
    /// `floatingOverlay` flag on `editor.startPrompt(...)`. The flag
    /// is rendering-only — confirm/cancel/hooks behave identically to
    /// a non-overlay prompt of the same `prompt_type`.
    pub overlay: bool,
    /// Title shown in the overlay's frame header as styled
    /// segments. An empty vec falls back to the `prompt_type`-
    /// specific default. Plugin-controlled via
    /// `editor.setPromptTitle(segments)`. Has no effect on
    /// non-overlay prompts.
    pub title: Vec<fresh_core::api::StyledText>,
    /// Optional footer chrome shown along the bottom of the
    /// floating overlay's results pane (above the frame border).
    /// Plugin-controlled via `editor.setPromptFooter(segments)`.
    /// Orchestrator uses this for hotkey-hint rows
    /// (e.g. " [n] new   [d] dive   [k] kill   [Esc] close").
    /// Empty by default; has no effect on non-overlay prompts.
    /// Implements the chrome-region piece of Primitive #2 in
    /// docs/internal/orchestrator-sessions-design.md (the
    /// session_preview delegate region was already provided by
    /// Primitive #1 — `editor.previewWindowInRect`).
    pub footer: Vec<fresh_core::api::StyledText>,
    /// Centre the overlay's card on the whole frame (90% of it, over the
    /// dock and sidebar, as Settings is) rather than on the chrome beside
    /// the dock. Plugin-controlled
    /// via `editor.setPromptFullscreen(on)`; no effect on non-overlay
    /// prompts.
    pub fullscreen: bool,
    /// The plugin's toolbar for the overlay's header band, when it set one
    /// (`editor.setPromptToolbar(spec)`): the key of the registry panel that
    /// holds its spec, its widgets' state and its focus fact. Described in the
    /// card's header band *in place of* the styled-text `title`, so the
    /// controls are themed, clickable and on the prompt's Tab ring. Which
    /// control has the keyboard is the panel's `focus_key`; empty means the
    /// query input has it. No effect on non-overlay prompts.
    pub toolbar: Option<crate::widgets::PanelKey>,
    /// Short status shown right-aligned on the input row, just left of the
    /// `selected / total` count (e.g. "Searching…", "No matches"). Plugin-
    /// controlled via `editor.setPromptStatus(text)`; overlay-only.
    pub status: String,
    /// The question this prompt is, when it is a confirmation rather than
    /// something to type into.
    ///
    /// **`Some` moves the prompt off the bottom row entirely.** The renderer
    /// draws a centred modal over a dimmed frame instead of the minibuffer
    /// line (`view::shell::confirm`), and `dispatch_prompt_key` hands every
    /// key to the dialog's own dispatcher rather than to the text editor
    /// below. Confirming feeds the selected choice's `input` to
    /// `Editor::confirm_prompt`, so the prompt type's existing handler is
    /// reached by exactly the string the single-letter answer used to
    /// produce. See [`crate::view::confirm`] for why.
    pub confirm: Option<crate::view::confirm::Confirm>,
}

/// Maximum number of suggestion rows a bottom-anchored dropdown shows at once.
/// The palette is a transient overlay drawn over the document, so it stays
/// deliberately short rather than growing with the terminal — on an 80x24
/// terminal a height-sized dropdown would cover all but one line of the
/// buffer, and on a split layout it would hide the other pane entirely.
/// Overflow is communicated by the scrollbar the renderer draws over the
/// popup's right border (issues #623 / #1593) instead of by more rows.
///
/// Renderers with their own geometry (the floating Live Grep overlay, which
/// can be 30+ rows tall) pass their actual height to
/// [`Prompt::ensure_selected_visible_within`] rather than using this cap.
pub const MAX_VISIBLE_SUGGESTIONS: usize = 10;

impl Prompt {
    /// Replace the suggestions. The one way they change: every id in the
    /// list must be unique (it is the row's key), which a plugin's list was
    /// already made to prove at the API and the editor's own lists are built
    /// to.
    pub fn set_suggestions(&mut self, suggestions: Vec<Suggestion>, incomplete: bool) {
        debug_assert!(
            Suggestion::duplicate_id(&suggestions).is_none(),
            "suggestion ids must be unique, {:?} repeats",
            Suggestion::duplicate_id(&suggestions)
        );
        self.suggestions = std::rc::Rc::new(suggestions);
        self.suggestions_incomplete = incomplete;
    }

    /// Whether the current list is short of every match for the input — see
    /// the field's docs for why Tab completion has to care.
    pub fn suggestions_incomplete(&self) -> bool {
        self.suggestions_incomplete
    }

    /// Where the selected suggestion is in the current list: `None` when
    /// nothing is selected, or when the selected suggestion has left the
    /// list.
    pub fn selected_suggestion(&self) -> Option<usize> {
        let list = &self.suggestions;
        self.selection.index(list.len(), |i| list[i].id.as_str())
    }

    /// Select the suggestion at `index` in the current list — or nothing,
    /// for `None` or an index the list does not have.
    pub fn select_suggestion(&mut self, index: Option<usize>) {
        self.selection = match index.and_then(|i| self.suggestions.get(i).map(|s| (i, s))) {
            Some((i, s)) => crate::view::keyed_selection::KeyedSelection::at(i, s.id.clone()),
            None => Default::default(),
        };
    }

    /// Whether the suggestions' names are paths, which decides the end a
    /// narrow row keeps (`view::shell::prompt::names_are_paths`).
    ///
    /// A fact about the whole list, so it is worked out once per list — the
    /// list is replaced, never edited, so the one it was worked out for is
    /// the one still here until a writer assigns another.
    pub fn names_are_paths(&self) -> bool {
        let mut memo = self.names_are_paths_of.borrow_mut();
        if let Some((list, answer)) = memo.as_ref() {
            if std::rc::Rc::ptr_eq(list, &self.suggestions) {
                return *answer;
            }
        }
        let answer = crate::view::shell::prompt::names_are_paths(
            self.suggestions.iter().any(|s| s.keybinding.is_some()),
            self.suggestions.iter().any(|s| s.source.is_some()),
        );
        *memo = Some((self.suggestions.clone(), answer));
        answer
    }

    /// Create a new prompt
    pub fn new(message: String, prompt_type: PromptType) -> Self {
        Self {
            message,
            edit: crate::primitives::text_edit::TextEdit::single_line(),
            prompt_type,
            suggestions: Default::default(),
            names_are_paths_of: Default::default(),
            suggestions_incomplete: false,
            original_suggestions: None,
            selection: Default::default(),
            pager: fresh_ui::behavior::Pager::new(),
            suggestions_set_for_input: None,
            sync_input_on_navigate: false,
            overlay: false,
            title: Vec::new(),
            footer: Vec::new(),
            fullscreen: false,
            toolbar: None,
            status: String::new(),
            confirm: None,
        }
    }

    /// Create a new prompt with suggestions
    ///
    /// The suggestions are stored both as the current filtered list and as the original
    /// unfiltered list (for prompts that filter client-side like SwitchToTab).
    pub fn with_suggestions(
        message: String,
        prompt_type: PromptType,
        suggestions: Vec<Suggestion>,
    ) -> Self {
        let selection = match suggestions.first() {
            Some(first) => crate::view::keyed_selection::KeyedSelection::at(0, first.id.clone()),
            None => Default::default(),
        };
        Self {
            message,
            edit: crate::primitives::text_edit::TextEdit::single_line(),
            prompt_type,
            original_suggestions: Some(suggestions.clone()),
            suggestions: {
                debug_assert!(
                    Suggestion::duplicate_id(&suggestions).is_none(),
                    "suggestion ids must be unique: {:?} repeats",
                    Suggestion::duplicate_id(&suggestions)
                );
                suggestions.into()
            },
            names_are_paths_of: Default::default(),
            suggestions_incomplete: false,
            selection,
            pager: fresh_ui::behavior::Pager::new(),
            suggestions_set_for_input: None,
            sync_input_on_navigate: false,
            overlay: false,
            title: Vec::new(),
            footer: Vec::new(),
            fullscreen: false,
            toolbar: None,
            status: String::new(),
            confirm: None,
        }
    }

    /// Create a new prompt with initial text, cursor at end, ready for
    /// incremental editing (no selection). Use for rename-style flows where
    /// the user typically keeps most of the prefilled name and only
    /// appends or tweaks a suffix.
    pub fn with_initial_text_for_edit(
        message: String,
        prompt_type: PromptType,
        initial_text: String,
    ) -> Self {
        Self::with_initial_text_inner(message, prompt_type, initial_text, false)
    }

    /// Create a new prompt with initial text (selected so typing replaces it)
    pub fn with_initial_text(
        message: String,
        prompt_type: PromptType,
        initial_text: String,
    ) -> Self {
        Self::with_initial_text_inner(message, prompt_type, initial_text, true)
    }

    fn with_initial_text_inner(
        message: String,
        prompt_type: PromptType,
        initial_text: String,
        select_all: bool,
    ) -> Self {
        let mut edit = crate::primitives::text_edit::TextEdit::single_line_with_text(&initial_text);
        if select_all && !initial_text.is_empty() {
            edit.select_all();
        } else {
            edit.move_end();
        }
        Self {
            message,
            edit,
            prompt_type,
            suggestions: Default::default(),
            names_are_paths_of: Default::default(),
            suggestions_incomplete: false,
            original_suggestions: None,
            selection: Default::default(),
            pager: fresh_ui::behavior::Pager::new(),
            suggestions_set_for_input: None,
            sync_input_on_navigate: false,
            overlay: false,
            title: Vec::new(),
            footer: Vec::new(),
            fullscreen: false,
            toolbar: None,
            status: String::new(),
            confirm: None,
        }
    }

    /// Whether this prompt is drawn as a modal dialog instead of the
    /// bottom row. The one question three separate places have to agree on —
    /// the frame's row budget, the row's content, and the keyboard.
    pub fn is_confirm_dialog(&self) -> bool {
        self.confirm.is_some()
    }

    /// Move cursor left (to previous grapheme cluster boundary)
    ///
    /// Uses grapheme cluster boundaries for proper handling of combining characters
    /// like Thai diacritics, emoji with modifiers, etc.
    pub fn cursor_left(&mut self) {
        self.edit.move_left();
    }

    /// Move cursor right (to next grapheme cluster boundary)
    ///
    /// Uses grapheme cluster boundaries for proper handling of combining characters
    /// like Thai diacritics, emoji with modifiers, etc.
    pub fn cursor_right(&mut self) {
        self.edit.move_right();
    }

    /// Run one editing operation through the shared single-field
    /// engine ([`TextEdit`](crate::primitives::text_edit::TextEdit)) —
    /// the prompt's `(input, cursor_pos, selection_anchor)` sync in,
    /// the op runs, and the post-state syncs back. This is what
    /// deleted the prompt's private editing implementations: boundary
    /// walks, drains, and selection bookkeeping exist once, in the
    /// engine every text field uses. (The prompt keeps its own word
    /// *motion* policy below — it deliberately mimics the buffer's
    /// next-word-start / select-to-word-end behavior, which differs
    /// from the engine's word hops.)
    fn apply_edit(&mut self, op: impl FnOnce(&mut crate::primitives::text_edit::TextEdit)) {
        op(&mut self.edit);
    }

    /// Route one editing key through the shared text-key table — the
    /// same `apply_text_key` mapping the Settings fields and widget
    /// Text use — via [`Self::apply_edit`]. Returns true when the
    /// table handled the key. Deliberately NOT routed here: Ctrl+
    /// word-motion on Left/Right (the prompt keeps buffer-style
    /// next-word-start / select-to-word-end policy), printable chars
    /// (the input ladder keeps its shift-uppercase compensation and
    /// suggestion-refresh policy), and every chrome key the table
    /// ignores by contract. Home/End route regardless of Ctrl: on a
    /// single-line prompt Ctrl+Home == Home, and excluding them here
    /// silently ate the chord (the caller consumes unconditionally).
    pub(crate) fn handle_text_key(&mut self, event: &crossterm::event::KeyEvent) -> bool {
        use crossterm::event::{KeyCode, KeyModifiers};
        let ctrl = event.modifiers.contains(KeyModifiers::CONTROL);
        let covered = matches!(
            event.code,
            KeyCode::Backspace | KeyCode::Delete | KeyCode::Home | KeyCode::End
        ) || (!ctrl && matches!(event.code, KeyCode::Left | KeyCode::Right));
        if !covered {
            return false;
        }
        self.apply_edit(|e| {
            crate::primitives::text_key::apply_text_key(
                e,
                event,
                crate::primitives::text_key::TextKeyContext::multiline(false),
            );
        });
        true
    }

    /// Undo the last input edit (engine history — the prompt keeps no
    /// stacks of its own). Consumed by Ctrl+Z so undo edits the query
    /// box rather than the underlying (modal-inaccessible) buffer.
    pub fn undo_input(&mut self) -> bool {
        self.edit.undo()
    }

    /// Redo the last undone input edit. Returns true if the input changed.
    pub fn redo_input(&mut self) -> bool {
        self.edit.redo()
    }

    /// Insert a character at the cursor position
    pub fn insert_char(&mut self, ch: char) {
        self.apply_edit(|e| e.insert_char(ch));
    }

    /// Delete one code point before cursor (backspace)
    ///
    /// Deletes one Unicode code point at a time, allowing layer-by-layer deletion
    /// of combining characters. For Thai text, this means you can delete just the
    /// tone mark without removing the base consonant.
    pub fn backspace(&mut self) {
        if self.cursor_byte() > 0 || self.has_selection() {
            self.apply_edit(|e| e.backspace());
        }
    }

    /// Delete grapheme cluster at cursor (delete key)
    ///
    /// Deletes the entire grapheme cluster, handling combining characters properly.
    pub fn delete(&mut self) {
        if self.cursor_byte() < self.input_str().len() || self.has_selection() {
            self.apply_edit(|e| e.delete());
        }
    }

    /// Move to start of input
    pub fn move_to_start(&mut self) {
        self.edit.move_home();
    }

    /// Move to end of input
    pub fn move_to_end(&mut self) {
        self.edit.move_end();
    }

    /// Set the input text and cursor position
    ///
    /// Used for history navigation - replaces the entire input with a new value
    /// and moves cursor to the end.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Search: ".to_string(), PromptType::Search);
    /// prompt.set_input_plain("current".to_string());
    /// prompt.set_cursor_byte(7);
    ///
    /// prompt.set_input("from history".to_string());
    /// assert_eq!(prompt.input_str(), "from history");
    /// assert_eq!(prompt.cursor_byte(), 12); // At end
    /// ```
    pub fn set_input(&mut self, text: String) {
        // A wholesale replacement (history navigation, Tab-accept) is
        // an undoable step; `set_value` itself never checkpoints.
        self.edit.push_undo_checkpoint();
        self.edit.set_value(&text);
        self.edit.move_end();
    }

    /// Get the final input (use selected suggestion if available, otherwise raw input)
    /// The query text. Accessor for the §4.5 state collapse: external
    /// readers go through this (not the field) so the storage can
    /// become an embedded `TextEdit` without touching them again.
    pub fn input_str(&self) -> &str {
        self.edit.current_line()
    }

    /// The caret's byte offset in the query text. Accessor twin of
    /// [`Self::input_str`].
    pub fn cursor_byte(&self) -> usize {
        self.edit.flat_cursor_byte()
    }

    /// Replace the query with `text`, caret at end, whole text
    /// selected (anchor at 0) — the suggestion-navigation sync shape:
    /// the synced value sits selected so typing replaces it.
    pub fn set_input_selected(&mut self, text: String) {
        self.edit.set_value(&text);
        self.edit.select_all();
    }

    /// Replace the query with `text`, caret at end, no selection and
    /// no undo snapshot — the programmatic sync shape (click-on-
    /// suggestion, encoding pre-fill, dialog resets).
    pub fn set_input_plain(&mut self, text: String) {
        self.edit.set_value(&text);
        self.edit.move_end();
    }

    /// Place the caret at `byte` (clamped into the text). Accessor
    /// twin of [`Self::cursor_byte`] for callers that position the
    /// caret directly (mouse placement, tests).
    pub fn set_cursor_byte(&mut self, byte: usize) {
        self.edit.set_cursor_from_flat(byte);
    }

    /// Select the byte range `anchor..cursor` (caret lands at
    /// `cursor`). Used by flows that programmatically select a
    /// sub-range (and by tests).
    pub fn select_range(&mut self, anchor: usize, cursor: usize) {
        self.edit.set_cursor_from_flat(cursor);
        if anchor != self.edit.flat_cursor_byte() {
            let a = anchor.min(self.input_str().len());
            self.edit.selection_anchor = Some((0, a));
        }
    }

    /// Apply fuzzy filtering to suggestions based on current input
    ///
    /// If `match_description` is true, also matches against suggestion descriptions.
    /// Updates `suggestions` with filtered and sorted results.
    pub fn filter_suggestions(&mut self, match_description: bool) {
        use crate::input::fuzzy::{fuzzy_match, FuzzyMatch};

        // Skip filtering if the plugin has already set suggestions for this exact input.
        // This handles the race condition where run_hook("prompt_changed") is async:
        // the plugin may have already responded with filtered results via setPromptSuggestions.
        if let Some(ref set_for_input) = self.suggestions_set_for_input {
            if set_for_input.as_str() == self.input_str() {
                return;
            }
        }
        // Input has diverged from whatever the plugin pre-filtered
        // for — invalidate the marker so a later return to that
        // same input doesn't reuse a now-stale list.
        self.suggestions_set_for_input = None;

        let Some(original) = &self.original_suggestions else {
            return;
        };

        let input = self.input_str().to_string();
        let input = &input;
        let mut filtered: Vec<(crate::input::commands::Suggestion, i32)> = original
            .iter()
            .filter_map(|s| {
                let text_result = fuzzy_match(input, &s.text);
                let desc_result = if match_description {
                    s.description
                        .as_ref()
                        .map(|d| fuzzy_match(input, d))
                        .unwrap_or_else(FuzzyMatch::no_match)
                } else {
                    FuzzyMatch::no_match()
                };
                if text_result.matched || desc_result.matched {
                    Some((s.clone(), text_result.score.max(desc_result.score)))
                } else {
                    None
                }
            })
            .collect();

        filtered.sort_by_key(|b| std::cmp::Reverse(b.1));
        self.set_suggestions(filtered.into_iter().map(|(s, _)| s).collect(), false);
        self.select_suggestion(if self.suggestions.is_empty() {
            None
        } else {
            Some(0)
        });
    }

    // ========================================================================
    // Advanced editing operations (word-based, clipboard)
    // ========================================================================
    //
    // MOTIVATION:
    // These methods provide advanced editing capabilities in prompts that
    // users expect from normal text editing:
    // - Word-based deletion (Ctrl+Backspace/Delete)
    // - Copy/paste/cut operations
    //
    // This enables consistent editing experience across both buffer editing
    // and prompt input (command palette, file picker, search, etc.).

    /// Delete from cursor to end of word (Ctrl+Delete).
    ///
    /// Deletes from the current cursor position to the end of the current word.
    /// If the cursor is at a non-word character, skips to the next word and
    /// deletes to its end.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Find: ".to_string(), PromptType::OpenFile);
    /// prompt.set_input_plain("hello world".to_string());
    /// prompt.set_cursor_byte(0); // At start of "hello"
    /// prompt.delete_word_forward();
    /// assert_eq!(prompt.input_str(), " world");
    /// assert_eq!(prompt.cursor_byte(), 0);
    /// ```
    pub fn delete_word_forward(&mut self) {
        if find_word_end_str(self.input_str(), self.cursor_byte()) > self.cursor_byte() {
            self.apply_edit(|e| e.delete_word_forward());
        }
    }

    /// Delete from start of word to cursor (Ctrl+Backspace).
    ///
    /// Deletes from the start of the current word to the cursor position.
    /// If the cursor is after a non-word character, deletes the previous word.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Find: ".to_string(), PromptType::OpenFile);
    /// prompt.set_input_plain("hello world".to_string());
    /// prompt.set_cursor_byte(5); // After "hello"
    /// prompt.delete_word_backward();
    /// assert_eq!(prompt.input_str(), " world");
    /// assert_eq!(prompt.cursor_byte(), 0);
    /// ```
    pub fn delete_word_backward(&mut self) {
        if find_word_start_str(self.input_str(), self.cursor_byte()) < self.cursor_byte() {
            self.apply_edit(|e| e.delete_word_backward());
        }
    }

    /// Delete from cursor to end of line (Ctrl+K).
    ///
    /// Deletes all text from the cursor position to the end of the input.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Find: ".to_string(), PromptType::OpenFile);
    /// prompt.set_input_plain("hello world".to_string());
    /// prompt.set_cursor_byte(5); // After "hello"
    /// prompt.delete_to_end();
    /// assert_eq!(prompt.input_str(), "hello");
    /// assert_eq!(prompt.cursor_byte(), 5);
    /// ```
    pub fn delete_to_end(&mut self) {
        if self.cursor_byte() < self.input_str().len() {
            self.apply_edit(|e| e.delete_to_end());
        }
    }

    /// Delete from the cursor back to the start of the line (Ctrl+U).
    ///
    /// Mirrors the standard readline kill-to-start behavior so the
    /// command palette can be cleared without holding Backspace.
    pub fn delete_to_start(&mut self) {
        if self.cursor_byte() > 0 {
            self.apply_edit(|e| e.delete_to_start());
        }
    }

    /// Get the current input text (for copy operation).
    ///
    /// Returns a copy of the entire input. In future, this could be extended
    /// to support selection ranges for copying only selected text.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Search: ".to_string(), PromptType::Search);
    /// prompt.set_input_plain("test query".to_string());
    /// assert_eq!(prompt.get_text(), "test query");
    /// ```
    pub fn get_text(&self) -> String {
        self.edit.value()
    }

    /// Clear the input (used for cut operation).
    ///
    /// Removes all text from the input and resets cursor to start.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Find: ".to_string(), PromptType::OpenFile);
    /// prompt.set_input_plain("some text".to_string());
    /// prompt.set_cursor_byte(9);
    /// prompt.clear();
    /// assert_eq!(prompt.input_str(), "");
    /// assert_eq!(prompt.cursor_byte(), 0);
    /// ```
    pub fn clear(&mut self) {
        self.edit.clear();
        // Also clear selection when clearing input
        self.select_suggestion(None);
    }

    /// Insert text at cursor position (used for paste operation).
    ///
    /// Inserts the given text at the current cursor position and moves
    /// the cursor to the end of the inserted text.
    ///
    /// # Example
    /// ```
    /// # use fresh::view::prompt::{Prompt, PromptType};
    /// let mut prompt = Prompt::new("Command: ".to_string(), PromptType::QuickOpen);
    /// prompt.set_input_plain("save".to_string());
    /// prompt.set_cursor_byte(4);
    /// prompt.insert_str(" file");
    /// assert_eq!(prompt.input_str(), "save file");
    /// assert_eq!(prompt.cursor_byte(), 9);
    /// ```
    pub fn insert_str(&mut self, text: &str) {
        // Replaces any active selection (engine behavior).
        self.apply_edit(|e| e.insert_str(text));
    }

    // ========================================================================
    // Selection support
    // ========================================================================

    /// Check if there's an active selection
    pub fn has_selection(&self) -> bool {
        self.edit.has_selection()
    }

    /// Get the selection range (start, end) where start <= end
    pub fn selection_range(&self) -> Option<(usize, usize)> {
        self.edit.selection_flat_range()
    }

    /// Get the selected text
    pub fn selected_text(&self) -> Option<String> {
        self.edit.selected_text()
    }

    /// Delete the current selection and return the deleted text
    pub fn delete_selection(&mut self) -> Option<String> {
        if self.selection_range().is_some() {
            let mut deleted = None;
            self.apply_edit(|e| deleted = e.delete_selection());
            deleted
        } else {
            None
        }
    }

    /// Clear selection without deleting text
    pub fn clear_selection(&mut self) {
        self.edit.clear_selection();
    }

    /// Move cursor left with selection (by grapheme cluster)
    pub fn move_left_selecting(&mut self) {
        self.apply_edit(|e| e.move_left_selecting());
    }

    /// Move cursor right with selection (by grapheme cluster)
    pub fn move_right_selecting(&mut self) {
        self.apply_edit(|e| e.move_right_selecting());
    }

    /// Move to start of input with selection
    pub fn move_home_selecting(&mut self) {
        self.apply_edit(|e| e.move_home_selecting());
    }

    /// Move to end of input with selection
    pub fn move_end_selecting(&mut self) {
        self.apply_edit(|e| e.move_end_selecting());
    }

    /// Move to start of previous word with selection
    /// Mimics Buffer's find_word_start_left behavior
    pub fn move_word_left_selecting(&mut self) {
        let anchor = self
            .edit
            .selection_anchor
            .map(|(_, col)| col)
            .unwrap_or_else(|| self.edit.flat_cursor_byte());
        let new_pos = find_prev_word_start_str(&self.edit.value(), self.edit.flat_cursor_byte());

        // `set_cursor_from_flat` clears the anchor; re-attach it after.
        self.edit.set_cursor_from_flat(new_pos);
        self.edit.selection_anchor = Some((0, anchor));
    }

    /// Move to end of next word with selection
    /// For selection, we want to select whole words, so move to word END, not word START
    pub fn move_word_right_selecting(&mut self) {
        let anchor = self
            .edit
            .selection_anchor
            .map(|(_, col)| col)
            .unwrap_or_else(|| self.edit.flat_cursor_byte());
        let value = self.edit.value();
        let cursor = self.edit.flat_cursor_byte();
        let mut new_pos = find_word_end_str(&value, cursor);

        // If we didn't move (already at word end), move forward to next word end
        if new_pos == cursor && new_pos < value.len() {
            new_pos = find_word_end_str(&value, next_grapheme_boundary(&value, new_pos));
        }

        // `set_cursor_from_flat` clears the anchor; re-attach it after.
        self.edit.set_cursor_from_flat(new_pos);
        self.edit.selection_anchor = Some((0, anchor));
    }

    /// Move to start of previous word (without selection)
    /// Mimics Buffer's find_word_start_left behavior
    pub fn move_word_left(&mut self) {
        self.clear_selection();

        let new_pos = find_prev_word_start_str(&self.edit.value(), self.edit.flat_cursor_byte());
        self.edit.set_cursor_from_flat(new_pos);
    }

    /// Move to start of next word (without selection)
    /// Mimics Buffer's find_word_start_right behavior
    pub fn move_word_right(&mut self) {
        self.clear_selection();

        let new_pos = find_next_word_start_str(&self.edit.value(), self.edit.flat_cursor_byte());
        self.edit.set_cursor_from_flat(new_pos);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_word_movement_non_ascii_words() {
        // "αβγ" is bytes 0..6, the space is 6..7, "δεζ" is 7..13.
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("αβγ δεζ".to_string());

        prompt.set_cursor_byte(13);
        prompt.move_word_left();
        assert_eq!(prompt.cursor_byte(), 7);
        prompt.move_word_left();
        assert_eq!(prompt.cursor_byte(), 0);

        prompt.move_word_right();
        assert_eq!(prompt.cursor_byte(), 7);
        prompt.move_word_right();
        assert_eq!(prompt.cursor_byte(), 13);
    }

    #[test]
    fn test_word_selection_non_ascii_words() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("αβγ δεζ".to_string());

        prompt.set_cursor_byte(0);
        prompt.move_word_right_selecting();
        assert_eq!(prompt.cursor_byte(), 6);

        prompt.set_cursor_byte(13);
        prompt.move_word_left_selecting();
        assert_eq!(prompt.cursor_byte(), 7);
    }

    #[test]
    fn test_word_movement_keeps_combining_marks_in_word() {
        let text = "cafe\u{301} bar";
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain(text.to_string());

        prompt.set_cursor_byte(0);
        prompt.move_word_right();
        assert_eq!(prompt.cursor_byte(), "cafe\u{301} ".len());

        prompt.set_cursor_byte(0);
        prompt.move_word_right_selecting();
        assert_eq!(prompt.cursor_byte(), "cafe\u{301}".len());

        prompt.set_cursor_byte(text.len());
        prompt.move_word_left();
        prompt.move_word_left();
        assert_eq!(prompt.cursor_byte(), 0);
    }

    #[test]
    fn test_delete_word_forward_basic() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world test".to_string());
        prompt.set_cursor_byte(0);

        prompt.delete_word_forward();
        assert_eq!(prompt.input_str(), " world test");
        assert_eq!(prompt.cursor_byte(), 0);
    }

    #[test]
    fn test_delete_word_forward_middle() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world test".to_string());
        prompt.set_cursor_byte(3); // Middle of "hello"

        prompt.delete_word_forward();
        assert_eq!(prompt.input_str(), "hel world test");
        assert_eq!(prompt.cursor_byte(), 3);
    }

    #[test]
    fn test_delete_word_forward_at_space() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world".to_string());
        prompt.set_cursor_byte(5); // At space after "hello"

        prompt.delete_word_forward();
        assert_eq!(prompt.input_str(), "hello");
        assert_eq!(prompt.cursor_byte(), 5);
    }

    #[test]
    fn test_delete_word_backward_basic() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world test".to_string());
        prompt.set_cursor_byte(5); // After "hello"

        prompt.delete_word_backward();
        assert_eq!(prompt.input_str(), " world test");
        assert_eq!(prompt.cursor_byte(), 0);
    }

    #[test]
    fn test_delete_word_backward_middle() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world test".to_string());
        prompt.set_cursor_byte(8); // Middle of "world"

        prompt.delete_word_backward();
        assert_eq!(prompt.input_str(), "hello rld test");
        assert_eq!(prompt.cursor_byte(), 6);
    }

    #[test]
    fn test_delete_word_backward_at_end() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world".to_string());
        prompt.set_cursor_byte(11); // At end

        prompt.delete_word_backward();
        assert_eq!(prompt.input_str(), "hello ");
        assert_eq!(prompt.cursor_byte(), 6);
    }

    #[test]
    fn test_delete_word_with_special_chars() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("save-file-as".to_string());
        prompt.set_cursor_byte(12); // At end

        // Delete "as"
        prompt.delete_word_backward();
        assert_eq!(prompt.input_str(), "save-file-");
        assert_eq!(prompt.cursor_byte(), 10);

        // Delete "file"
        prompt.delete_word_backward();
        assert_eq!(prompt.input_str(), "save-");
        assert_eq!(prompt.cursor_byte(), 5);
    }

    #[test]
    fn test_get_text() {
        let mut prompt = Prompt::new("Find: ".to_string(), PromptType::OpenFile);
        prompt.set_input_plain("test content".to_string());

        assert_eq!(prompt.get_text(), "test content");
    }

    #[test]
    fn test_clear() {
        let mut prompt = Prompt::new("Find: ".to_string(), PromptType::OpenFile);
        prompt.set_input_plain("some text".to_string());
        prompt.set_cursor_byte(5);
        prompt.select_suggestion(Some(0));

        prompt.clear();

        assert_eq!(prompt.input_str(), "");
        assert_eq!(prompt.cursor_byte(), 0);
        assert_eq!(prompt.selected_suggestion(), None);
    }

    #[test]
    fn test_delete_forward_basic() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello".to_string());
        prompt.set_cursor_byte(1); // After 'h'

        // Simulate delete key (remove 'e')
        prompt.delete();

        assert_eq!(prompt.input_str(), "hllo");
        assert_eq!(prompt.cursor_byte(), 1);
    }

    #[test]
    fn test_delete_at_end() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello".to_string());
        prompt.set_cursor_byte(5); // At end

        // Delete at end should do nothing
        if prompt.cursor_byte() < prompt.input_str().len() {
            prompt.delete();
        }

        assert_eq!(prompt.input_str(), "hello");
        assert_eq!(prompt.cursor_byte(), 5);
    }

    #[test]
    fn test_insert_str_at_start() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("world".to_string());
        prompt.set_cursor_byte(0);

        prompt.insert_str("hello ");
        assert_eq!(prompt.input_str(), "hello world");
        assert_eq!(prompt.cursor_byte(), 6);
    }

    #[test]
    fn test_insert_str_at_middle() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("helloworld".to_string());
        prompt.set_cursor_byte(5);

        prompt.insert_str(" ");
        assert_eq!(prompt.input_str(), "hello world");
        assert_eq!(prompt.cursor_byte(), 6);
    }

    #[test]
    fn test_insert_str_at_end() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello".to_string());
        prompt.set_cursor_byte(5);

        prompt.insert_str(" world");
        assert_eq!(prompt.input_str(), "hello world");
        assert_eq!(prompt.cursor_byte(), 11);
    }

    #[test]
    fn test_delete_word_forward_empty() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("".to_string());
        prompt.set_cursor_byte(0);

        prompt.delete_word_forward();
        assert_eq!(prompt.input_str(), "");
        assert_eq!(prompt.cursor_byte(), 0);
    }

    #[test]
    fn test_delete_word_backward_empty() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("".to_string());
        prompt.set_cursor_byte(0);

        prompt.delete_word_backward();
        assert_eq!(prompt.input_str(), "");
        assert_eq!(prompt.cursor_byte(), 0);
    }

    #[test]
    fn test_delete_word_forward_only_spaces() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("   ".to_string());
        prompt.set_cursor_byte(0);

        prompt.delete_word_forward();
        assert_eq!(prompt.input_str(), "");
        assert_eq!(prompt.cursor_byte(), 0);
    }

    #[test]
    fn test_multiple_word_deletions() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("one two three four".to_string());
        prompt.set_cursor_byte(18);

        prompt.delete_word_backward(); // Delete "four"
        assert_eq!(prompt.input_str(), "one two three ");

        prompt.delete_word_backward(); // Delete "three"
        assert_eq!(prompt.input_str(), "one two ");

        prompt.delete_word_backward(); // Delete "two"
        assert_eq!(prompt.input_str(), "one ");
    }

    // Tests for selection functionality
    #[test]
    fn test_selection_with_shift_arrows() {
        let mut prompt = Prompt::new("Command: ".to_string(), PromptType::QuickOpen);
        prompt.set_input_plain("hello world".to_string());
        prompt.set_cursor_byte(5); // After "hello"

        // No selection initially
        assert!(!prompt.has_selection());
        assert_eq!(prompt.selected_text(), None);

        // Move right selecting - should select " "
        prompt.move_right_selecting();
        assert!(prompt.has_selection());
        assert_eq!(prompt.selection_range(), Some((5, 6)));
        assert_eq!(prompt.selected_text(), Some(" ".to_string()));

        // Move right selecting again - should select " w"
        prompt.move_right_selecting();
        assert_eq!(prompt.selection_range(), Some((5, 7)));
        assert_eq!(prompt.selected_text(), Some(" w".to_string()));

        // Move left selecting - should shrink to " "
        prompt.move_left_selecting();
        assert_eq!(prompt.selection_range(), Some((5, 6)));
        assert_eq!(prompt.selected_text(), Some(" ".to_string()));
    }

    #[test]
    fn test_selection_backward() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("abcdef".to_string());
        prompt.set_cursor_byte(4); // After "abcd"

        // Select backward
        prompt.move_left_selecting();
        prompt.move_left_selecting();
        assert!(prompt.has_selection());
        assert_eq!(prompt.selection_range(), Some((2, 4)));
        assert_eq!(prompt.selected_text(), Some("cd".to_string()));
    }

    #[test]
    fn test_selection_with_home_end() {
        let mut prompt = Prompt::new("Prompt: ".to_string(), PromptType::QuickOpen);
        prompt.set_input_plain("select this text".to_string());
        prompt.set_cursor_byte(7); // After "select "

        // Select to end
        prompt.move_end_selecting();
        assert_eq!(prompt.selection_range(), Some((7, 16)));
        assert_eq!(prompt.selected_text(), Some("this text".to_string()));

        // Clear and select from current position to home
        prompt.clear_selection();
        prompt.move_home_selecting();
        assert_eq!(prompt.selection_range(), Some((0, 16)));
        assert_eq!(prompt.selected_text(), Some("select this text".to_string()));
    }

    #[test]
    fn test_word_selection() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("one two three".to_string());
        prompt.set_cursor_byte(4); // After "one "

        // Select word right
        prompt.move_word_right_selecting();
        assert_eq!(prompt.selection_range(), Some((4, 7)));
        assert_eq!(prompt.selected_text(), Some("two".to_string()));

        // Select another word
        prompt.move_word_right_selecting();
        assert_eq!(prompt.selection_range(), Some((4, 13)));
        assert_eq!(prompt.selected_text(), Some("two three".to_string()));
    }

    #[test]
    fn test_word_selection_backward() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("one two three".to_string());
        prompt.set_cursor_byte(13); // At end

        // Select word left - moves to start of "three"
        prompt.move_word_left_selecting();
        assert_eq!(prompt.selection_range(), Some((8, 13)));
        assert_eq!(prompt.selected_text(), Some("three".to_string()));

        // Note: Currently, calling move_word_left_selecting again when already
        // at a word boundary doesn't move further back. This matches the behavior
        // of find_word_start_str which finds the start of the current word.
        // For multi-word backward selection, move cursor backward first, then select.
    }

    #[test]
    fn test_delete_selection() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world".to_string());
        prompt.set_cursor_byte(5);

        // Select " world"
        prompt.move_end_selecting();
        assert_eq!(prompt.selected_text(), Some(" world".to_string()));

        // Delete selection
        let deleted = prompt.delete_selection();
        assert_eq!(deleted, Some(" world".to_string()));
        assert_eq!(prompt.input_str(), "hello");
        assert_eq!(prompt.cursor_byte(), 5);
        assert!(!prompt.has_selection());
    }

    #[test]
    fn test_insert_deletes_selection() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello world".to_string());
        prompt.set_cursor_byte(0);

        // Select "hello"
        for _ in 0..5 {
            prompt.move_right_selecting();
        }
        assert_eq!(prompt.selected_text(), Some("hello".to_string()));

        // Insert text - should delete selection first
        prompt.insert_str("goodbye");
        assert_eq!(prompt.input_str(), "goodbye world");
        assert_eq!(prompt.cursor_byte(), 7);
        assert!(!prompt.has_selection());
    }

    #[test]
    fn test_clear_selection() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("test".to_string());
        prompt.set_cursor_byte(0);

        // Create selection
        prompt.move_end_selecting();
        assert!(prompt.has_selection());

        // Clear selection
        prompt.clear_selection();
        assert!(!prompt.has_selection());
        assert_eq!(prompt.cursor_byte(), 4); // Cursor should remain at end
        assert_eq!(prompt.input_str(), "test"); // Input unchanged
    }

    #[test]
    fn test_selection_edge_cases() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("abc".to_string());
        prompt.set_cursor_byte(3);

        // Select beyond end should stop at end (no movement, no selection)
        prompt.move_right_selecting();
        assert_eq!(prompt.cursor_byte(), 3);
        // Since cursor didn't move, anchor equals cursor, so no selection
        assert_eq!(prompt.selection_range(), None);
        assert_eq!(prompt.selected_text(), None);

        // Delete non-existent selection should return None
        assert_eq!(prompt.delete_selection(), None);
        assert_eq!(prompt.input_str(), "abc");
    }

    #[test]
    fn test_selection_with_unicode() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("hello 世界 world".to_string());
        prompt.set_cursor_byte(6); // After "hello "

        // Select the Chinese characters
        for _ in 0..2 {
            prompt.move_right_selecting();
        }

        let selected = prompt.selected_text().unwrap();
        assert_eq!(selected, "世界");

        // Delete should work correctly
        prompt.delete_selection();
        assert_eq!(prompt.input_str(), "hello  world");
    }

    // BUG REPRODUCTION TESTS

    /// Test that Ctrl+Shift+Left continues past first word boundary (was bug #2)
    #[test]
    fn test_word_selection_continues_across_words() {
        let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
        prompt.set_input_plain("one two three".to_string());
        prompt.set_cursor_byte(13); // At end

        // First Ctrl+Shift+Left - selects "three"
        prompt.move_word_left_selecting();
        assert_eq!(prompt.selection_range(), Some((8, 13)));
        assert_eq!(prompt.selected_text(), Some("three".to_string()));

        // Second Ctrl+Shift+Left - should extend to "two three"
        // Now correctly moves back one more word when already at word boundary
        prompt.move_word_left_selecting();

        // Selection should extend to include "two three"
        assert_eq!(prompt.selection_range(), Some((4, 13)));
        assert_eq!(prompt.selected_text(), Some("two three".to_string()));
    }

    // Property-based tests for Prompt operations
    #[cfg(test)]
    mod property_tests {
        use super::*;
        use proptest::prelude::*;

        proptest! {
            /// Property: delete_word_backward should never increase input length
            #[test]
            fn prop_delete_word_backward_shrinks(
                input in "[a-zA-Z0-9_ ]{0,50}",
                cursor_pos in 0usize..50
            ) {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input.clone());
                prompt.set_cursor_byte(cursor_pos.min(input.len()));

                let original_len = prompt.input_str().len();
                prompt.delete_word_backward();

                prop_assert!(prompt.input_str().len() <= original_len);
            }

            /// Property: delete_word_forward should never increase input length
            #[test]
            fn prop_delete_word_forward_shrinks(
                input in "[a-zA-Z0-9_ ]{0,50}",
                cursor_pos in 0usize..50
            ) {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input.clone());
                prompt.set_cursor_byte(cursor_pos.min(input.len()));

                let original_len = prompt.input_str().len();
                prompt.delete_word_forward();

                prop_assert!(prompt.input_str().len() <= original_len);
            }

            /// Property: delete_word_backward should not move cursor past input start
            #[test]
            fn prop_delete_word_backward_cursor_valid(
                input in "[a-zA-Z0-9_ ]{0,50}",
                cursor_pos in 0usize..50
            ) {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input.clone());
                prompt.set_cursor_byte(cursor_pos.min(input.len()));

                prompt.delete_word_backward();

                prop_assert!(prompt.cursor_byte() <= prompt.input_str().len());
            }

            /// Property: delete_word_forward should keep cursor in valid range
            #[test]
            fn prop_delete_word_forward_cursor_valid(
                input in "[a-zA-Z0-9_ ]{0,50}",
                cursor_pos in 0usize..50
            ) {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input.clone());
                prompt.set_cursor_byte(cursor_pos.min(input.len()));

                prompt.delete_word_forward();

                prop_assert!(prompt.cursor_byte() <= prompt.input_str().len());
            }

            /// Property: insert_str should increase length by inserted text length
            #[test]
            fn prop_insert_str_length(
                input in "[a-zA-Z0-9_ ]{0,30}",
                insert in "[a-zA-Z0-9_ ]{0,20}",
                cursor_pos in 0usize..30
            ) {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input.clone());
                prompt.set_cursor_byte(cursor_pos.min(input.len()));

                let original_len = prompt.input_str().len();
                prompt.insert_str(&insert);

                prop_assert_eq!(prompt.input_str().len(), original_len + insert.len());
            }

            /// Property: insert_str should move cursor by inserted text length
            #[test]
            fn prop_insert_str_cursor(
                input in "[a-zA-Z0-9_ ]{0,30}",
                insert in "[a-zA-Z0-9_ ]{0,20}",
                cursor_pos in 0usize..30
            ) {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input.clone());
                let original_pos = cursor_pos.min(input.len());
                prompt.set_cursor_byte(original_pos);

                prompt.insert_str(&insert);

                prop_assert_eq!(prompt.cursor_byte(), original_pos + insert.len());
            }

            /// Property: clear should always result in empty string and zero cursor
            #[test]
            fn prop_clear_resets(input in "[a-zA-Z0-9_ ]{0,50}") {
                let mut prompt = Prompt::new("Test: ".to_string(), PromptType::Search);
                prompt.set_input_plain(input);
                prompt.set_cursor_byte(prompt.input_str().len());

                prompt.clear();

                prop_assert_eq!(prompt.input_str(), "");
                prop_assert_eq!(prompt.cursor_byte(), 0);
            }
        }
    }
}
