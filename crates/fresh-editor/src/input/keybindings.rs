use crate::config::Config;
use crossterm::event::{KeyCode, KeyEvent, KeyModifiers, MouseButton};
use fresh_i18n::t;
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};

/// Normalize a key for consistent lookup in keybinding resolution.
///
/// Terminals vary in how they report certain keys:
/// - BackTab already encodes Shift+Tab, but some terminals also set SHIFT —
///   strip the redundant SHIFT so bindings defined as "BackTab" match.
/// - Shift+Backspace has no distinct semantics from plain Backspace — strip
///   the redundant SHIFT so bindings defined as "Backspace" match both.
/// - Uppercase letters may arrive as `Char('P')` + SHIFT (real Shift press
///   with kitty keyboard protocol), `Char('P')` without SHIFT (typical
///   terminal — the case carries the shift information, including with ALT:
///   Alt+Shift+F arrives as `Char('F')` + ALT), or `Char('A')` with only
///   CONTROL (CapsLock+Ctrl+A in some terminals). Lowercase the character and
///   infer SHIFT so that a binding defined as `Shift+P` / `Alt+Shift+F`
///   matches whether or not the terminal reports the modifier. The one
///   exception is CONTROL: an uppercase letter with Ctrl is ambiguous between
///   CapsLock+Ctrl+letter and Shift+Ctrl+letter, and treating it as the
///   former preserves the long-standing intent that CapsLock+Ctrl+A still
///   triggers the `Ctrl+A` binding — so don't infer SHIFT when CONTROL is set.
pub(crate) fn normalize_key(code: KeyCode, modifiers: KeyModifiers) -> (KeyCode, KeyModifiers) {
    if code == KeyCode::BackTab {
        return (code, modifiers.difference(KeyModifiers::SHIFT));
    }
    if code == KeyCode::Backspace {
        return (code, modifiers.difference(KeyModifiers::SHIFT));
    }
    if let KeyCode::Char(c) = code {
        if c.is_ascii_uppercase() {
            let new_modifiers = if modifiers.contains(KeyModifiers::CONTROL) {
                modifiers
            } else {
                modifiers | KeyModifiers::SHIFT
            };
            return (KeyCode::Char(c.to_ascii_lowercase()), new_modifiers);
        }
    }
    (code, modifiers)
}

/// Global flag to force Linux-style keybinding display (Alt/Shift instead of ⌥/⇧)
/// This is primarily used in tests to ensure consistent output across platforms.
static FORCE_LINUX_KEYBINDINGS: AtomicBool = AtomicBool::new(false);

/// Force Linux-style keybinding display (Alt/Shift instead of ⌥/⇧)
/// Call this in tests to ensure consistent output regardless of platform.
pub fn set_force_linux_keybindings(force: bool) {
    FORCE_LINUX_KEYBINDINGS.store(force, Ordering::SeqCst);
}

/// Check if we should use macOS-style symbols for Alt and Shift keybindings
fn use_macos_symbols() -> bool {
    if FORCE_LINUX_KEYBINDINGS.load(Ordering::SeqCst) {
        return false;
    }
    cfg!(target_os = "macos")
}

/// Check if the given modifiers allow text input (character insertion).
///
/// Returns true for:
/// - No modifiers
/// - Shift only (for uppercase letters, symbols)
/// - Ctrl+Alt on Windows (AltGr key, used for special characters on international keyboards)
///
/// On Windows, the AltGr key is reported as Ctrl+Alt by crossterm, which is needed for
/// typing characters like @, [, ], {, }, etc. on German, French, and other keyboard layouts.
/// See: https://github.com/crossterm-rs/crossterm/issues/820
pub(crate) fn is_text_input_modifier(modifiers: KeyModifiers) -> bool {
    if modifiers.is_empty() || modifiers == KeyModifiers::SHIFT {
        return true;
    }

    // Windows: AltGr is reported as Ctrl+Alt by crossterm.
    // AltGr+Shift is needed for some layouts (e.g. Italian: AltGr+Shift+è = '{').
    // See: https://github.com/sinelaw/fresh/issues/993
    #[cfg(windows)]
    if modifiers == (KeyModifiers::CONTROL | KeyModifiers::ALT)
        || modifiers == (KeyModifiers::CONTROL | KeyModifiers::ALT | KeyModifiers::SHIFT)
    {
        return true;
    }

    false
}

/// Format a keybinding as a user-friendly string
/// On macOS, uses native symbols: ⌃ (Control), ⌥ (Option), ⇧ (Shift) without separators
/// On other platforms, uses "Ctrl+Alt+Shift+" format
pub fn format_keybinding(keycode: &KeyCode, modifiers: &KeyModifiers) -> String {
    let mut result = String::new();

    // On macOS, use native symbols: ⌃ (Control), ⌥ (Option/Alt), ⇧ (Shift), ⌘ (Command)
    let (ctrl_label, alt_label, shift_label, super_label) = if use_macos_symbols() {
        ("⌃", "⌥", "⇧", "⌘")
    } else {
        ("Ctrl", "Alt", "Shift", "Super")
    };

    let use_plus = !use_macos_symbols();

    if modifiers.contains(KeyModifiers::SUPER) {
        result.push_str(super_label);
        if use_plus {
            result.push('+');
        }
    }
    if modifiers.contains(KeyModifiers::CONTROL) {
        result.push_str(ctrl_label);
        if use_plus {
            result.push('+');
        }
    }
    if modifiers.contains(KeyModifiers::ALT) {
        result.push_str(alt_label);
        if use_plus {
            result.push('+');
        }
    }
    if modifiers.contains(KeyModifiers::SHIFT) {
        result.push_str(shift_label);
        if use_plus {
            result.push('+');
        }
    }

    match keycode {
        KeyCode::Enter => result.push_str("Enter"),
        KeyCode::Backspace => result.push_str("Backspace"),
        KeyCode::Delete => result.push_str("Del"),
        KeyCode::Tab => result.push_str("Tab"),
        KeyCode::Esc => result.push_str("Esc"),
        KeyCode::Left => result.push('←'),
        KeyCode::Right => result.push('→'),
        KeyCode::Up => result.push('↑'),
        KeyCode::Down => result.push('↓'),
        KeyCode::Home => result.push_str("Home"),
        KeyCode::End => result.push_str("End"),
        KeyCode::PageUp => result.push_str("PgUp"),
        KeyCode::PageDown => result.push_str("PgDn"),
        KeyCode::Char(' ') => result.push_str("Space"),
        KeyCode::Char(c) => result.push_str(&c.to_uppercase().to_string()),
        KeyCode::F(n) => result.push_str(&format!("F{}", n)),
        _ => return String::new(),
    }

    result
}

/// Returns a priority score for a keybinding key.
/// Lower scores indicate canonical/preferred keys, higher scores indicate terminal equivalents.
/// This helps ensure deterministic selection when multiple keybindings exist for an action.
fn keybinding_priority_score(key: &KeyCode) -> u32 {
    match key {
        // Terminal equivalents get higher scores (deprioritized)
        KeyCode::Char('@') => 100, // Equivalent of Space
        KeyCode::Char('7') => 100, // Equivalent of /
        KeyCode::Char('_') => 100, // Equivalent of -
        // Ctrl+H as backspace equivalent is handled differently (only plain Ctrl+H)
        // All other keys get default priority
        _ => 0,
    }
}

/// Returns terminal key equivalents for a given key combination.
///
/// Some key combinations are sent differently by terminals:
/// - Ctrl+/ is often sent as Ctrl+7
/// - Ctrl+Backspace is often sent as Ctrl+H
/// - Ctrl+Space is often sent as Ctrl+@ (NUL)
/// - Ctrl+[ is often sent as Escape
///
/// This function returns any equivalent key combinations that should be
/// treated as aliases for the given key.
pub fn terminal_key_equivalents(
    key: KeyCode,
    modifiers: KeyModifiers,
) -> Vec<(KeyCode, KeyModifiers)> {
    let mut equivalents = Vec::new();

    // Only consider equivalents when Ctrl is pressed
    if modifiers.contains(KeyModifiers::CONTROL) {
        let base_modifiers = modifiers; // Keep all modifiers including Ctrl

        match key {
            // Ctrl+/ is often sent as Ctrl+7
            KeyCode::Char('/') => {
                equivalents.push((KeyCode::Char('7'), base_modifiers));
            }
            KeyCode::Char('7') => {
                equivalents.push((KeyCode::Char('/'), base_modifiers));
            }

            // Ctrl+Backspace is often sent as Ctrl+H
            KeyCode::Backspace => {
                equivalents.push((KeyCode::Char('h'), base_modifiers));
            }
            KeyCode::Char('h') if modifiers == KeyModifiers::CONTROL => {
                // Only add Backspace equivalent for plain Ctrl+H (not Ctrl+Shift+H etc.)
                equivalents.push((KeyCode::Backspace, base_modifiers));
            }

            // Ctrl+Space is often sent as Ctrl+@ (NUL character, code 0)
            KeyCode::Char(' ') => {
                equivalents.push((KeyCode::Char('@'), base_modifiers));
            }
            KeyCode::Char('@') => {
                equivalents.push((KeyCode::Char(' '), base_modifiers));
            }

            // Ctrl+- is often sent as Ctrl+_
            KeyCode::Char('-') => {
                equivalents.push((KeyCode::Char('_'), base_modifiers));
            }
            KeyCode::Char('_') => {
                equivalents.push((KeyCode::Char('-'), base_modifiers));
            }

            _ => {}
        }
    }

    equivalents
}

/// Context in which a keybinding is active
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum KeyContext {
    /// Global bindings that work in all contexts (checked first with highest priority)
    Global,
    /// Normal editing mode
    Normal,
    /// Prompt/minibuffer is active
    Prompt,
    /// A find/replace search prompt is active. A narrowing of `Prompt`: it
    /// owns the match-mode toggles (case / whole word / regex / confirm-each)
    /// and falls through to `Prompt` for every generic editing/navigation key.
    /// Keeping these toggles out of the broad `Prompt` scope is what stops
    /// e.g. Alt+W from flipping whole-word match mode while an unrelated
    /// prompt (the save/discard/cancel close confirmation) is up.
    SearchPrompt,
    /// Popup window is visible
    Popup,
    /// Completion popup is visible (LSP or non-LSP). Takes precedence over `Popup`
    /// for `PopupKind::Completion` so accept/dismiss can be bound independently
    /// of the generic popup keys (Enter/Esc/Up/Down/PageUp/PageDown).
    Completion,
    /// File explorer has focus
    FileExplorer,
    /// The editor-global orchestrator dock has focus. Like
    /// `FileExplorer` it is a persistent, non-modal chrome region, but
    /// it is owned by the `Editor` (not per-window) — it shows all
    /// sessions and survives session switches.
    Dock,
    /// Menu bar is active
    Menu,
    /// Terminal has focus
    Terminal,
    /// Settings modal is active
    Settings,
    /// Composite buffer (side-by-side diff) has focus
    CompositeBuffer,
    /// Buffer-local mode context (e.g. "search-replace-list")
    Mode(String),
}

impl KeyContext {
    /// Whether this context should allow all Normal-context bindings as fallbacks.
    ///
    /// CompositeBuffer is a specialized Normal view with extra context-specific
    /// bindings layered on top. All standard navigation bindings (arrows,
    /// PageUp/Down, etc.) should still work, so it falls through fully to
    /// Normal rather than restricting to application-wide actions only.
    pub fn allows_normal_fallthrough(&self) -> bool {
        matches!(self, Self::CompositeBuffer)
    }

    /// Whether this context should allow Normal-context bindings to fall
    /// through when the action is in the curated UI / navigation set
    /// (`is_ui_fallthrough_action`): tab/buffer switching, split navigation,
    /// palette, settings, etc. These actions don't depend on a text cursor
    /// and naturally apply to whichever buffer is currently active, so
    /// users expect them to work even when keyboard focus is elsewhere
    /// (e.g. on the file explorer). Issue #1903.
    ///
    /// Also true for plugin `Mode(_)` contexts so that focus inside a
    /// panel (search/replace, dashboard, git log, …) doesn't swallow
    /// global navigation keys. `is_ui_fallthrough_action` is the curated
    /// whitelist (split nav, palette, save, quit, help, …) — none of
    /// which a sensible plugin mode would want to suppress. See §18 of
    /// `docs/internal/search-replace-scope-replan-on-widgets.md`.
    pub fn allows_ui_fallthrough(&self) -> bool {
        matches!(self, Self::FileExplorer | Self::Dock | Self::Mode(_))
    }

    /// Check if a context should allow input
    pub fn allows_text_input(&self) -> bool {
        matches!(
            self,
            Self::Normal | Self::Prompt | Self::SearchPrompt | Self::FileExplorer
        )
    }

    /// The context whose bindings this context inherits when it has no binding
    /// of its own for a key. `SearchPrompt` is a narrowing of `Prompt`, so it
    /// inherits all of `Prompt`'s editing/navigation/confirm keys and only
    /// adds (or overrides) the few search-option toggles it owns. Checked
    /// after this context's own bindings but before the Normal fallthrough.
    pub fn parent_context(&self) -> Option<Self> {
        match self {
            Self::SearchPrompt => Some(Self::Prompt),
            _ => None,
        }
    }

    /// Parse context from a "when" string
    pub fn from_when_clause(when: &str) -> Option<Self> {
        let trimmed = when.trim();
        if let Some(mode_name) = trimmed.strip_prefix("mode:") {
            return Some(Self::Mode(mode_name.to_string()));
        }
        Some(match trimmed {
            "global" => Self::Global,
            "prompt" => Self::Prompt,
            "searchPrompt" | "search_prompt" => Self::SearchPrompt,
            "popup" => Self::Popup,
            "completion" => Self::Completion,
            "fileExplorer" | "file_explorer" => Self::FileExplorer,
            "dock" => Self::Dock,
            "normal" => Self::Normal,
            "menu" => Self::Menu,
            "terminal" => Self::Terminal,
            "settings" => Self::Settings,
            "compositeBuffer" | "composite_buffer" => Self::CompositeBuffer,
            _ => return None,
        })
    }

    /// Convert context to "when" clause string
    pub fn to_when_clause(&self) -> String {
        match self {
            Self::Global => "global".to_string(),
            Self::Normal => "normal".to_string(),
            Self::Prompt => "prompt".to_string(),
            Self::SearchPrompt => "searchPrompt".to_string(),
            Self::Popup => "popup".to_string(),
            Self::Completion => "completion".to_string(),
            Self::FileExplorer => "fileExplorer".to_string(),
            Self::Dock => "dock".to_string(),
            Self::Menu => "menu".to_string(),
            Self::Terminal => "terminal".to_string(),
            Self::Settings => "settings".to_string(),
            Self::CompositeBuffer => "compositeBuffer".to_string(),
            Self::Mode(name) => format!("mode:{}", name),
        }
    }
}

/// High-level actions that can be performed in the editor
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum Action {
    // Character input
    InsertChar(char),
    InsertNewline,
    InsertTab,

    // Basic movement
    MoveLeft,
    MoveRight,
    MoveUp,
    MoveDown,
    ViMoveUp,   // Vim 'k' - move up, clamping the caret to the line's last char
    ViMoveDown, // Vim 'j' - move down, clamping the caret to the line's last char
    MoveWordLeft,
    MoveWordRight,
    MoveWordEnd,     // Move to end of current word (Ctrl+Right style, past the end)
    ViMoveWordEnd,   // Vim 'e' - move to end of word (ON last char, advances from word-end)
    MoveLeftInLine,  // Move left without crossing line boundaries
    MoveRightInLine, // Move right without crossing line boundaries
    MoveLineStart,
    MoveLineEnd,
    MoveLineUp,
    MoveLineDown,
    MoveToParagraphUp,
    MoveToParagraphDown,
    MovePageUp,
    MovePageDown,
    MoveDocumentStart,
    MoveDocumentEnd,

    // Selection movement (extends selection while moving)
    SelectLeft,
    SelectRight,
    SelectUp,
    SelectDown,
    SelectToParagraphUp,   // Jump to previous empty line with selection
    SelectToParagraphDown, // Jump to next empty line with selection
    SelectWordLeft,
    SelectWordRight,
    SelectWordEnd,   // Select to end of current word
    ViSelectWordEnd, // Vim 'e' selection - select to end of word (ON last char)
    SelectLineStart,
    SelectLineEnd,
    SelectDocumentStart,
    SelectDocumentEnd,
    SelectPageUp,
    SelectPageDown,
    SelectAll,
    SelectWord,
    SelectLine,
    ExpandSelection,
    ExpandLineSelection,

    // Block/rectangular selection (column-wise)
    BlockSelectLeft,
    BlockSelectRight,
    BlockSelectUp,
    BlockSelectDown,

    // Editing
    DeleteBackward,
    DeleteForward,
    DeleteWordBackward,
    DeleteWordForward,
    DeleteLine,
    DeleteToLineEnd,
    DeleteToLineStart,
    DeleteViWordEnd, // Delete from cursor to end of word (vim de)
    TransposeChars,
    OpenLine,
    /// Open a new line below the cursor's line (vi's `o`): line end, then
    /// Enter taking only the edit rules that add text at the cursor.
    InsertLineBelow,
    DuplicateLine,
    DuplicateLineAbove,

    // View
    Recenter,

    // Selection
    SetMark,
    CancelMark,
    ClearMark,

    // Clipboard
    Copy,
    CopyWithTheme(String),
    Cut,
    Paste,
    /// Copy the absolute filesystem path of the active buffer's file to the clipboard.
    CopyFilePath,
    /// Copy the active buffer's file path relative to the workspace root, falling
    /// back to the absolute path if the file lives outside the workspace.
    CopyRelativeFilePath,

    // Vi-style yank (copy without selection, then restore cursor)
    YankWordForward,
    YankWordBackward,
    YankToLineEnd,
    YankToLineStart,
    YankViWordEnd, // Yank from cursor to end of word (vim ye)

    // Multi-cursor
    AddCursorAbove,
    AddCursorBelow,
    AddCursorNextMatch,
    AddCursorsToLineEnds,
    RemoveSecondaryCursors,

    // File operations
    Save,
    SaveAs,
    SaveAll,
    Open,
    /// Pick a file closed in this window and open it again.
    RecentFiles,
    SwitchProject,
    New,
    Close,
    CloseTab,
    Quit,
    ForceQuit,
    Detach,
    Revert,
    ToggleAutoRevert,
    ReviewInterruptedSaves,
    RecoverUnsavedBuffer,
    FormatBuffer,
    TrimTrailingWhitespace,
    EnsureFinalNewline,

    // Navigation
    GotoLine,
    ScanLineIndex,
    GoToMatchingBracket,
    JumpToNextError,
    JumpToPreviousError,

    // Smart editing
    SmartHome,
    /// `SmartHome` extending the selection instead of moving the cursor.
    SelectSmartHome,
    /// Move to the first non-whitespace character of the line, without
    /// toggling (Emacs `back-to-indentation`).
    MoveToIndentation,
    DedentSelection,
    ToggleComment,
    DabbrevExpand,
    ToggleFold,
    FoldAll,
    UnfoldAll,

    // Bookmarks
    SetBookmark(char),
    JumpToBookmark(char),
    ClearBookmark(char),
    ListBookmarks,

    // Search options
    ToggleSearchCaseSensitive,
    ToggleSearchWholeWord,
    ToggleSearchRegex,
    ToggleSearchConfirmEach,

    // Macros
    StartMacroRecording,
    StopMacroRecording,
    PlayMacro(char),
    ToggleMacroRecording(char),
    ShowMacro(char),
    ListMacros,
    PromptRecordMacro,
    PromptPlayMacro,
    PlayLastMacro,
    /// Prompt for a register, then append its macro to `init.ts` as an
    /// editable `editor.defineMacro(...)` block and reload.
    PromptSaveMacroToInit,
    /// Prompt for a register, then append its macro to `init.ts` as an
    /// editable `registerHandler`/`registerCommand` stub and reload.
    PromptPromoteMacro,

    // Bookmarks (prompt-based)
    PromptSetBookmark,
    PromptJumpToBookmark,

    // Undo/redo
    Undo,
    Redo,

    // View
    ScrollUp,
    ScrollDown,
    ShowHelp,
    ShowKeyboardShortcuts,
    ShowWarnings,
    ShowStatusLog,
    ShowLspStatus,
    ShowRemoteIndicatorMenu,
    ShowReadOnlyMenu,
    /// Offer/confirm an in-editor update when a new version is available.
    UpdateFresh,
    /// Open the background self-update log (always the local copy).
    OpenUpdateLog,
    ClearWarnings,
    CommandPalette, // Alias for QuickOpen — kept for keymap/plugin compatibility
    /// Quick Open - unified prompt with prefix-based provider routing
    QuickOpen,
    /// Quick Open - buffers (prefix: "#")
    QuickOpenBuffers,
    /// Quick Open - files (empty prefix)
    QuickOpenFiles,
    /// Open Live Grep as a floating overlay (issue #1796).
    OpenLiveGrep,
    /// Re-open Live Grep with the prior query and selection.
    ResumeLiveGrep,
    /// Toggle focus on the Utility Dock. If the dock exists and is not
    /// focused, focus it. If it is focused, return focus to the
    /// previously active editor split.
    ToggleUtilityDock,
    /// Open a terminal inside the Utility Dock (creates the dock if
    /// absent; otherwise swaps the active dock buffer to a terminal).
    OpenTerminalInDock,
    /// Switch the Live Grep overlay to the next available registered
    /// search provider (skipping unavailable ones), then re-run the
    /// current query under it. Plumbs through to the
    /// `live_grep_cycle_provider` plugin handler.
    CycleLiveGrepProvider,
    ToggleLineWrap,
    BidiCycleParagraphDirection,
    BidiToggleUiDirection,
    BidiToggle,
    BidiToggleControlMarkers,
    /// `editor.bidi_reordering`: Fresh reorders right-to-left text and
    /// turns off a detected terminal's own reordering.
    BidiReorderAuto,
    /// `editor.bidi_reordering`: Fresh reorders, telling the terminal only
    /// in the standard way.
    BidiReorderEditor,
    /// `editor.bidi_reordering`: the terminal reorders; Fresh does not.
    BidiReorderTerminal,
    /// This document's lines take their direction from their first letter.
    BidiParagraphAuto,
    /// Every line of this document is right-to-left.
    BidiParagraphRtl,
    /// Every line of this document is left-to-right.
    BidiParagraphLtr,
    ToggleCurrentLineHighlight,
    ToggleOccurrenceHighlight,
    ToggleReadOnly,
    TogglePageView,
    SetPageWidth,
    InspectThemeAtCursor,
    ShowThemeInfoAtPointer,
    SelectTheme,
    SelectKeybindingMap,
    SelectCursorStyle,
    SelectLocale,

    // Buffer/tab navigation
    NextBuffer,
    PrevBuffer,
    SwitchToPreviousTab,
    SwitchToTabByName,

    // Tab scrolling
    ScrollTabsLeft,
    ScrollTabsRight,

    // Position history navigation
    NavigateBack,
    NavigateForward,

    // Split view operations
    SplitHorizontal,
    SplitVertical,
    CloseSplit,
    NextSplit,
    PrevSplit,
    NextWindow,
    PrevWindow,
    /// Move the focused tab into its own new orchestrator workspace over the
    /// same project root (a co-tenant window).
    ExtractTabToNewWorkspace,
    NextPane,
    PrevPane,
    IncreaseSplitSize,
    DecreaseSplitSize,
    ToggleMaximizeSplit,

    // Prompt mode actions
    PromptConfirm,
    /// PromptConfirm with recorded text for macro playback
    PromptConfirmWithText(String),
    /// A key handed to a plugin waiting on `editor.getNextKey()`. Such a key
    /// never reaches `handle_action`, so it is recorded as this step for a
    /// macro to replay it; the chord is spelled `"x"`, `"ctrl+x"`, ….
    PluginNextKey(String),
    PromptCancel,
    PromptBackspace,
    PromptDelete,
    PromptMoveLeft,
    PromptMoveRight,
    PromptMoveStart,
    PromptMoveEnd,
    PromptSelectPrev,
    PromptSelectNext,
    PromptPageUp,
    PromptPageDown,
    PromptAcceptSuggestion,
    PromptMoveWordLeft,
    PromptMoveWordRight,
    // Advanced prompt editing (word operations, clipboard)
    PromptDeleteWordForward,
    PromptDeleteWordBackward,
    PromptDeleteToLineEnd,
    PromptCopy,
    PromptCut,
    PromptPaste,
    // Prompt selection actions
    PromptMoveLeftSelecting,
    PromptMoveRightSelecting,
    PromptMoveHomeSelecting,
    PromptMoveEndSelecting,
    PromptSelectWordLeft,
    PromptSelectWordRight,
    PromptSelectAll,

    // File browser actions
    FileBrowserToggleHidden,
    FileBrowserToggleDetectEncoding,

    // Popup mode actions
    PopupSelectNext,
    PopupSelectPrev,
    PopupPageUp,
    PopupPageDown,
    PopupConfirm,
    PopupCancel,
    /// Transfer keyboard focus to the topmost visible popup. LSP popups
    /// are shown unfocused (so they don't silently swallow keystrokes);
    /// this action lets the user grab them with the keyboard. Default
    /// binding is `Alt+T` and is configurable via the keybinding map.
    PopupFocus,

    // Completion popup actions (override generic Popup keys for PopupKind::Completion)
    CompletionAccept,
    CompletionDismiss,

    // File explorer operations
    ToggleFileExplorer,
    // File explorer side (left/right) toggle
    ToggleFileExplorerSide,
    // Menu bar visibility
    ToggleMenuBar,
    // Tab bar visibility
    ToggleTabBar,
    // Status bar visibility
    ToggleStatusBar,
    // Prompt line visibility
    TogglePromptLine,
    // Scrollbar visibility
    ToggleVerticalScrollbar,
    ToggleHorizontalScrollbar,
    FocusFileExplorer,
    FocusEditor,
    /// Toggle keyboard focus between the editor/explorer area and the
    /// persistent orchestrator dock (the left session column). When the
    /// dock is hidden, this opens and focuses it.
    ToggleDockFocus,
    /// Cycle keyboard focus through the sidebar: the file explorer, then
    /// each plugin section under it in order, then back to the editor.
    FocusNextSidebarSection,
    /// The same cycle the other way: the last plugin section first, then up
    /// to the file explorer, then back to the editor.
    FocusPrevSidebarSection,
    FileExplorerUp,
    FileExplorerDown,
    FileExplorerPageUp,
    FileExplorerPageDown,
    FileExplorerExpand,
    FileExplorerCollapse,
    FileExplorerOpen,
    FileExplorerRefresh,
    FileExplorerNewFile,
    FileExplorerNewDirectory,
    FileExplorerDelete,
    FileExplorerRename,
    FileExplorerToggleHidden,
    FileExplorerToggleGitignored,
    FileExplorerSearchClear,
    FileExplorerSearchBackspace,
    FileExplorerCopy,
    FileExplorerCut,
    FileExplorerPaste,
    FileExplorerDuplicate,
    FileExplorerCopyFullPath,
    FileExplorerCopyRelativePath,
    FileExplorerExtendSelectionUp,
    FileExplorerExtendSelectionDown,
    FileExplorerToggleSelect,
    FileExplorerSelectAll,

    // LSP operations
    LspCompletion,
    LspGotoDefinition,
    LspReferences,
    LspImplementation,
    LspRename,
    LspHover,
    LspSignatureHelp,
    LspCodeActions,
    LspRestart,
    LspStop,
    LspToggleForBuffer,
    ToggleInlayHints,
    ToggleMouseHover,

    // View toggles
    ToggleLineNumbers,
    /// Toggle line-number visibility for the current buffer only (per-buffer
    /// override that persists across restart, without touching the global
    /// default or other buffers).
    ToggleLineNumbersCurrentBuffer,
    /// Toggle line wrap for the current buffer only (per-buffer override that
    /// persists across restart, without touching the global default or other
    /// buffers).
    ToggleLineWrapCurrentBuffer,
    /// Toggle virtual space (off ↔ on) for the current buffer only
    ToggleVirtualSpaceCurrentBuffer,
    /// Toggle indentation guides for the current buffer only (per-buffer
    /// override that persists across restart, without touching the global
    /// `editor.indentation_guide` mode or other buffers).
    ToggleIndentationGuideCurrentBuffer,
    /// Toggle the gutter folding indicators for the current buffer only
    /// (per-buffer override that persists across restart). Existing folds are
    /// left alone; only the ▾/▸ arrows are hidden.
    ToggleFoldIndicatorsCurrentBuffer,
    /// Toggle the current-line highlight for the current buffer only
    /// (per-buffer override that persists across restart).
    ToggleCurrentLineHighlightCurrentBuffer,
    /// Toggle occurrence highlighting for the current buffer only
    /// (per-buffer override that persists across restart).
    ToggleOccurrenceHighlightCurrentBuffer,
    /// Playful full-screen wave that bounces all painted content around.
    TriggerWaveAnimation,
    ToggleScrollSync,
    ToggleMouseCapture,
    ToggleDebugHighlights, // Debug mode: show highlight/overlay byte ranges
    SetBackground,
    SetBackgroundBlend,

    // Buffer settings (per-buffer overrides)
    SetTabSize,
    SetLineEnding,
    SetEncoding,
    ReloadWithEncoding,
    SetLanguage,
    ToggleIndentationStyle,
    ToggleTabIndicators,
    ToggleWhitespaceIndicators,
    ResetBufferSettings,
    AddRuler,
    RemoveRuler,

    // Config operations
    DumpConfig,

    // Open this window's retained UI tree in a read-only buffer
    DumpUiTree,

    // Force a full terminal clear + redraw (fixes display corruption from external output)
    RedrawScreen,

    // Search and replace
    Search,
    FindInSelection,
    FindNext,
    FindPrevious,
    FindSelectionNext,     // Quick find next occurrence of selection (Ctrl+F3)
    FindSelectionPrevious, // Quick find previous occurrence of selection (Ctrl+Shift+F3)
    ClearSearch,           // Clear active search highlights (no-op if no search is active)
    Replace,
    QueryReplace, // Interactive replace (y/n/!/q for each match)

    // Menu navigation
    MenuActivate,     // Open menu bar (Alt or F10)
    MenuClose,        // Close menu (Esc)
    MenuLeft,         // Navigate to previous menu
    MenuRight,        // Navigate to next menu
    MenuUp,           // Navigate to previous item in menu
    MenuDown,         // Navigate to next item in menu
    MenuExecute,      // Execute selected menu item (Enter)
    MenuOpen(String), // Open a specific menu by name (e.g., "File", "Edit")

    // Keybinding map switching
    SwitchKeybindingMap(String), // Switch to a named keybinding map (e.g., "default", "emacs", "vscode")

    // Plugin custom actions
    PluginAction(String),

    // Settings operations
    OpenSettings,        // Open the settings modal
    CloseSettings,       // Close the settings modal
    SettingsSave,        // Save settings changes
    SettingsReset,       // Reset current setting to default
    SettingsToggleFocus, // Toggle focus between category and settings panels
    SettingsActivate,    // Activate/toggle the current setting
    SettingsSearch,      // Start search in settings
    SettingsHelp,        // Show settings help overlay
    SettingsIncrement,   // Increment number value or next dropdown option
    SettingsDecrement,   // Decrement number value or previous dropdown option
    SettingsInherit,     // Set nullable setting to null (inherit value)

    // Terminal operations
    OpenTerminal,      // Open a new terminal in the current split
    OpenTerminalRight, // Open a new terminal in a split to the right (vertical split)
    OpenTerminalBelow, // Open a new terminal in a split below (horizontal split)
    CloseTerminal,     // Close the current terminal
    /// Restart the exited terminal process in the current buffer, resuming the
    /// agent conversation when the terminal carries an agent-resume spec.
    RestartTerminal,
    FocusTerminal,  // Focus the terminal buffer (if viewing terminal, focus input)
    TerminalEscape, // Escape from terminal mode back to editor
    ToggleKeyboardCapture, // Toggle keyboard capture mode (all keys go to terminal)
    TerminalPaste,  // Paste clipboard contents into terminal as a single batch
    SendSelectionToTerminal, // Run the selection (or current line) in the last-focused terminal

    // Shell command operations
    ShellCommand,        // Run shell command on buffer/selection, output to new buffer
    ShellCommandReplace, // Run shell command on buffer/selection, replace content

    // Case conversion
    ToUpperCase, // Convert selection to uppercase
    ToLowerCase, // Convert selection to lowercase
    ToggleCase,  // Toggle case of character under cursor (vim ~)
    SortLines,   // Sort selected lines alphabetically

    // Input calibration
    CalibrateInput, // Open the input calibration wizard

    // Event debug
    EventDebug, // Open the event debug dialog

    // Process control
    SuspendProcess, // Suspend the editor process (SIGTSTP on Unix); resume with `fg`

    // Keybinding editor
    OpenKeybindingEditor, // Open the keybinding editor modal

    // Plugin development
    LoadPluginFromBuffer, // Load current buffer as a plugin

    // User init.ts (design M4, M5, M6)
    InitReload, // Reload ~/.config/fresh/init.ts via the existing plugin pipeline
    InitEdit,   // Open ~/.config/fresh/init.ts (creates from template if missing)
    InitCheck,  // Syntax-check ~/.config/fresh/init.ts via oxc

    // Composite buffer (side-by-side diff) hunk navigation
    CompositeNextHunk, // Navigate to the next hunk in a composite diff view
    CompositePrevHunk, // Navigate to the previous hunk in a composite diff view

    // Workspace trust (per-project process-execution policy)
    WorkspaceTrustTrust,    // Trust this workspace: allow all process execution
    WorkspaceTrustRestrict, // Restrict: no repo-controlled execution (the safe default)
    WorkspaceTrustBlock,    // Block: no process execution at all
    WorkspaceTrustPrompt,   // Open the workspace-trust dialog to change the level

    // No-op
    None,
}

/// Macro that generates both `Action::from_str` and `Action::all_action_names` from a single
/// definition, ensuring the list of valid action name strings is always in sync at compile time.
///
/// The first argument (`$args_name`) is the identifier used for the args parameter in custom
/// bodies. This is needed so that macro hygiene allows the custom body expressions to reference
/// the function parameter (both the definition and usage share the call-site span).
///
/// Four categories of action mappings:
/// - `simple`: `"name" => Variant` — no args needed
/// - `alias`: `"name" => Variant` — like simple, but only for from_str (not to_action_str)
/// - `with_char`: `"name" => Variant` — passes through `with_char(args, ...)` for char-arg actions
/// - `custom`: `"name" => Variant ["arg", ...] : { body }` — arbitrary expression using
///   `$args_name` for complex arg parsing; the bracketed list names the arg keys it reads
macro_rules! define_action_str_mapping {
    (
        $args_name:ident;
        simple { $($s_name:literal => $s_variant:ident),* $(,)? }
        alias { $($a_name:literal => $a_variant:ident),* $(,)? }
        with_char { $($c_name:literal => $c_variant:ident),* $(,)? }
        custom { $($x_name:literal => $x_variant:ident [$($x_arg:literal),*] : $x_body:expr),* $(,)? }
    ) => {
        /// Parse action from string (used when loading from config)
        pub fn from_str(s: &str, $args_name: &HashMap<String, serde_json::Value>) -> Option<Self> {
            Some(match s {
                $($s_name => Self::$s_variant,)*
                $($a_name => Self::$a_variant,)*
                $($c_name => return Self::with_char($args_name, Self::$c_variant),)*
                $($x_name => $x_body,)*
                // Unrecognized action names are treated as plugin actions, allowing
                // keybindings for plugin-registered commands to load from config.
                _ => Self::PluginAction(s.to_string()),
            })
        }

        /// Convert an action back to its string name (inverse of from_str).
        /// Returns the canonical action name string.
        pub fn to_action_str(&self) -> String {
            match self {
                $(Self::$s_variant => $s_name.to_string(),)*
                $(Self::$c_variant(_) => $c_name.to_string(),)*
                $(Self::$x_variant(_) => $x_name.to_string(),)*
                Self::PluginAction(name) => name.clone(),
            }
        }

        /// All valid action name strings, sorted alphabetically.
        /// Generated from the same macro as `from_str`, guaranteeing compile-time completeness.
        pub fn all_action_names() -> Vec<String> {
            let mut names = vec![
                $($s_name.to_string(),)*
                $($a_name.to_string(),)*
                $($c_name.to_string(),)*
                $($x_name.to_string(),)*
            ];
            names.sort();
            names
        }

        /// The arg-map keys an action reads (e.g. `["char"]` for `insert_char`).
        /// Empty for actions that take no args, and for names that aren't
        /// built-in actions.
        pub fn action_arg_keys(s: &str) -> &'static [&'static str] {
            match s {
                $($c_name => &["char"],)*
                $($x_name => &[$($x_arg),*],)*
                _ => &[],
            }
        }
    };
}

impl Action {
    fn with_char(
        args: &HashMap<String, serde_json::Value>,
        make_action: impl FnOnce(char) -> Self,
    ) -> Option<Self> {
        if let Some(serde_json::Value::String(value)) = args.get("char") {
            value.chars().next().map(make_action)
        } else {
            None
        }
    }

    define_action_str_mapping! {
        args;
        simple {
            "insert_newline" => InsertNewline,
            "insert_tab" => InsertTab,

            "move_left" => MoveLeft,
            "move_right" => MoveRight,
            "move_up" => MoveUp,
            "move_down" => MoveDown,
            "vi_move_up" => ViMoveUp,
            "vi_move_down" => ViMoveDown,
            "move_word_left" => MoveWordLeft,
            "move_word_right" => MoveWordRight,
            "move_word_end" => MoveWordEnd,
            "vi_move_word_end" => ViMoveWordEnd,
            "move_left_in_line" => MoveLeftInLine,
            "move_right_in_line" => MoveRightInLine,
            "move_line_start" => MoveLineStart,
            "move_line_end" => MoveLineEnd,
            "move_line_up" => MoveLineUp,
            "move_line_down" => MoveLineDown,
            "move_page_up" => MovePageUp,
            "move_page_down" => MovePageDown,
            "move_document_start" => MoveDocumentStart,
            "move_document_end" => MoveDocumentEnd,
            "move_to_paragraph_up" => MoveToParagraphUp,
            "move_to_paragraph_down" => MoveToParagraphDown,

            "select_left" => SelectLeft,
            "select_right" => SelectRight,
            "select_up" => SelectUp,
            "select_down" => SelectDown,
            "select_to_paragraph_up" => SelectToParagraphUp,
            "select_to_paragraph_down" => SelectToParagraphDown,
            "select_word_left" => SelectWordLeft,
            "select_word_right" => SelectWordRight,
            "select_word_end" => SelectWordEnd,
            "vi_select_word_end" => ViSelectWordEnd,
            "select_line_start" => SelectLineStart,
            "select_line_end" => SelectLineEnd,
            "select_document_start" => SelectDocumentStart,
            "select_document_end" => SelectDocumentEnd,
            "select_page_up" => SelectPageUp,
            "select_page_down" => SelectPageDown,
            "select_all" => SelectAll,
            "select_word" => SelectWord,
            "select_line" => SelectLine,
            "expand_selection" => ExpandSelection,
            "expand_line_selection" => ExpandLineSelection,

            "block_select_left" => BlockSelectLeft,
            "block_select_right" => BlockSelectRight,
            "block_select_up" => BlockSelectUp,
            "block_select_down" => BlockSelectDown,

            "delete_backward" => DeleteBackward,
            "delete_forward" => DeleteForward,
            "delete_word_backward" => DeleteWordBackward,
            "delete_word_forward" => DeleteWordForward,
            "delete_line" => DeleteLine,
            "delete_to_line_end" => DeleteToLineEnd,
            "delete_to_line_start" => DeleteToLineStart,
            "delete_vi_word_end" => DeleteViWordEnd,
            "transpose_chars" => TransposeChars,
            "open_line" => OpenLine,
            "insert_line_below" => InsertLineBelow,
            "duplicate_line" => DuplicateLine,
            "duplicate_line_above" => DuplicateLineAbove,
            "recenter" => Recenter,
            "set_mark" => SetMark,
            "cancel_mark" => CancelMark,
            "clear_mark" => ClearMark,

            "copy" => Copy,
            "cut" => Cut,
            "paste" => Paste,
            "copy_file_path" => CopyFilePath,
            "copy_relative_file_path" => CopyRelativeFilePath,

            "yank_word_forward" => YankWordForward,
            "yank_word_backward" => YankWordBackward,
            "yank_to_line_end" => YankToLineEnd,
            "yank_to_line_start" => YankToLineStart,
            "yank_vi_word_end" => YankViWordEnd,

            "add_cursor_above" => AddCursorAbove,
            "add_cursor_below" => AddCursorBelow,
            "add_cursor_next_match" => AddCursorNextMatch,
            "add_cursors_to_line_ends" => AddCursorsToLineEnds,
            "remove_secondary_cursors" => RemoveSecondaryCursors,

            "save" => Save,
            "save_as" => SaveAs,
            "save_all" => SaveAll,
            "open" => Open,
            "recent_files" => RecentFiles,
            "switch_project" => SwitchProject,
            "new" => New,
            "close" => Close,
            "close_tab" => CloseTab,
            "quit" => Quit,
            "force_quit" => ForceQuit,
            "detach" => Detach,
            "revert" => Revert,
            "toggle_auto_revert" => ToggleAutoRevert,
            "review_interrupted_saves" => ReviewInterruptedSaves,
            "recover_unsaved_buffer" => RecoverUnsavedBuffer,
            "format_buffer" => FormatBuffer,
            "trim_trailing_whitespace" => TrimTrailingWhitespace,
            "ensure_final_newline" => EnsureFinalNewline,
            "goto_line" => GotoLine,
            "scan_line_index" => ScanLineIndex,
            "goto_matching_bracket" => GoToMatchingBracket,
            "jump_to_next_error" => JumpToNextError,
            "jump_to_previous_error" => JumpToPreviousError,

            "smart_home" => SmartHome,
            "select_smart_home" => SelectSmartHome,
            "move_to_indentation" => MoveToIndentation,
            "dedent_selection" => DedentSelection,
            "toggle_comment" => ToggleComment,
            "dabbrev_expand" => DabbrevExpand,
            "toggle_fold" => ToggleFold,
            "fold_all" => FoldAll,
            "unfold_all" => UnfoldAll,

            "list_bookmarks" => ListBookmarks,

            "toggle_search_case_sensitive" => ToggleSearchCaseSensitive,
            "toggle_search_whole_word" => ToggleSearchWholeWord,
            "toggle_search_regex" => ToggleSearchRegex,
            "toggle_search_confirm_each" => ToggleSearchConfirmEach,

            "start_macro_recording" => StartMacroRecording,
            "stop_macro_recording" => StopMacroRecording,

            "list_macros" => ListMacros,
            "prompt_record_macro" => PromptRecordMacro,
            "prompt_play_macro" => PromptPlayMacro,
            "play_last_macro" => PlayLastMacro,
            "prompt_save_macro_to_init" => PromptSaveMacroToInit,
            "prompt_promote_macro" => PromptPromoteMacro,
            "prompt_set_bookmark" => PromptSetBookmark,
            "prompt_jump_to_bookmark" => PromptJumpToBookmark,

            "undo" => Undo,
            "redo" => Redo,

            "scroll_up" => ScrollUp,
            "scroll_down" => ScrollDown,
            "show_help" => ShowHelp,
            "keyboard_shortcuts" => ShowKeyboardShortcuts,
            "show_warnings" => ShowWarnings,
            "show_status_log" => ShowStatusLog,
            "show_lsp_status" => ShowLspStatus,
            "show_remote_indicator_menu" => ShowRemoteIndicatorMenu,
            "show_read_only_menu" => ShowReadOnlyMenu,
            "update_fresh" => UpdateFresh,
            "open_update_log" => OpenUpdateLog,
            "clear_warnings" => ClearWarnings,
            "command_palette" => CommandPalette,
            "quick_open" => QuickOpen,
            "quick_open_buffers" => QuickOpenBuffers,
            "quick_open_files" => QuickOpenFiles,
            "open_live_grep" => OpenLiveGrep,
            "resume_live_grep" => ResumeLiveGrep,
            "toggle_utility_dock" => ToggleUtilityDock,
            "open_terminal_in_dock" => OpenTerminalInDock,
            "cycle_live_grep_provider" => CycleLiveGrepProvider,
            "toggle_line_wrap" => ToggleLineWrap,
            "bidi_cycle_paragraph_direction" => BidiCycleParagraphDirection,
            "bidi_toggle_ui_direction" => BidiToggleUiDirection,
            "bidi_toggle" => BidiToggle,
            "bidi_toggle_control_markers" => BidiToggleControlMarkers,
            "bidi_reorder_auto" => BidiReorderAuto,
            "bidi_reorder_editor" => BidiReorderEditor,
            "bidi_reorder_terminal" => BidiReorderTerminal,
            "bidi_paragraph_auto" => BidiParagraphAuto,
            "bidi_paragraph_rtl" => BidiParagraphRtl,
            "bidi_paragraph_ltr" => BidiParagraphLtr,
            "toggle_current_line_highlight" => ToggleCurrentLineHighlight,
            "toggle_occurrence_highlight" => ToggleOccurrenceHighlight,
            "toggle_read_only" => ToggleReadOnly,
            "toggle_page_view" => TogglePageView,
            "set_page_width" => SetPageWidth,

            "next_buffer" => NextBuffer,
            "prev_buffer" => PrevBuffer,
            "switch_to_previous_tab" => SwitchToPreviousTab,
            "switch_to_tab_by_name" => SwitchToTabByName,
            "scroll_tabs_left" => ScrollTabsLeft,
            "scroll_tabs_right" => ScrollTabsRight,

            "navigate_back" => NavigateBack,
            "navigate_forward" => NavigateForward,

            "split_horizontal" => SplitHorizontal,
            "split_vertical" => SplitVertical,
            "close_split" => CloseSplit,
            "next_split" => NextSplit,
            "prev_split" => PrevSplit,
            "next_window" => NextWindow,
            "prev_window" => PrevWindow,
            "extract_tab_to_new_workspace" => ExtractTabToNewWorkspace,
            "next_pane" => NextPane,
            "prev_pane" => PrevPane,
            "increase_split_size" => IncreaseSplitSize,
            "decrease_split_size" => DecreaseSplitSize,
            "toggle_maximize_split" => ToggleMaximizeSplit,

            "prompt_confirm" => PromptConfirm,
            "prompt_cancel" => PromptCancel,
            "prompt_backspace" => PromptBackspace,
            "prompt_move_left" => PromptMoveLeft,
            "prompt_move_right" => PromptMoveRight,
            "prompt_move_start" => PromptMoveStart,
            "prompt_move_end" => PromptMoveEnd,
            "prompt_select_prev" => PromptSelectPrev,
            "prompt_select_next" => PromptSelectNext,
            "prompt_page_up" => PromptPageUp,
            "prompt_page_down" => PromptPageDown,
            "prompt_accept_suggestion" => PromptAcceptSuggestion,
            "prompt_delete_word_forward" => PromptDeleteWordForward,
            "prompt_delete_word_backward" => PromptDeleteWordBackward,
            "prompt_delete_to_line_end" => PromptDeleteToLineEnd,
            "prompt_copy" => PromptCopy,
            "prompt_cut" => PromptCut,
            "prompt_paste" => PromptPaste,
            "prompt_move_left_selecting" => PromptMoveLeftSelecting,
            "prompt_move_right_selecting" => PromptMoveRightSelecting,
            "prompt_move_home_selecting" => PromptMoveHomeSelecting,
            "prompt_move_end_selecting" => PromptMoveEndSelecting,
            "prompt_select_word_left" => PromptSelectWordLeft,
            "prompt_select_word_right" => PromptSelectWordRight,
            "prompt_select_all" => PromptSelectAll,
            "file_browser_toggle_hidden" => FileBrowserToggleHidden,
            "file_browser_toggle_detect_encoding" => FileBrowserToggleDetectEncoding,
            "prompt_move_word_left" => PromptMoveWordLeft,
            "prompt_move_word_right" => PromptMoveWordRight,
            "prompt_delete" => PromptDelete,

            "popup_select_next" => PopupSelectNext,
            "popup_select_prev" => PopupSelectPrev,
            "popup_page_up" => PopupPageUp,
            "popup_page_down" => PopupPageDown,
            "popup_confirm" => PopupConfirm,
            "popup_cancel" => PopupCancel,
            "popup_focus" => PopupFocus,

            "completion_accept" => CompletionAccept,
            "completion_dismiss" => CompletionDismiss,

            "toggle_file_explorer" => ToggleFileExplorer,
            "toggle_file_explorer_side" => ToggleFileExplorerSide,
            "toggle_menu_bar" => ToggleMenuBar,
            "toggle_tab_bar" => ToggleTabBar,
            "toggle_status_bar" => ToggleStatusBar,
            "toggle_prompt_line" => TogglePromptLine,
            "toggle_vertical_scrollbar" => ToggleVerticalScrollbar,
            "toggle_horizontal_scrollbar" => ToggleHorizontalScrollbar,
            "focus_file_explorer" => FocusFileExplorer,
            "focus_editor" => FocusEditor,
            "toggle_dock_focus" => ToggleDockFocus,
            "focus_next_sidebar_section" => FocusNextSidebarSection,
            "focus_prev_sidebar_section" => FocusPrevSidebarSection,
            "file_explorer_up" => FileExplorerUp,
            "file_explorer_down" => FileExplorerDown,
            "file_explorer_page_up" => FileExplorerPageUp,
            "file_explorer_page_down" => FileExplorerPageDown,
            "file_explorer_expand" => FileExplorerExpand,
            "file_explorer_collapse" => FileExplorerCollapse,
            "file_explorer_open" => FileExplorerOpen,
            "file_explorer_refresh" => FileExplorerRefresh,
            "file_explorer_new_file" => FileExplorerNewFile,
            "file_explorer_new_directory" => FileExplorerNewDirectory,
            "file_explorer_delete" => FileExplorerDelete,
            "file_explorer_rename" => FileExplorerRename,
            "file_explorer_toggle_hidden" => FileExplorerToggleHidden,
            "file_explorer_toggle_gitignored" => FileExplorerToggleGitignored,
            "file_explorer_search_clear" => FileExplorerSearchClear,
            "file_explorer_search_backspace" => FileExplorerSearchBackspace,
            "file_explorer_copy" => FileExplorerCopy,
            "file_explorer_cut" => FileExplorerCut,
            "file_explorer_paste" => FileExplorerPaste,
            "file_explorer_duplicate" => FileExplorerDuplicate,
            "file_explorer_copy_full_path" => FileExplorerCopyFullPath,
            "file_explorer_copy_relative_path" => FileExplorerCopyRelativePath,
            "file_explorer_extend_selection_up" => FileExplorerExtendSelectionUp,
            "file_explorer_extend_selection_down" => FileExplorerExtendSelectionDown,
            "file_explorer_toggle_select" => FileExplorerToggleSelect,
            "file_explorer_select_all" => FileExplorerSelectAll,

            "lsp_completion" => LspCompletion,
            "lsp_goto_definition" => LspGotoDefinition,
            "lsp_references" => LspReferences,
            "lsp_implementation" => LspImplementation,
            "lsp_rename" => LspRename,
            "lsp_hover" => LspHover,
            "lsp_signature_help" => LspSignatureHelp,
            "lsp_code_actions" => LspCodeActions,
            "lsp_restart" => LspRestart,
            "lsp_stop" => LspStop,
            "lsp_toggle_for_buffer" => LspToggleForBuffer,
            "toggle_inlay_hints" => ToggleInlayHints,
            "toggle_mouse_hover" => ToggleMouseHover,

            "toggle_line_numbers" => ToggleLineNumbers,
            "toggle_line_numbers_current_buffer" => ToggleLineNumbersCurrentBuffer,
            "toggle_line_wrap_current_buffer" => ToggleLineWrapCurrentBuffer,
            "toggle_virtual_space_current_buffer" => ToggleVirtualSpaceCurrentBuffer,
            "toggle_indentation_guide_current_buffer" => ToggleIndentationGuideCurrentBuffer,
            "toggle_fold_indicators_current_buffer" => ToggleFoldIndicatorsCurrentBuffer,
            "toggle_current_line_highlight_current_buffer" => ToggleCurrentLineHighlightCurrentBuffer,
            "toggle_occurrence_highlight_current_buffer" => ToggleOccurrenceHighlightCurrentBuffer,
            "trigger_wave_animation" => TriggerWaveAnimation,
            "toggle_scroll_sync" => ToggleScrollSync,
            "toggle_mouse_capture" => ToggleMouseCapture,
            "toggle_debug_highlights" => ToggleDebugHighlights,
            "set_background" => SetBackground,
            "set_background_blend" => SetBackgroundBlend,
            "inspect_theme_at_cursor" => InspectThemeAtCursor,
            "show_theme_info_at_pointer" => ShowThemeInfoAtPointer,
            "select_theme" => SelectTheme,
            "select_keybinding_map" => SelectKeybindingMap,
            "select_cursor_style" => SelectCursorStyle,
            "select_locale" => SelectLocale,

            "set_tab_size" => SetTabSize,
            "set_line_ending" => SetLineEnding,
            "set_encoding" => SetEncoding,
            "reload_with_encoding" => ReloadWithEncoding,
            "set_language" => SetLanguage,
            "toggle_indentation_style" => ToggleIndentationStyle,
            "toggle_tab_indicators" => ToggleTabIndicators,
            "toggle_whitespace_indicators" => ToggleWhitespaceIndicators,
            "reset_buffer_settings" => ResetBufferSettings,
            "add_ruler" => AddRuler,
            "remove_ruler" => RemoveRuler,

            "dump_config" => DumpConfig,
            "dump_ui_tree" => DumpUiTree,
            "redraw_screen" => RedrawScreen,

            "search" => Search,
            "find_in_selection" => FindInSelection,
            "find_next" => FindNext,
            "find_previous" => FindPrevious,
            "find_selection_next" => FindSelectionNext,
            "find_selection_previous" => FindSelectionPrevious,
            "clear_search" => ClearSearch,
            "replace" => Replace,
            "query_replace" => QueryReplace,

            "menu_activate" => MenuActivate,
            "menu_close" => MenuClose,
            "menu_left" => MenuLeft,
            "menu_right" => MenuRight,
            "menu_up" => MenuUp,
            "menu_down" => MenuDown,
            "menu_execute" => MenuExecute,

            "open_terminal" => OpenTerminal,
            "open_terminal_right" => OpenTerminalRight,
            "open_terminal_below" => OpenTerminalBelow,
            "close_terminal" => CloseTerminal,
            "restart_terminal" => RestartTerminal,
            "focus_terminal" => FocusTerminal,
            "terminal_escape" => TerminalEscape,
            "toggle_keyboard_capture" => ToggleKeyboardCapture,
            "terminal_paste" => TerminalPaste,
            "send_selection_to_terminal" => SendSelectionToTerminal,

            "shell_command" => ShellCommand,
            "shell_command_replace" => ShellCommandReplace,

            "to_upper_case" => ToUpperCase,
            "to_lower_case" => ToLowerCase,
            "toggle_case" => ToggleCase,
            "sort_lines" => SortLines,

            "calibrate_input" => CalibrateInput,
            "event_debug" => EventDebug,
            "suspend_process" => SuspendProcess,
            "load_plugin_from_buffer" => LoadPluginFromBuffer,
            "init_reload" => InitReload,
            "init_edit" => InitEdit,
            "init_check" => InitCheck,
            "open_keybinding_editor" => OpenKeybindingEditor,

            "composite_next_hunk" => CompositeNextHunk,
            "composite_prev_hunk" => CompositePrevHunk,

            "workspace_trust_trust" => WorkspaceTrustTrust,
            "workspace_trust_restrict" => WorkspaceTrustRestrict,
            "workspace_trust_block" => WorkspaceTrustBlock,
            "workspace_trust_prompt" => WorkspaceTrustPrompt,

            "noop" => None,

            "open_settings" => OpenSettings,
            "close_settings" => CloseSettings,
            "settings_save" => SettingsSave,
            "settings_reset" => SettingsReset,
            "settings_toggle_focus" => SettingsToggleFocus,
            "settings_activate" => SettingsActivate,
            "settings_search" => SettingsSearch,
            "settings_help" => SettingsHelp,
            "settings_increment" => SettingsIncrement,
            "settings_decrement" => SettingsDecrement,
            "settings_inherit" => SettingsInherit,
        }
        alias {
            "toggle_compose_mode" => TogglePageView,
            "set_compose_width" => SetPageWidth,
            // Common synonym users reach for when trying to disable a
            // default binding (issue #2030). Without this alias,
            // `Action::from_str` returns `None` for `"none"` and the
            // user's override silently fails to load.
            "none" => None,
        }
        with_char {
            "insert_char" => InsertChar,
            "set_bookmark" => SetBookmark,
            "jump_to_bookmark" => JumpToBookmark,
            "clear_bookmark" => ClearBookmark,
            "play_macro" => PlayMacro,
            "toggle_macro_recording" => ToggleMacroRecording,
            "show_macro" => ShowMacro,
        }
        custom {
            "copy_with_theme" => CopyWithTheme ["theme"] : {
                // Empty theme = open theme picker prompt
                let theme = args.get("theme").and_then(|v| v.as_str()).unwrap_or("");
                Self::CopyWithTheme(theme.to_string())
            },
            "menu_open" => MenuOpen ["name"] : {
                let name = args.get("name")?.as_str()?;
                Self::MenuOpen(name.to_string())
            },
            "switch_keybinding_map" => SwitchKeybindingMap ["map"] : {
                let map_name = args.get("map")?.as_str()?;
                Self::SwitchKeybindingMap(map_name.to_string())
            },
            "prompt_confirm_with_text" => PromptConfirmWithText ["text"] : {
                let text = args.get("text")?.as_str()?;
                Self::PromptConfirmWithText(text.to_string())
            },
            "plugin_next_key" => PluginNextKey ["key"] : {
                let key = args.get("key")?.as_str()?;
                Self::PluginNextKey(key.to_string())
            },
        }
    }

    /// For action names whose string form takes a string-typed arg, return the
    /// arg-map key that carries the variant value (e.g. `menu_open` → `"name"`).
    /// Returns `None` for actions with no enumerable string variant.
    ///
    /// Drives the keybinding editor's qualified-name syntax
    /// (`menu_open:File` ↔ `{action: "menu_open", args: {name: "File"}}`).
    pub fn variant_arg_key(bare_action: &str) -> Option<&'static str> {
        match bare_action {
            "menu_open" => Some("name"),
            "switch_keybinding_map" => Some("map"),
            _ => None,
        }
    }

    /// Collapse an `(action, args)` pair into a qualified action string.
    /// Parameterised actions with a string variant become `bare:value`
    /// (e.g. `menu_open:File`); everything else is returned unchanged.
    pub fn qualify_action(bare_action: &str, args: &HashMap<String, serde_json::Value>) -> String {
        if let Some(key) = Self::variant_arg_key(bare_action) {
            if let Some(v) = args.get(key).and_then(|v| v.as_str()) {
                return format!("{}:{}", bare_action, v);
            }
        }
        bare_action.to_string()
    }

    /// Qualified string for this Action value — the inverse of
    /// [`Self::unqualify_action`]. Used when we already hold an `Action`
    /// enum (e.g. from a plugin mode's default bindings) and want the same
    /// qualified form the editor uses elsewhere.
    pub fn to_qualified_action_str(&self) -> String {
        match self {
            Self::MenuOpen(name) => format!("menu_open:{}", name),
            Self::SwitchKeybindingMap(map) => format!("switch_keybinding_map:{}", map),
            other => other.to_action_str(),
        }
    }

    /// Render this action as an [`ActionSpec`] — its canonical name plus the
    /// payload args needed to reconstruct it via [`Self::from_str`]. This is
    /// the inverse of `from_str`/`with_char`/`custom`, and the keystone of the
    /// macro<->code bridge: a recorded `Vec<Action>` maps through here into the
    /// exact `ActionSpec[]` shape `editor.executeActions` consumes, so a macro
    /// and its replay script are one representation.
    ///
    /// `count` is always 1 — recorded macros carry one Action per step; the
    /// repeat-count sugar is a hand-authoring convenience, not something we
    /// emit. Payload variants populate `args` with the same keys `from_str`
    /// reads (`char`, `text`, `theme`, `name`, `map`); everything else gets an
    /// empty map.
    pub fn to_action_spec(&self) -> fresh_core::api::ActionSpec {
        use serde_json::Value;
        let mut args: HashMap<String, Value> = HashMap::new();
        match self {
            // `with_char` family — all carry a single `char` arg.
            Self::InsertChar(c)
            | Self::SetBookmark(c)
            | Self::JumpToBookmark(c)
            | Self::ClearBookmark(c)
            | Self::PlayMacro(c)
            | Self::ToggleMacroRecording(c)
            | Self::ShowMacro(c) => {
                args.insert("char".to_string(), Value::String(c.to_string()));
            }
            // `custom` family — each carries a distinct string-keyed arg.
            Self::CopyWithTheme(theme) => {
                args.insert("theme".to_string(), Value::String(theme.clone()));
            }
            Self::MenuOpen(name) => {
                args.insert("name".to_string(), Value::String(name.clone()));
            }
            Self::SwitchKeybindingMap(map) => {
                args.insert("map".to_string(), Value::String(map.clone()));
            }
            Self::PromptConfirmWithText(text) => {
                args.insert("text".to_string(), Value::String(text.clone()));
            }
            Self::PluginNextKey(key) => {
                args.insert("key".to_string(), Value::String(key.clone()));
            }
            // No-arg actions (motions, edits, commands): empty args.
            _ => {}
        }
        fresh_core::api::ActionSpec {
            action: self.to_action_str(),
            count: 1,
            args,
        }
    }

    /// Inverse of [`qualify_action`]: split a qualified action string into the
    /// bare action name and the args map it implies. For unqualified strings
    /// (or suffix syntax used on an action with no variant arg) returns the
    /// input unchanged with empty args.
    pub fn unqualify_action(qualified: &str) -> (String, HashMap<String, serde_json::Value>) {
        if let Some((bare, suffix)) = qualified.split_once(':') {
            if let Some(arg_key) = Self::variant_arg_key(bare) {
                let mut args = HashMap::new();
                args.insert(
                    arg_key.to_string(),
                    serde_json::Value::String(suffix.to_string()),
                );
                return (bare.to_string(), args);
            }
        }
        (qualified.to_string(), HashMap::new())
    }

    /// Check if this action is a movement or editing action that should be
    /// ignored in virtual buffers with hidden cursors.
    pub fn is_movement_or_editing(&self) -> bool {
        matches!(
            self,
            // Movement actions
            Action::MoveLeft
                | Action::MoveRight
                | Action::MoveUp
                | Action::MoveDown
                | Action::ViMoveUp
                | Action::ViMoveDown
                | Action::MoveWordLeft
                | Action::MoveWordRight
                | Action::MoveWordEnd
                | Action::ViMoveWordEnd
                | Action::MoveLeftInLine
                | Action::MoveRightInLine
                | Action::MoveLineStart
                | Action::MoveToIndentation
                | Action::MoveLineEnd
                | Action::MovePageUp
                | Action::MovePageDown
                | Action::MoveDocumentStart
                | Action::MoveDocumentEnd
                | Action::MoveToParagraphUp
                | Action::MoveToParagraphDown
                // Selection actions
                | Action::SelectLeft
                | Action::SelectRight
                | Action::SelectUp
                | Action::SelectDown
                | Action::SelectToParagraphUp
                | Action::SelectToParagraphDown
                | Action::SelectWordLeft
                | Action::SelectWordRight
                | Action::SelectWordEnd
                | Action::ViSelectWordEnd
                | Action::SelectLineStart
                | Action::SelectSmartHome
                | Action::SelectLineEnd
                | Action::SelectDocumentStart
                | Action::SelectDocumentEnd
                | Action::SelectPageUp
                | Action::SelectPageDown
                | Action::SelectAll
                | Action::SelectWord
                | Action::SelectLine
                | Action::ExpandSelection
                | Action::ExpandLineSelection
                // Block selection
                | Action::BlockSelectLeft
                | Action::BlockSelectRight
                | Action::BlockSelectUp
                | Action::BlockSelectDown
                // Editing actions
                | Action::InsertChar(_)
                | Action::InsertNewline
                | Action::InsertTab
                | Action::DeleteBackward
                | Action::DeleteForward
                | Action::DeleteWordBackward
                | Action::DeleteWordForward
                | Action::DeleteLine
                | Action::DeleteToLineEnd
                | Action::DeleteToLineStart
                | Action::TransposeChars
                | Action::OpenLine
                | Action::InsertLineBelow
                | Action::DuplicateLine
                | Action::DuplicateLineAbove
                | Action::MoveLineUp
                | Action::MoveLineDown
                // Clipboard editing (but not Copy)
                | Action::Cut
                | Action::Paste
                // Undo/Redo
                | Action::Undo
                | Action::Redo
        )
    }

    /// Check if this action modifies buffer content (for block selection conversion).
    /// Block selections should be converted to multi-cursor before these actions.
    pub fn is_editing(&self) -> bool {
        matches!(
            self,
            Action::InsertChar(_)
                | Action::InsertNewline
                | Action::InsertTab
                | Action::DeleteBackward
                | Action::DeleteForward
                | Action::DeleteWordBackward
                | Action::DeleteWordForward
                | Action::DeleteLine
                | Action::DeleteToLineEnd
                | Action::DeleteToLineStart
                | Action::DeleteViWordEnd
                | Action::TransposeChars
                | Action::OpenLine
                | Action::InsertLineBelow
                | Action::DuplicateLine
                | Action::DuplicateLineAbove
                | Action::MoveLineUp
                | Action::MoveLineDown
                | Action::Cut
                | Action::Paste
        )
    }
}

/// Result of chord resolution
#[derive(Debug, Clone, PartialEq)]
pub enum ChordResolution {
    /// Complete match: execute the action
    Complete(Action),
    /// Partial match: continue waiting for more keys in the sequence
    Partial,
    /// No match: the sequence doesn't match any binding
    NoMatch,
}

/// Multi-key chords, per context: the key sequence and what it runs.
type ChordBindings = HashMap<KeyContext, HashMap<Vec<(KeyCode, KeyModifiers)>, Action>>;

/// Resolves key events to actions based on configuration
#[derive(Clone)]
pub struct KeybindingResolver {
    /// Map from context to key bindings (single key bindings)
    /// Context-specific bindings have priority over normal bindings
    bindings: HashMap<KeyContext, HashMap<(KeyCode, KeyModifiers), Action>>,

    /// Default bindings for each context (single key bindings)
    default_bindings: HashMap<KeyContext, HashMap<(KeyCode, KeyModifiers), Action>>,

    /// Plugin default bindings (third tier, after custom and keymap defaults)
    /// Used for mode bindings registered by plugins via defineMode()
    plugin_defaults: HashMap<KeyContext, HashMap<(KeyCode, KeyModifiers), Action>>,

    /// Chord bindings (multi-key sequences)
    /// Maps context -> sequence -> action
    chord_bindings: ChordBindings,

    /// Default chord bindings for each context
    default_chord_bindings: ChordBindings,

    /// Plugin default chord bindings (for mode chord bindings from defineMode)
    plugin_chord_defaults: ChordBindings,

    /// Entries of `default_bindings` that were not written by the keymap
    /// itself but synthesized by [`terminal_key_equivalents`] (e.g. the
    /// `Ctrl+7` alias a `Ctrl+/` binding registers). An explicit binding
    /// outranks such an alias no matter which order they load in, so a
    /// child keymap that rebinds `Ctrl+/` also takes over `Ctrl+7`
    /// instead of leaving the parent's action stranded on the alias.
    default_binding_aliases: std::collections::HashSet<(KeyContext, (KeyCode, KeyModifiers))>,
    /// Built-in single-key bindings the user removed with an `unbind`
    /// entry, by context. They are dropped from `default_bindings` at load
    /// and refused when a plugin registers the same key for the same mode,
    /// so a removal outlives plugin (re)registration and config reloads.
    removed_bindings: std::collections::HashSet<(KeyContext, (KeyCode, KeyModifiers))>,
    /// Chord counterpart of `removed_bindings`.
    removed_chords: std::collections::HashSet<(KeyContext, Vec<(KeyCode, KeyModifiers)>)>,

    /// Plugin modes that want unbound keys to fall through to Normal
    /// bindings (motion, selection, copy). Populated by `defineMode` when
    /// `inheritNormalBindings: true`.
    inheriting_modes: std::collections::HashSet<String>,

    /// Per plugin mode, the keys `defineMode` declared as **dialog-wide
    /// shortcuts** (a binding's third element, `"shortcut"`). A panel's
    /// focused control handles a key before the panel's mode does; these few
    /// are the exception, resolved on the panel's capture leg ahead of any
    /// control (`view::shell::panel::Keymap`). Ctrl+Enter "submit from
    /// anywhere" is the model case.
    mode_shortcuts: HashMap<String, std::collections::HashSet<(KeyCode, KeyModifiers)>>,

    /// Per plugin mode, bindings `defineMode` scoped to named controls (a
    /// binding's third element `"on:a,b"`): the binding applies only while
    /// one of those widgets holds the panel's focus, and every other control
    /// leaves the key to the panel's defaults as if it were unbound.
    mode_binding_scopes: HashMap<String, HashMap<(KeyCode, KeyModifiers), Vec<String>>>,

    /// Mouse chords the user bound, by context, and the keymap's own.
    ///
    /// **A mouse binding is an ordinary keymap entry.** Its button is spelled
    /// in the entry's own `key` field — `"LeftClick"`, `"RightClick"`,
    /// `"MiddleClick"` — so it takes the same `modifiers`, `when`, `action`
    /// and `args` as any other binding, and `"action": "unbind"` frees it the
    /// same way. These live in their own tables only because a `KeyCode`
    /// cannot spell a button; everything else about them is the same, which
    /// is what #3932 asked for — the theme inspector's Ctrl+Right-Click was
    /// a listener hardcoded in the view, answerable to no keymap.
    mouse_bindings: HashMap<KeyContext, HashMap<(MouseButton, KeyModifiers), Action>>,
    /// The active keymap's mouse chords, under the user's.
    default_mouse_bindings: HashMap<KeyContext, HashMap<(MouseButton, KeyModifiers), Action>>,
    /// Mouse counterpart of `removed_bindings`.
    removed_mouse_bindings: std::collections::HashSet<(KeyContext, (MouseButton, KeyModifiers))>,

    /// Mirror of `editor.menu_bar_mnemonics`. When false, the menu-bar
    /// mnemonic bindings (`Alt+letter → menu_open`) are suppressed at
    /// *resolution* time — they neither fire nor consume the key — so
    /// whatever they were shadowing becomes reachable. Gating here rather
    /// than at dispatch is what makes the option's documented promise
    /// ("frees up Alt+letter keybindings for other actions") true.
    menu_mnemonics_enabled: bool,
}

/// One source layer of bindings, in decreasing precedence: the user's
/// custom overrides, the active built-in keymap, plugin `defineMode`
/// defaults. Used by [`KeybindingResolver::probe_order`] to spell out the
/// resolution order once, shared by single-key and chord resolution.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BindingSource {
    Custom,
    Default,
    Plugin,
}

impl BindingSource {
    fn label(self) -> &'static str {
        match self {
            Self::Custom => "custom",
            Self::Default => "default",
            Self::Plugin => "plugin default",
        }
    }
}

/// Log that a configured keybinding entry was dropped because its key name did
/// not parse, so a rejected binding leaves a trace in the log instead of dying
/// The keypad and media families stay here, where the input-parser crate is
/// available.
pub use fresh_editor_core::keys::{Key, KeyName, KeySeq, NAMED_KEYS, PUNCTUATION_KEYS};

fn terminal_key_names(lower: &str) -> Option<KeyCode> {
    fresh_input_parser::keypad::code_for_keysym(lower)
        .or_else(|| fresh_input_parser::media_modifier::code_for_keysym(lower))
}

/// Resolve an already-lowercased key name against every table.
pub fn key_name_to_code(lower: &str) -> Option<KeyCode> {
    fresh_editor_core::keys::name_to_code(lower, Some(terminal_key_names))
}

/// The entry point for any key written as a string.
pub fn parse_key_seq(s: &str) -> Option<KeySeq> {
    KeySeq::parse(s, Some(terminal_key_names))
}

pub fn parse_key_press(s: &str) -> Option<Key> {
    parse_key_seq(s)?.single()
}

/// silently (issue #1128: `"key": "asterisk"` was ignored with no feedback
/// anywhere).
fn warn_invalid_key(key: &str, action: &str) {
    tracing::warn!(
        "Invalid keybinding in config: unknown key \"{key}\" for action \"{action}\" (binding ignored)"
    );
}

impl KeybindingResolver {
    /// Create a new resolver from configuration
    pub fn new(config: &Config) -> Self {
        let mut resolver = Self {
            bindings: HashMap::new(),
            default_bindings: HashMap::new(),
            plugin_defaults: HashMap::new(),
            chord_bindings: HashMap::new(),
            default_chord_bindings: HashMap::new(),
            plugin_chord_defaults: HashMap::new(),
            default_binding_aliases: std::collections::HashSet::new(),
            removed_bindings: std::collections::HashSet::new(),
            removed_chords: std::collections::HashSet::new(),
            inheriting_modes: std::collections::HashSet::new(),
            mode_shortcuts: HashMap::new(),
            mode_binding_scopes: HashMap::new(),
            mouse_bindings: HashMap::new(),
            default_mouse_bindings: HashMap::new(),
            removed_mouse_bindings: std::collections::HashSet::new(),
            menu_mnemonics_enabled: config.editor.menu_bar_mnemonics,
        };

        // Load bindings from the active keymap (with inheritance resolution) into default_bindings
        let map_bindings = config.resolve_keymap(&config.active_keybinding_map);
        resolver.load_default_bindings_from_vec(&map_bindings);

        // Then, load custom keybindings (these override the default map bindings)
        resolver.load_bindings_from_vec(&config.keybindings);

        resolver
    }

    /// Reload all configuration-derived bindings from `config` while
    /// preserving plugin-contributed runtime state.
    ///
    /// The keymap bindings (`default_bindings` / `default_chord_bindings`) and
    /// the user's custom overrides (`bindings` / `chord_bindings`) are rebuilt
    /// from scratch exactly as [`KeybindingResolver::new`] does. Plugin state —
    /// mode bindings registered at runtime via `defineMode` (`plugin_defaults`,
    /// `plugin_chord_defaults`) and the set of modes inheriting Normal bindings
    /// (`inheriting_modes`) — is not represented in `config`, so it is carried
    /// over untouched.
    ///
    /// Use this instead of replacing the resolver with a fresh
    /// [`KeybindingResolver::new`] whenever a config change forces a rebuild
    /// (switching the active keybinding map, saving settings, editing
    /// keybindings). Otherwise every plugin-contributed binding is dropped until
    /// the next restart (issue #2307).
    pub fn reload_from_config(&mut self, config: &Config) {
        let mut rebuilt = Self::new(config);
        // Carry over runtime plugin state, which lives only in the resolver.
        rebuilt.plugin_defaults = std::mem::take(&mut self.plugin_defaults);
        rebuilt.plugin_chord_defaults = std::mem::take(&mut self.plugin_chord_defaults);
        rebuilt.inheriting_modes = std::mem::take(&mut self.inheriting_modes);
        rebuilt.mode_shortcuts = std::mem::take(&mut self.mode_shortcuts);
        rebuilt.mode_binding_scopes = std::mem::take(&mut self.mode_binding_scopes);
        // The carried-over plugin bindings were filtered against the *old*
        // config's removals; apply the new one's `unbind` entries to them.
        rebuilt.prune_removed_plugin_bindings();
        *self = rebuilt;
    }

    /// Load default bindings from a vector of keybinding definitions (into default_bindings/default_chord_bindings)
    fn load_default_bindings_from_vec(&mut self, bindings: &[crate::config::Keybinding]) {
        for binding in bindings {
            // Determine context from "when" clause
            let context = if let Some(ref when) = binding.when {
                KeyContext::from_when_clause(when).unwrap_or(KeyContext::Normal)
            } else {
                KeyContext::Normal
            };

            if let Some(action) = Action::from_str(&binding.action, &binding.args) {
                // A mouse chord is spelled in `key` like any other; it just
                // cannot be a `KeyCode`, so it lands in its own table.
                if let Some(button) = Self::parse_mouse_key(&binding.key) {
                    self.default_mouse_bindings
                        .entry(context)
                        .or_default()
                        .insert((button, Self::parse_modifiers(&binding.modifiers)), action);
                    continue;
                }
                let Some(sequence) = Self::binding_sequence(binding) else {
                    continue;
                };
                match sequence.as_slice() {
                    [(key_code, modifiers)] => self.insert_binding_with_equivalents(
                        context,
                        *key_code,
                        *modifiers,
                        action,
                        Self::binding_key_name(binding),
                    ),
                    _ => {
                        self.default_chord_bindings
                            .entry(context)
                            .or_default()
                            .insert(sequence, action);
                    }
                }
            }
        }
    }

    /// Insert a binding and automatically add terminal key equivalents.
    /// Logs a warning if an equivalent key is already bound to a different action.
    fn insert_binding_with_equivalents(
        &mut self,
        context: KeyContext,
        key_code: KeyCode,
        modifiers: KeyModifiers,
        action: Action,
        key_name: &str,
    ) {
        // Insert the primary binding. It is explicit, so it also reclaims
        // the slot from any alias a previously loaded binding synthesized
        // for it (a parent keymap's `Ctrl+/` registers `Ctrl+7`; a child
        // rebinding `Ctrl+/` must take `Ctrl+7` with it).
        self.default_bindings
            .entry(context.clone())
            .or_default()
            .insert((key_code, modifiers), action.clone());
        self.default_binding_aliases
            .remove(&(context.clone(), (key_code, modifiers)));

        // Get terminal key equivalents and add them as aliases
        let equivalents = terminal_key_equivalents(key_code, modifiers);
        for (equiv_key, equiv_mods) in equivalents {
            let slot = (context.clone(), (equiv_key, equiv_mods));
            // An *explicit* binding for the equivalent chord wins; another
            // alias does not, so the newer binding's alias replaces it.
            let existing_explicit = self
                .default_bindings
                .get(&context)
                .and_then(|m| m.get(&(equiv_key, equiv_mods)))
                .filter(|_| !self.default_binding_aliases.contains(&slot))
                .cloned();
            if let Some(existing_action) = existing_explicit {
                // Only warn if bound to a DIFFERENT action
                if existing_action != action {
                    let equiv_name = format!("{:?}", equiv_key);
                    tracing::warn!(
                        "Terminal key equivalent conflict in {:?} context: {} (equivalent of {}) \
                         is bound to {:?}, but {} is bound to {:?}. \
                         The explicit binding takes precedence.",
                        context,
                        equiv_name,
                        key_name,
                        existing_action,
                        key_name,
                        action
                    );
                }
                // Don't override explicit bindings with auto-generated equivalents
            } else {
                // Add (or refresh) the equivalent binding
                self.default_bindings
                    .entry(context.clone())
                    .or_default()
                    .insert((equiv_key, equiv_mods), action.clone());
                self.default_binding_aliases.insert(slot);
            }
        }
    }

    /// Load custom bindings from a vector of keybinding definitions (into bindings/chord_bindings)
    fn load_bindings_from_vec(&mut self, bindings: &[crate::config::Keybinding]) {
        for binding in bindings {
            // Determine context from "when" clause
            let context = if let Some(ref when) = binding.when {
                KeyContext::from_when_clause(when).unwrap_or(KeyContext::Normal)
            } else {
                KeyContext::Normal
            };

            // An `unbind` entry removes a built-in binding; it binds nothing.
            if binding.is_unbind() {
                self.unbind(context, binding);
                continue;
            }

            if let Some(action) = Action::from_str(&binding.action, &binding.args) {
                if let Some(button) = Self::parse_mouse_key(&binding.key) {
                    self.mouse_bindings
                        .entry(context)
                        .or_default()
                        .insert((button, Self::parse_modifiers(&binding.modifiers)), action);
                    continue;
                }
                let Some(sequence) = Self::binding_sequence(binding) else {
                    continue;
                };
                match sequence.as_slice() {
                    [(key_code, modifiers)] => {
                        self.bindings
                            .entry(context)
                            .or_default()
                            .insert((*key_code, *modifiers), action);
                    }
                    _ => {
                        self.chord_bindings
                            .entry(context)
                            .or_default()
                            .insert(sequence, action);
                    }
                }
            }
        }
    }

    /// Parse a chord binding's `keys` into a key sequence; `None` (after a
    /// warning) if any key is invalid, or if the sequence is empty.
    fn parse_chord_sequence(
        binding: &crate::config::Keybinding,
    ) -> Option<Vec<(KeyCode, KeyModifiers)>> {
        let mut sequence = Vec::with_capacity(binding.keys.len());
        for key_press in &binding.keys {
            let Some(key_code) = Self::parse_key(&key_press.key) else {
                warn_invalid_key(&key_press.key, &binding.action);
                return None;
            };
            sequence.push((key_code, Self::parse_modifiers(&key_press.modifiers)));
        }
        (!sequence.is_empty()).then_some(sequence)
    }

    /// From `keys`, `chord`, or `key` + `modifiers`, in that order, so the
    /// split fields win. The compact form is parsed rather than rewritten into
    /// them: they cannot spell keypad and media names, or Meta and Hyper.
    fn binding_sequence(
        binding: &crate::config::Keybinding,
    ) -> Option<Vec<(KeyCode, KeyModifiers)>> {
        if !binding.keys.is_empty() {
            return Self::parse_chord_sequence(binding);
        }
        if binding.key.is_empty() && !binding.chord.is_empty() {
            let Some(seq) = parse_key_seq(&binding.chord) else {
                warn_invalid_key(&binding.chord, &binding.action);
                return None;
            };
            return Some(seq.keys().iter().map(|k| (k.code(), k.mods())).collect());
        }
        let Some(code) = Self::parse_key(&binding.key) else {
            warn_invalid_key(&binding.key, &binding.action);
            return None;
        };
        Some(vec![(code, Self::parse_modifiers(&binding.modifiers))])
    }

    /// The mouse button a keymap `key` names, if it names one.
    ///
    /// Accepts the `…Click` spelling the default keymap uses and the
    /// `Mouse…` one, because both read naturally in a config file.
    pub fn parse_mouse_key(name: &str) -> Option<MouseButton> {
        match name.to_ascii_lowercase().as_str() {
            "leftclick" | "mouseleft" => Some(MouseButton::Left),
            "rightclick" | "mouseright" => Some(MouseButton::Right),
            "middleclick" | "mousemiddle" => Some(MouseButton::Middle),
            _ => None,
        }
    }

    /// Resolve a mouse press to the action bound to it, if any.
    ///
    /// Same precedence as a key: the user's bindings before the keymap's, and
    /// the focused context before `global`. A chord the user removed with
    /// `"action": "unbind"` resolves to nothing, which is how a plugin that
    /// wants the raw click takes the chord back.
    pub fn resolve_mouse(
        &self,
        button: MouseButton,
        modifiers: KeyModifiers,
        context: KeyContext,
    ) -> Option<Action> {
        let chord = (button, modifiers);
        for ctx in [context, KeyContext::Global] {
            if self.removed_mouse_bindings.contains(&(ctx.clone(), chord)) {
                return None;
            }
            for table in [&self.mouse_bindings, &self.default_mouse_bindings] {
                if let Some(action) = table.get(&ctx).and_then(|m| m.get(&chord)) {
                    return Some(action.clone());
                }
            }
        }
        None
    }

    /// Every mouse chord that resolves to something in `context`.
    ///
    /// **The view asks this to know which presses to claim.** It cannot
    /// resolve an action itself — the binding tables are the input layer's —
    /// but it has to decide during dispatch whether a press is spoken for,
    /// so the frame is told the chords and nothing more
    /// (`view::shell::frame::Frame::mouse_chords`).
    pub fn bound_mouse_chords(&self, context: KeyContext) -> Vec<(MouseButton, KeyModifiers)> {
        let mut out: Vec<(MouseButton, KeyModifiers)> = Vec::new();
        for ctx in [context, KeyContext::Global] {
            for table in [&self.mouse_bindings, &self.default_mouse_bindings] {
                let Some(map) = table.get(&ctx) else { continue };
                for chord in map.keys() {
                    if self.removed_mouse_bindings.contains(&(ctx.clone(), *chord))
                        || out.contains(chord)
                    {
                        continue;
                    }
                    out.push(*chord);
                }
            }
        }
        out
    }

    fn binding_key_name(binding: &crate::config::Keybinding) -> &str {
        match binding.key.is_empty() {
            false => &binding.key,
            true => &binding.chord,
        }
    }

    /// Apply an `unbind` entry: take the built-in binding for its key (or
    /// chord) in `context` out of scope. Nothing is bound in its place, so
    /// the key falls through to whatever else binds it — a broader context,
    /// the parent keymap, or nothing at all — which is what deleting a row
    /// means, as opposed to a `noop` override that leaves the key dead.
    /// The removal is remembered so a plugin registering the same key for
    /// the same mode later (or again, after a reload) stays removed.
    fn unbind(&mut self, context: KeyContext, binding: &crate::config::Keybinding) {
        // A mouse chord is removed the same way a key is: the entry names the
        // button in `key`, and the removal outlives config reloads so a
        // plugin that wants the raw click keeps it (#3932).
        if let Some(button) = Self::parse_mouse_key(&binding.key) {
            let chord = (button, Self::parse_modifiers(&binding.modifiers));
            if let Some(map) = self.default_mouse_bindings.get_mut(&context) {
                map.remove(&chord);
            }
            if let Some(map) = self.mouse_bindings.get_mut(&context) {
                map.remove(&chord);
            }
            self.removed_mouse_bindings.insert((context, chord));
            return;
        }
        let Some(sequence) = Self::binding_sequence(binding) else {
            return;
        };
        let key = match sequence.as_slice() {
            [one] => *one,
            _ => {
                if let Some(chords) = self.default_chord_bindings.get_mut(&context) {
                    chords.remove(&sequence);
                }
                if let Some(chords) = self.plugin_chord_defaults.get_mut(&context) {
                    chords.remove(&sequence);
                }
                self.removed_chords.insert((context, sequence));
                return;
            }
        };
        if let Some(map) = self.default_bindings.get_mut(&context) {
            map.remove(&key);
            // A keymap binding brings its terminal equivalents along
            // (`Ctrl+/` registers `Ctrl+7`), so removing it takes those
            // aliases with it. An equivalent the keymap bound explicitly is
            // its own binding and stays.
            for equiv in terminal_key_equivalents(key.0, key.1) {
                if self
                    .default_binding_aliases
                    .remove(&(context.clone(), equiv))
                {
                    map.remove(&equiv);
                }
            }
        }
        if let Some(map) = self.plugin_defaults.get_mut(&context) {
            map.remove(&key);
        }
        self.removed_bindings.insert((context, key));
    }

    /// Drop every plugin-registered binding the config's `unbind` entries
    /// remove. Registration already refuses them; this covers bindings
    /// registered before the removal existed — a reload after the user
    /// deleted a plugin binding in the keybinding editor.
    fn prune_removed_plugin_bindings(&mut self) {
        for (context, key) in &self.removed_bindings {
            if let Some(map) = self.plugin_defaults.get_mut(context) {
                map.remove(key);
            }
        }
        for (context, sequence) in &self.removed_chords {
            if let Some(map) = self.plugin_chord_defaults.get_mut(context) {
                map.remove(sequence);
            }
        }
    }

    /// Load a plugin default binding (for mode bindings registered via defineMode)
    pub fn load_plugin_default(
        &mut self,
        context: KeyContext,
        key_code: KeyCode,
        modifiers: KeyModifiers,
        action: Action,
    ) {
        if self
            .removed_bindings
            .contains(&(context.clone(), (key_code, modifiers)))
        {
            return;
        }
        self.plugin_defaults
            .entry(context)
            .or_default()
            .insert((key_code, modifiers), action);
    }

    /// Load a plugin default chord binding (for mode chord bindings from defineMode)
    pub fn load_plugin_chord_default(
        &mut self,
        context: KeyContext,
        sequence: Vec<(KeyCode, KeyModifiers)>,
        action: Action,
    ) {
        if self
            .removed_chords
            .contains(&(context.clone(), sequence.clone()))
        {
            return;
        }
        self.plugin_chord_defaults
            .entry(context)
            .or_default()
            .insert(sequence, action);
    }

    /// A plugin mode's keys (`defineMode`), in place of any it had: each
    /// binding's key (a key, or a chord's keys with spaces between) runs its
    /// command — the editor's action of that name, else the plugin's own
    /// (`Action::PluginAction`). `shortcuts` are the keys a panel's keymap
    /// takes ahead of its focused control, and `scoped` the keys bound only
    /// while one of the named controls has a panel's focus. A key that does
    /// not parse is left out. The editor's `defineMode` and the workspace
    /// server's widget host both load a mode with this.
    pub fn define_plugin_mode(
        &mut self,
        name: &str,
        bindings: &[(String, String)],
        shortcuts: &[String],
        scoped: &[(String, Vec<String>)],
        inherit_normal_bindings: bool,
    ) {
        self.clear_plugin_defaults_for_mode(name);
        self.set_mode_inherits_normal_bindings(name, inherit_normal_bindings);
        let context = KeyContext::Mode(name.to_string());
        for (key_str, command) in bindings {
            let Some(seq) = parse_key_seq(key_str) else {
                tracing::warn!("Failed to parse key binding: {}", key_str);
                continue;
            };
            let action = Action::from_str(command, &HashMap::new())
                .unwrap_or_else(|| Action::PluginAction(command.clone()));
            match seq.single() {
                Some(key) => {
                    if shortcuts.contains(key_str) {
                        self.set_mode_shortcut(name, key.code(), key.mods());
                    }
                    if let Some((_, widgets)) = scoped.iter().find(|(k, _)| k == key_str) {
                        self.set_mode_binding_scope(name, key.code(), key.mods(), widgets.clone());
                    }
                    self.load_plugin_default(context.clone(), key.code(), key.mods(), action)
                }
                None => {
                    tracing::debug!("Adding chord binding: {} -> {}", seq, command);
                    let sequence = seq.keys().iter().map(|k| (k.code(), k.mods())).collect();
                    self.load_plugin_chord_default(context.clone(), sequence, action)
                }
            }
        }
    }

    /// Clear all plugin default bindings (single-key and chord) for a specific mode
    pub fn clear_plugin_defaults_for_mode(&mut self, mode_name: &str) {
        let context = KeyContext::Mode(mode_name.to_string());
        self.plugin_defaults.remove(&context);
        self.plugin_chord_defaults.remove(&context);
        self.inheriting_modes.remove(mode_name);
        self.mode_shortcuts.remove(mode_name);
        self.mode_binding_scopes.remove(mode_name);
    }

    /// Scope a binding of plugin mode `mode_name` to the controls named
    /// `widgets`. See [`Self::mode_binding_scope`].
    pub fn set_mode_binding_scope(
        &mut self,
        mode_name: &str,
        key_code: KeyCode,
        modifiers: KeyModifiers,
        widgets: Vec<String>,
    ) {
        self.mode_binding_scopes
            .entry(mode_name.to_string())
            .or_default()
            .insert(normalize_key(key_code, modifiers), widgets);
    }

    /// The controls a binding of `mode_name` is scoped to, when it is: the
    /// binding applies only while one of them holds the panel's focus.
    pub fn mode_binding_scope(&self, mode_name: &str, event: &KeyEvent) -> Option<&[String]> {
        self.mode_binding_scopes
            .get(mode_name)
            .and_then(|m| m.get(&normalize_key(event.code, event.modifiers)))
            .map(Vec::as_slice)
    }

    /// Declare `(key_code, modifiers)` a dialog-wide shortcut of plugin mode
    /// `mode_name`: it runs ahead of the focused control. See
    /// [`Self::is_mode_shortcut`].
    pub fn set_mode_shortcut(
        &mut self,
        mode_name: &str,
        key_code: KeyCode,
        modifiers: KeyModifiers,
    ) {
        self.mode_shortcuts
            .entry(mode_name.to_string())
            .or_default()
            .insert(normalize_key(key_code, modifiers));
    }

    /// Whether `mode_name` declared this key a dialog-wide shortcut — one the
    /// panel's keymap takes before the widget holding focus sees it. Every
    /// other binding of the mode gets only what the focused control leaves.
    pub fn is_mode_shortcut(&self, mode_name: &str, event: &KeyEvent) -> bool {
        self.mode_shortcuts
            .get(mode_name)
            .is_some_and(|keys| keys.contains(&normalize_key(event.code, event.modifiers)))
    }

    /// Mark (or unmark) a plugin mode as inheriting Normal-context bindings
    /// for keys it doesn't bind itself.
    pub fn set_mode_inherits_normal_bindings(&mut self, mode_name: &str, inherit: bool) {
        if inherit {
            self.inheriting_modes.insert(mode_name.to_string());
        } else {
            self.inheriting_modes.remove(mode_name);
        }
    }

    /// Get all plugin default bindings (for keybinding editor display)
    pub fn get_plugin_defaults(
        &self,
    ) -> &HashMap<KeyContext, HashMap<(KeyCode, KeyModifiers), Action>> {
        &self.plugin_defaults
    }

    /// Check if an action is application-wide (should be accessible in all contexts)
    fn is_application_wide_action(action: &Action) -> bool {
        matches!(
            action,
            Action::Quit
                | Action::ForceQuit
                | Action::Save
                | Action::SaveAs
                | Action::SaveAll
                | Action::ShowHelp
                | Action::ShowKeyboardShortcuts
                | Action::PromptCancel  // Esc should always cancel
                | Action::PopupCancel // Esc should always cancel
        )
    }

    /// Whether an action mutates the active buffer's text, and so needs a
    /// buffer that accepts edits.
    ///
    /// The handlers already refuse when `editing_disabled` is set — this is the
    /// same question asked one step earlier, so the command palette and the
    /// menus can grey the entry out instead of letting the user pick it and get
    /// "editing is disabled for this buffer" back.
    pub fn is_buffer_mutating_action(action: &Action) -> bool {
        matches!(
            action,
            Action::Undo
                | Action::Redo
                | Action::Cut
                | Action::Paste
                | Action::DeleteLine
                | Action::DeleteWordBackward
                | Action::DeleteWordForward
                | Action::DeleteToLineEnd
                | Action::TransposeChars
                | Action::ToUpperCase
                | Action::ToLowerCase
                | Action::SortLines
                | Action::OpenLine
                | Action::InsertLineBelow
                | Action::DuplicateLine
                | Action::DuplicateLineAbove
                | Action::ToggleComment
                | Action::DedentSelection
                | Action::Replace
                | Action::QueryReplace
                | Action::FormatBuffer
                | Action::TrimTrailingWhitespace
                | Action::EnsureFinalNewline
                | Action::LspRename
                | Action::ShellCommandReplace
        )
    }

    fn is_global_ui_action(action: &Action) -> bool {
        matches!(
            action,
            Action::CommandPalette
                | Action::QuickOpen
                | Action::QuickOpenBuffers
                | Action::QuickOpenFiles
                | Action::OpenLiveGrep
                | Action::ResumeLiveGrep
                | Action::CycleLiveGrepProvider
                | Action::ToggleUtilityDock
                | Action::OpenTerminalInDock
                | Action::ToggleDockFocus
                | Action::FocusNextSidebarSection
                | Action::FocusPrevSidebarSection
                | Action::OpenSettings
                | Action::MenuActivate
                | Action::MenuOpen(_)
                | Action::ToggleMenuBar
                | Action::ShowHelp
                | Action::ShowKeyboardShortcuts
                | Action::Quit
                | Action::ForceQuit
        )
    }

    fn is_layout_navigation_action(action: &Action) -> bool {
        matches!(
            action,
            Action::NextSplit
                | Action::PrevSplit
                | Action::NextPane
                | Action::PrevPane
                | Action::NextWindow
                | Action::PrevWindow
                | Action::SplitHorizontal
                | Action::SplitVertical
                | Action::CloseSplit
                | Action::IncreaseSplitSize
                | Action::DecreaseSplitSize
                | Action::ToggleMaximizeSplit
                | Action::NextBuffer
                | Action::PrevBuffer
                | Action::Close
                | Action::CloseTab
                | Action::ScrollTabsLeft
                | Action::ScrollTabsRight
        )
    }

    fn is_terminal_control_action(action: &Action) -> bool {
        matches!(
            action,
            Action::TerminalEscape
                | Action::ToggleKeyboardCapture
                | Action::OpenTerminal
                | Action::OpenTerminalRight
                | Action::OpenTerminalBelow
                | Action::CloseTerminal
                | Action::TerminalPaste
        )
    }

    /// Its own group because its default keys are readline's: Ctrl+B is
    /// backward-char, Ctrl+E is end-of-line.
    fn is_file_explorer_ui_action(action: &Action) -> bool {
        matches!(
            action,
            Action::ToggleFileExplorer | Action::ToggleFileExplorerSide
        )
    }

    /// UI actions a focused terminal yields to the editor instead of sending to
    /// the PTY. `terminal_escape` is among them, so what is left out stays one
    /// keystroke away rather than unreachable.
    fn is_terminal_ui_action(action: &Action) -> bool {
        Self::is_global_ui_action(action)
            || Self::is_layout_navigation_action(action)
            || Self::is_terminal_control_action(action)
    }

    /// Adds the explorer's keys back, for contexts the user looks at rather
    /// than types into ([`KeyContext::allows_ui_fallthrough`] and the lookups
    /// that draw keybinding hints).
    pub fn is_ui_fallthrough_action(action: &Action) -> bool {
        Self::is_terminal_ui_action(action) || Self::is_file_explorer_ui_action(action)
    }

    /// The context chain for a lookup: the context itself, its ancestors
    /// (e.g. `SearchPrompt → Prompt`), and finally `Global` as the root
    /// fallback of every chain.
    fn context_chain(context: &KeyContext) -> Vec<KeyContext> {
        let mut chain = vec![context.clone()];
        let mut current = context.clone();
        while let Some(parent) = current.parent_context() {
            chain.push(parent.clone());
            current = parent;
        }
        if *context != KeyContext::Global {
            chain.push(KeyContext::Global);
        }
        chain
    }

    /// The `(source, context)` probe sequence shared by [`Self::resolve`]
    /// and [`Self::resolve_chord`], so single-key and chord resolution can
    /// never disagree about precedence.
    ///
    /// Two rules, in order (issue #2941):
    ///
    /// 1. **Source**: every user binding outranks every built-in one — a
    ///    user's override must win no matter which context either side
    ///    used (issue #2720).
    /// 2. **Specificity**: within the built-in sources, a narrower context
    ///    outranks a broader one — exact context, then ancestors, then
    ///    `Global`. A broad `global` entry is a fallback, not a trump: it
    ///    must not make a context-specific binding for the same chord
    ///    unreachable. At equal specificity the active keymap outranks
    ///    plugin `defineMode` defaults, so a keymap can retune a plugin
    ///    mode; a plugin's mode bindings still outrank the keymap's
    ///    *global* entries, which are less specific.
    fn probe_order(&self, context: &KeyContext) -> Vec<(BindingSource, KeyContext)> {
        let chain = Self::context_chain(context);
        let mut probes = Vec::with_capacity(chain.len() * 3);
        for ctx in &chain {
            probes.push((BindingSource::Custom, ctx.clone()));
        }
        for ctx in &chain {
            probes.push((BindingSource::Default, ctx.clone()));
            probes.push((BindingSource::Plugin, ctx.clone()));
        }
        probes
    }

    fn single_key_map(
        &self,
        source: BindingSource,
    ) -> &HashMap<KeyContext, HashMap<(KeyCode, KeyModifiers), Action>> {
        match source {
            BindingSource::Custom => &self.bindings,
            BindingSource::Default => &self.default_bindings,
            BindingSource::Plugin => &self.plugin_defaults,
        }
    }

    fn chord_map(&self, source: BindingSource) -> &ChordBindings {
        match source {
            BindingSource::Custom => &self.chord_bindings,
            BindingSource::Default => &self.default_chord_bindings,
            BindingSource::Plugin => &self.plugin_chord_defaults,
        }
    }

    /// Whether this binding is switched off by configuration rather than
    /// unbound: a menu-bar mnemonic (`Alt+letter → menu_open`) while
    /// `editor.menu_bar_mnemonics` is disabled. A suppressed binding must
    /// not resolve — and must not consume the key — so anything it was
    /// shadowing becomes reachable. Only Alt+letter chords are mnemonics;
    /// a `menu_open` binding on any other chord (e.g. a user's `F2`)
    /// stays live regardless of the option.
    fn is_suppressed(&self, key: &(KeyCode, KeyModifiers), action: &Action) -> bool {
        !self.menu_mnemonics_enabled
            && matches!(action, Action::MenuOpen(_))
            && matches!(key.0, KeyCode::Char(_))
            && key.1.contains(KeyModifiers::ALT)
    }

    /// Resolve a key event with chord state to check for multi-key sequences
    /// Returns:
    /// - Complete(action): The sequence is complete, execute the action
    /// - Partial: The sequence is partial (prefix of a chord), wait for more keys
    /// - NoMatch: The sequence doesn't match any chord binding
    pub fn resolve_chord(
        &self,
        chord_state: &[(KeyCode, KeyModifiers)],
        event: &KeyEvent,
        context: KeyContext,
    ) -> ChordResolution {
        // Build the full sequence: existing chord state + new key, all normalized
        let mut full_sequence: Vec<(KeyCode, KeyModifiers)> = chord_state
            .iter()
            .map(|(c, m)| normalize_key(*c, *m))
            .collect();
        let (norm_code, norm_mods) = normalize_key(event.code, event.modifiers);
        full_sequence.push((norm_code, norm_mods));

        tracing::trace!(
            "KeybindingResolver.resolve_chord: sequence={:?}, context={:?}",
            full_sequence,
            context
        );

        // Check all chord binding sources in the shared precedence order
        // (see `probe_order`).
        let probes = self.probe_order(&context);

        // Exact match: the highest-precedence binding of this sequence
        // wins. A user's `noop` override completes too — it resolves to
        // `Action::None`, which is how the keybinding editor disables a
        // keymap chord.
        for (source, bind_context) in &probes {
            if let Some(action) = self
                .chord_map(*source)
                .get(bind_context)
                .and_then(|chords| chords.get(&full_sequence))
            {
                tracing::trace!(
                    "  -> Complete chord match in {} {}: {:?}",
                    source.label(),
                    bind_context.to_when_clause(),
                    action
                );
                return ChordResolution::Complete(action.clone());
            }
        }

        // Partial match: the sequence is a proper prefix of a *live* chord.
        //
        // A chord holds its prefix only while it can still fire. Two
        // things release it:
        //
        // * Its effective binding — the highest-precedence entry for the
        //   full sequence — is `noop`. Deleting a keymap chord in the
        //   keybinding editor writes exactly that override, and before
        //   this the disabled chord kept swallowing its prefix: with the
        //   emacs `Alt+G G` / `Alt+G Alt+G` goto-line chords removed,
        //   `Alt+G` still did nothing, and a fresh `Alt+G → goto_line`
        //   binding never fired.
        // * On the first key, the user has bound that key on its own.
        //   Every user binding outranks every built-in one (issue
        //   #2720), and a built-in chord's prefix is no exception —
        //   otherwise the emacs keymap's goto-line chords made a user's
        //   `Alt+G → goto_line` unreachable with no conflict reported.
        //   The user's *own* chord on that prefix still wins over their
        //   single-key binding: they wrote both, and finishing a
        //   sequence beats cutting it short.
        let user_claims_first_key = full_sequence.len() == 1
            && Self::context_chain(&context).iter().any(|ctx| {
                self.bindings
                    .get(ctx)
                    .and_then(|m| m.get(&full_sequence[0]))
                    .is_some_and(|action| *action != Action::None)
            });

        for (source, bind_context) in &probes {
            if user_claims_first_key && *source != BindingSource::Custom {
                continue;
            }
            let Some(context_chords) = self.chord_map(*source).get(bind_context) else {
                continue;
            };
            let holds_prefix = context_chords.keys().any(|chord_seq| {
                chord_seq.len() > full_sequence.len()
                    && chord_seq[..full_sequence.len()] == full_sequence[..]
                    && self.chord_is_live(&probes, chord_seq)
            });
            if holds_prefix {
                tracing::trace!(
                    "  -> Partial chord match in {} {}",
                    source.label(),
                    bind_context.to_when_clause()
                );
                return ChordResolution::Partial;
            }
        }

        tracing::trace!("  -> No chord match");
        ChordResolution::NoMatch
    }

    /// Whether `sequence` can still fire under `probes`: its effective
    /// binding — the first entry for the full sequence in precedence
    /// order — is not a `noop` override. A `noop` chord is disabled, not
    /// merely shadowed, so it must not hold its prefix either.
    fn chord_is_live(
        &self,
        probes: &[(BindingSource, KeyContext)],
        sequence: &[(KeyCode, KeyModifiers)],
    ) -> bool {
        probes
            .iter()
            .find_map(|(source, ctx)| {
                self.chord_map(*source)
                    .get(ctx)
                    .and_then(|chords| chords.get(sequence))
            })
            .is_some_and(|action| *action != Action::None)
    }

    /// The first binding the shared probe order (see [`Self::probe_order`])
    /// finds for a normalised key, with the context it was bound in.
    /// Bindings suppressed by configuration are skipped as if unbound.
    fn probe_single_key(
        &self,
        norm: &(KeyCode, KeyModifiers),
        context: &KeyContext,
    ) -> Option<(KeyContext, &Action)> {
        for (source, bind_context) in self.probe_order(context) {
            if let Some(context_bindings) = self.single_key_map(source).get(&bind_context) {
                if let Some(action) = context_bindings.get(norm) {
                    if self.is_suppressed(norm, action) {
                        tracing::trace!(
                            "  -> Skipping suppressed binding in {} {}: {:?}",
                            source.label(),
                            bind_context.to_when_clause(),
                            action
                        );
                        continue;
                    }
                    tracing::trace!(
                        "  -> Found in {} {} bindings: {:?}",
                        source.label(),
                        bind_context.to_when_clause(),
                        action
                    );
                    return Some((bind_context, action));
                }
            }
        }
        None
    }

    /// `true` when resolving `event` in `context` would be answered by a
    /// `global` entry — no binding in `context` or its ancestors claims the
    /// key first.
    ///
    /// The editor-mode stage uses this to tell a mode's own binding from
    /// the `Global` root fallback that every chain ends in (issue #3858):
    /// a global entry reached through a *mode's* chain must not pre-empt the
    /// buffer's own `Normal` binding for the same key, which the next stage
    /// resolves with `Global` still at the end of its chain.
    pub fn resolves_via_global(&self, event: &KeyEvent, context: &KeyContext) -> bool {
        let norm = normalize_key(event.code, event.modifiers);
        matches!(
            self.probe_single_key(&norm, context),
            Some((KeyContext::Global, _))
        ) && *context != KeyContext::Global
    }

    /// Resolve a key event to an action in the given context
    pub fn resolve(&self, event: &KeyEvent, context: KeyContext) -> Action {
        // Normalize key for lookups (e.g., BackTab+SHIFT → BackTab, Char('T')+SHIFT → Char('t')+SHIFT)
        // but keep original event for the InsertChar fallback at the end.
        let (norm_code, norm_mods) = normalize_key(event.code, event.modifiers);
        let norm = &(norm_code, norm_mods);
        tracing::trace!(
            "KeybindingResolver.resolve: code={:?}, modifiers={:?}, context={:?}",
            event.code,
            event.modifiers,
            context
        );

        // Probe every binding source in the shared precedence order (see
        // `probe_order`): all user bindings before all built-in ones
        // (issue #2720), and within the built-ins, narrower contexts
        // before broader ones — a `global` entry is the root fallback,
        // never a trump over a context-specific binding for the same
        // chord (issue #2941). Bindings suppressed by configuration
        // (menu mnemonics while disabled) are skipped as if unbound, so
        // they release the chord instead of consuming it.
        if let Some((_, action)) = self.probe_single_key(norm, &context) {
            return action.clone();
        }

        // Fall back to Normal context bindings.
        // Contexts with allows_normal_fallthrough (e.g. CompositeBuffer) get ALL
        // Normal bindings; other contexts only get application-wide actions.
        if context != KeyContext::Normal {
            let full_fallthrough = context.allows_normal_fallthrough()
                || matches!(&context, KeyContext::Mode(name) if self.inheriting_modes.contains(name));

            let ui_fallthrough = context.allows_ui_fallthrough();

            // A user binding in Normal context shadows the default
            // Normal binding for the same key — even if the user's
            // action doesn't qualify for fallthrough (e.g. `noop` to
            // disable a default). Without this, the resolver fell
            // through to the default's application-wide entry,
            // making it impossible to disable application-wide
            // bindings like `Ctrl+Q → Quit` from a user config
            // (issue #2030).
            let custom_normal_has_binding = self
                .bindings
                .get(&KeyContext::Normal)
                .and_then(|m| m.get(norm))
                .is_some();

            if let Some(normal_bindings) = self.bindings.get(&KeyContext::Normal) {
                if let Some(action) = normal_bindings.get(norm) {
                    if full_fallthrough
                        || Self::is_application_wide_action(action)
                        || (ui_fallthrough && Self::is_ui_fallthrough_action(action))
                    {
                        tracing::trace!(
                            "  -> Found action in custom normal bindings (fallthrough): {:?}",
                            action
                        );
                        return action.clone();
                    }
                }
            }

            if !custom_normal_has_binding {
                if let Some(normal_bindings) = self.default_bindings.get(&KeyContext::Normal) {
                    if let Some(action) = normal_bindings.get(norm) {
                        if full_fallthrough
                            || Self::is_application_wide_action(action)
                            || (ui_fallthrough && Self::is_ui_fallthrough_action(action))
                        {
                            tracing::trace!(
                                "  -> Found action in default normal bindings (fallthrough): {:?}",
                                action
                            );
                            return action.clone();
                        }
                    }
                }
            }
        }

        // Handle regular character input in text input contexts
        if context.allows_text_input() && is_text_input_modifier(event.modifiers) {
            if let KeyCode::Char(c) = event.code {
                tracing::trace!("  -> Character input: '{}'", c);
                return Action::InsertChar(c);
            }
        }

        tracing::trace!("  -> No binding found, returning Action::None");
        Action::None
    }

    /// Resolve a key event looking only in the specified context — no parent
    /// chain, no Global fallback. Used where dispatch needs "does this context
    /// itself claim this key" (popup/completion routing), as opposed to full
    /// resolution.
    /// Returns None if no binding found in the specified context.
    pub fn resolve_in_context_only(&self, event: &KeyEvent, context: KeyContext) -> Option<Action> {
        let norm = normalize_key(event.code, event.modifiers);
        // Try custom bindings for this context
        if let Some(context_bindings) = self.bindings.get(&context) {
            if let Some(action) = context_bindings.get(&norm) {
                return Some(action.clone());
            }
        }

        // Try default bindings for this context
        if let Some(context_bindings) = self.default_bindings.get(&context) {
            if let Some(action) = context_bindings.get(&norm) {
                return Some(action.clone());
            }
        }

        None
    }

    /// `true` iff this context has its own binding for `event` —
    /// either user-customised, built-in default, or plugin-default
    /// (from `defineMode`). Unlike [`resolve`], this does **not**
    /// fall back to Global or Normal-context bindings; it's the
    /// "did someone *explicitly* claim this key for this mode"
    /// check used by `dispatch_floating_widget_key` to decide
    /// whether to let mode dispatch override its smart-key defaults.
    #[cfg(test)]
    pub fn has_explicit_binding(&self, event: &KeyEvent, context: &KeyContext) -> bool {
        self.explicit_binding(event, context).is_some()
    }

    /// The action `context` itself binds `event` to — user-customised,
    /// built-in default, or plugin-default (from `defineMode`), in that
    /// order — with no fall-back to the Global or Normal contexts.
    ///
    /// **A panel's keymap on the tree** reads a plugin mode's bindings
    /// through this (`view::shell::panel::Keymap`): the panel's interior
    /// captures a key the mode explicitly binds ahead of the widget that
    /// holds focus, which is the precedence `defineMode` promises a panel.
    pub fn explicit_binding(&self, event: &KeyEvent, context: &KeyContext) -> Option<Action> {
        let norm = normalize_key(event.code, event.modifiers);
        [
            &self.bindings,
            &self.default_bindings,
            &self.plugin_defaults,
        ]
        .into_iter()
        .find_map(|table| table.get(context).and_then(|b| b.get(&norm)).cloned())
    }

    /// Whether anything in `context` binds `event` for itself: a binding
    /// that resolves to an action, a `noop` that disables the key there, or a
    /// live chord the key starts. [`Self::resolve`] alone answers
    /// `Action::None` for both "unbound" and `noop`, and never looks at
    /// chords.
    ///
    /// The resolver's "nothing bound, just type it" answer
    /// ([`Action::InsertChar`] for a character with
    /// [`is_text_input_modifier`] modifiers in a text context) does not
    /// count. That answer includes Ctrl+Alt+<char> on Windows, where it is
    /// how AltGr arrives from crossterm and the GUI. A key the VT input
    /// parser reported as Ctrl+Alt+<char> is ESC plus a control byte instead
    /// — there AltGr text arrives as the character it types — so for such a
    /// key the question is only whether something binds it.
    pub fn binds_key(&self, event: &KeyEvent, context: &KeyContext) -> bool {
        let norm = normalize_key(event.code, event.modifiers);
        let resolved = !matches!(
            self.resolve(event, context.clone()),
            Action::None | Action::InsertChar(_)
        );
        resolved
            || self.probe_order(context).iter().any(|(source, ctx)| {
                self.single_key_map(*source)
                    .get(ctx)
                    .and_then(|bindings| bindings.get(&norm))
                    .is_some_and(|action| !self.is_suppressed(&norm, action))
            })
            || self.resolve_chord(&[], event, context.clone()) != ChordResolution::NoMatch
    }

    /// Resolve a key event to a UI action for terminal mode.
    /// Only returns actions the terminal yields to the editor
    /// ([`Self::is_terminal_ui_action`]).
    /// Returns Action::None if the key doesn't map to such an action.
    pub fn resolve_terminal_ui_action(&self, event: &KeyEvent) -> Action {
        let norm = normalize_key(event.code, event.modifiers);
        tracing::trace!(
            "KeybindingResolver.resolve_terminal_ui_action: code={:?}, modifiers={:?}",
            event.code,
            event.modifiers
        );

        // Check Terminal context bindings first (highest priority for terminal
        // mode). A key bound in the Terminal context itself ends the lookup:
        // the user's binding first, then the keymap's. One that is not a UI
        // action — notably a `noop` override — leaves the key to the PTY
        // rather than falling through to a Global/Normal binding (issue
        // #3270: `noop` on Ctrl+Q in `terminal` still quit the editor).
        if let Some(action) = [&self.bindings, &self.default_bindings]
            .into_iter()
            .find_map(|bindings| bindings.get(&KeyContext::Terminal)?.get(&norm))
        {
            if Self::is_terminal_ui_action(action) {
                tracing::trace!("  -> Found UI action in terminal bindings: {:?}", action);
                return action.clone();
            }
            tracing::trace!(
                "  -> Terminal binding {:?} leaves the key to the PTY",
                action
            );
            return Action::None;
        }

        // Check Global bindings (work in all contexts)
        for bindings in [&self.bindings, &self.default_bindings] {
            if let Some(global_bindings) = bindings.get(&KeyContext::Global) {
                if let Some(action) = global_bindings.get(&norm) {
                    if Self::is_terminal_ui_action(action) {
                        tracing::trace!("  -> Found UI action in global bindings: {:?}", action);
                        return action.clone();
                    }
                }
            }
        }

        // Check Normal context bindings (for actions like next_split that are in Normal context)
        for bindings in [&self.bindings, &self.default_bindings] {
            if let Some(normal_bindings) = bindings.get(&KeyContext::Normal) {
                if let Some(action) = normal_bindings.get(&norm) {
                    if Self::is_terminal_ui_action(action) {
                        tracing::trace!("  -> Found UI action in normal bindings: {:?}", action);
                        return action.clone();
                    }
                }
            }
        }

        tracing::trace!("  -> No UI action found");
        Action::None
    }

    /// Find the primary keybinding for a given action (for display in menus)
    /// Returns a formatted string like "Ctrl+S" or "F12"
    /// Names of every `PluginAction` bound in any context (custom or
    /// default). Used to populate `getKeybindingLabel` for plugin actions,
    /// which aren't in `Action::all_action_names()`.
    pub fn bound_plugin_action_names(&self) -> std::collections::HashSet<String> {
        let mut names = std::collections::HashSet::new();
        for map in self.bindings.values().chain(self.default_bindings.values()) {
            for action in map.values() {
                if let Action::PluginAction(name) = action {
                    names.insert(name.clone());
                }
            }
        }
        names
    }

    /// Every chord bound in one context, defaults included, with custom
    /// bindings winning.
    ///
    /// For surfaces that carry their bindings *into* a description as
    /// shortcuts rather than resolving a key at dispatch time — see
    /// `Editor::menu_shortcuts`. Resolution order matches
    /// [`Self::find_keybinding_for_action`]: customs shadow defaults for the
    /// same chord.
    pub fn bindings_in_context(
        &self,
        context: KeyContext,
    ) -> Vec<((KeyCode, KeyModifiers), Action)> {
        let mut out: HashMap<(KeyCode, KeyModifiers), Action> = HashMap::new();
        if let Some(m) = self.default_bindings.get(&context) {
            out.extend(m.iter().map(|(k, a)| (*k, a.clone())));
        }
        if let Some(m) = self.bindings.get(&context) {
            out.extend(m.iter().map(|(k, a)| (*k, a.clone())));
        }
        out.into_iter().collect()
    }

    /// Every key and chord that does something in `context`, with what it
    /// does there: for a client that reads keys itself (the web client) and
    /// must resolve them as the editor does.
    ///
    /// The candidates are what the configuration writes — the user's
    /// bindings and the active keymap's, in `context` and the contexts it
    /// falls back to — and each is resolved by [`Self::resolve_chord`] and
    /// [`Self::resolve`], so precedence is the editor's own. Left out: the
    /// terminal-equivalent aliases the resolver adds for terminals
    /// (`Ctrl+7` for `Ctrl+/`), a key that resolves to nothing (`noop`, text
    /// input, a menu mnemonic switched off), a single key that begins a live
    /// chord (the chord holds it), and a chord whose prefix is not held.
    ///
    /// In the order [`Self::find_keybinding_for_action`] prefers keys:
    /// single keys before chords, fewer modifiers first, then by key.
    pub fn effective_bindings(
        &self,
        context: KeyContext,
    ) -> Vec<(Vec<(KeyCode, KeyModifiers)>, Action)> {
        let chain = Self::context_chain(&context);
        let mut singles: Vec<(KeyCode, KeyModifiers)> = Vec::new();
        let mut chords: Vec<Vec<(KeyCode, KeyModifiers)>> = Vec::new();
        for ctx in &chain {
            let written = |key: &&(KeyCode, KeyModifiers)| {
                !self.default_binding_aliases.contains(&(ctx.clone(), **key))
            };
            let custom = self.bindings.get(ctx).into_iter().flat_map(|m| m.keys());
            let defaults = self
                .default_bindings
                .get(ctx)
                .into_iter()
                .flat_map(|m| m.keys())
                .filter(written);
            for key in custom.chain(defaults) {
                let key = normalize_key(key.0, key.1);
                if !singles.contains(&key) {
                    singles.push(key);
                }
            }
            for map in [&self.chord_bindings, &self.default_chord_bindings] {
                for seq in map.get(ctx).into_iter().flat_map(|m| m.keys()) {
                    if !chords.contains(seq) {
                        chords.push(seq.clone());
                    }
                }
            }
        }
        let event = |(code, mods): (KeyCode, KeyModifiers)| KeyEvent::new(code, mods);
        let mut out: Vec<(Vec<(KeyCode, KeyModifiers)>, Action)> = Vec::new();
        for key in singles {
            if !matches!(
                self.resolve_chord(&[], &event(key), context.clone()),
                ChordResolution::NoMatch
            ) {
                continue;
            }
            match self.resolve(&event(key), context.clone()) {
                Action::None | Action::InsertChar(_) => {}
                action => out.push((vec![key], action)),
            }
        }
        for seq in chords {
            let Some((last, prefix)) = seq.split_last() else {
                continue;
            };
            // Each key before the last must hold the sequence open.
            let held = (0..prefix.len()).all(|i| {
                matches!(
                    self.resolve_chord(&prefix[..i], &event(prefix[i]), context.clone()),
                    ChordResolution::Partial
                )
            });
            if !held {
                continue;
            }
            if let ChordResolution::Complete(action) =
                self.resolve_chord(prefix, &event(*last), context.clone())
            {
                if action != Action::None {
                    out.push((seq.clone(), action));
                }
            }
        }
        out.sort_by_cached_key(|(seq, _)| {
            let (code, mods) = seq[0];
            (
                seq.len(),
                mods.bits().count_ones(),
                mods.bits(),
                Self::key_code_sort_key(&code),
                format!("{seq:?}"),
            )
        });
        out
    }

    pub fn find_keybinding_for_action(
        &self,
        action_name: &str,
        context: KeyContext,
    ) -> Option<String> {
        // Parse the action from the action name
        let target_action = Action::from_str(action_name, &HashMap::new())?;

        // Search in custom bindings first, then default bindings
        let search_maps = vec![
            self.bindings.get(&context),
            self.bindings.get(&KeyContext::Global),
            self.default_bindings.get(&context),
            self.default_bindings.get(&KeyContext::Global),
        ];

        for map in search_maps.into_iter().flatten() {
            // Collect all matching keybindings for deterministic selection
            let mut matches: Vec<(KeyCode, KeyModifiers)> = map
                .iter()
                .filter(|(_, action)| {
                    // PluginAction carries the action name in its payload, so
                    // every plugin action shares one enum discriminant —
                    // match on the inner string instead, or all plugin
                    // actions would collide onto the first binding.
                    match (*action, &target_action) {
                        (Action::PluginAction(a), Action::PluginAction(b)) => a == b,
                        (a, b) => std::mem::discriminant(a) == std::mem::discriminant(b),
                    }
                })
                .map(|((key_code, modifiers), _)| (*key_code, *modifiers))
                .collect();

            if !matches.is_empty() {
                // Sort to get deterministic order: prefer fewer modifiers, then by key
                matches.sort_by(|(key_a, mod_a), (key_b, mod_b)| {
                    // Compare by number of modifiers first (prefer simpler bindings)
                    let mod_count_a = mod_a.bits().count_ones();
                    let mod_count_b = mod_b.bits().count_ones();
                    match mod_count_a.cmp(&mod_count_b) {
                        std::cmp::Ordering::Equal => {
                            // Then by modifier bits (for consistent ordering)
                            match mod_a.bits().cmp(&mod_b.bits()) {
                                std::cmp::Ordering::Equal => {
                                    // Finally by key code
                                    Self::key_code_sort_key(key_a)
                                        .cmp(&Self::key_code_sort_key(key_b))
                                }
                                other => other,
                            }
                        }
                        other => other,
                    }
                });

                let (key_code, modifiers) = matches[0];
                return Some(format_keybinding(&key_code, &modifiers));
            }
        }

        None
    }

    /// The key to *show* for the first of `actions` that has one in
    /// `context`, formatted for display — or `None` when no key reaches any
    /// of them. A key sequence (chord) is shown the way the keybinding
    /// editor shows one: its keys separated by spaces, e.g. `Ctrl+X Ctrl+F`.
    ///
    /// Unlike [`Self::find_keybinding_for_action`], a key is only offered if
    /// pressing it in `context` actually runs the action: a binding that a
    /// user rebind or `unbind` shadows (or that a more specific context, or
    /// a chord it is the prefix of, claims first) is skipped, so a hint never
    /// advertises a key that does something else or nothing (issue #3931).
    /// Bindings are searched in the resolver's own precedence order (see
    /// [`Self::probe_order`]), so a user's binding is preferred over a
    /// built-in one; `actions` lists interchangeable actions, most preferred
    /// first, tried within each source before moving on to the next. Within
    /// one source and context a single key is preferred over a chord.
    pub fn effective_keybinding_for_actions(
        &self,
        actions: &[Action],
        context: KeyContext,
    ) -> Option<String> {
        for (source, bind_context) in self.probe_order(&context) {
            let singles = self.single_key_map(source).get(&bind_context);
            let chords = self.chord_map(source).get(&bind_context);
            for action in actions {
                let mut keys: Vec<(u32, u32, String)> = singles
                    .into_iter()
                    .flatten()
                    .filter(|(k, a)| *a == action && self.single_key_runs(k, action, &context))
                    .map(|((code, mods), _)| {
                        (
                            keybinding_priority_score(code),
                            mods.bits().count_ones(),
                            format_keybinding(code, mods),
                        )
                    })
                    .collect();
                keys.sort();
                if let Some((_, _, label)) = keys.into_iter().next() {
                    return Some(label);
                }

                let mut sequences: Vec<(u32, u32, String)> = chords
                    .into_iter()
                    .flatten()
                    .filter(|(seq, a)| *a == action && self.chord_runs(seq, action, &context))
                    .map(|(seq, _)| {
                        (
                            seq.len() as u32,
                            seq.iter().map(|(_, m)| m.bits().count_ones()).sum(),
                            seq.iter()
                                .map(|(code, mods)| format_keybinding(code, mods))
                                .collect::<Vec<_>>()
                                .join(" "),
                        )
                    })
                    .collect();
                sequences.sort();
                if let Some((_, _, label)) = sequences.into_iter().next() {
                    return Some(label);
                }
            }
        }
        None
    }

    /// `true` when pressing the single key `key` in `context` runs `action`:
    /// no chord claims it as a prefix (chords are resolved first) and the
    /// single-key resolution yields `action`.
    fn single_key_runs(
        &self,
        key: &(KeyCode, KeyModifiers),
        action: &Action,
        context: &KeyContext,
    ) -> bool {
        let event = KeyEvent::new(key.0, key.1);
        match self.resolve_chord(&[], &event, context.clone()) {
            ChordResolution::Complete(a) => a == *action,
            ChordResolution::Partial => false,
            ChordResolution::NoMatch => self.resolve(&event, context.clone()) == *action,
        }
    }

    /// `true` when typing `sequence` in `context` runs `action`: every
    /// proper prefix keeps the chord pending and the full sequence completes
    /// to `action`.
    fn chord_runs(
        &self,
        sequence: &[(KeyCode, KeyModifiers)],
        action: &Action,
        context: &KeyContext,
    ) -> bool {
        let Some((last, prefix)) = sequence.split_last() else {
            return false;
        };
        for (i, (code, mods)) in prefix.iter().enumerate() {
            let event = KeyEvent::new(*code, *mods);
            if self.resolve_chord(&prefix[..i], &event, context.clone()) != ChordResolution::Partial
            {
                return false;
            }
        }
        let event = KeyEvent::new(last.0, last.1);
        self.resolve_chord(prefix, &event, context.clone())
            == ChordResolution::Complete(action.clone())
    }

    /// Generate a sort key for KeyCode to ensure deterministic ordering
    fn key_code_sort_key(key_code: &KeyCode) -> (u8, u32) {
        match key_code {
            KeyCode::Char(c) => (0, *c as u32),
            KeyCode::F(n) => (1, *n as u32),
            KeyCode::Enter => (2, 0),
            KeyCode::Tab => (2, 1),
            KeyCode::Backspace => (2, 2),
            KeyCode::Delete => (2, 3),
            KeyCode::Esc => (2, 4),
            KeyCode::Left => (3, 0),
            KeyCode::Right => (3, 1),
            KeyCode::Up => (3, 2),
            KeyCode::Down => (3, 3),
            KeyCode::Home => (3, 4),
            KeyCode::End => (3, 5),
            KeyCode::PageUp => (3, 6),
            KeyCode::PageDown => (3, 7),
            _ => (255, 0),
        }
    }

    /// Find the mnemonic character for a menu (based on Alt+letter keybindings)
    /// Returns the character that should be underlined in the menu label
    pub fn find_menu_mnemonic(&self, menu_name: &str) -> Option<char> {
        // Search in custom bindings first, then default bindings
        let search_maps = vec![
            self.bindings.get(&KeyContext::Normal),
            self.bindings.get(&KeyContext::Global),
            self.default_bindings.get(&KeyContext::Normal),
            self.default_bindings.get(&KeyContext::Global),
        ];

        for map in search_maps.into_iter().flatten() {
            for ((key_code, modifiers), action) in map {
                // Check if this is an Alt+letter binding for MenuOpen with matching name
                if let Action::MenuOpen(name) = action {
                    if name.eq_ignore_ascii_case(menu_name) && *modifiers == KeyModifiers::ALT {
                        // Return the character for Alt+letter bindings
                        if let KeyCode::Char(c) = key_code {
                            return Some(c.to_ascii_lowercase());
                        }
                    }
                }
            }
        }

        None
    }

    /// Parse a key string to KeyCode.
    ///
    /// Three sources, in order: the tables of names below, the numeric keypad
    /// (via [`fresh_input_parser::keypad`], which is also what decodes those
    /// keys off the wire — one definition, so a name that binds and a key that
    /// arrives cannot drift apart), and finally the two open-ended forms, a
    /// single character and `f<n>`.
    fn parse_key(key: &str) -> Option<KeyCode> {
        let lower = key.to_lowercase();
        if let Some(code) = key_name_to_code(&lower) {
            return Some(code);
        }
        match lower.as_str() {
            // Character count, not byte count: `"é"` is two bytes, and
            // spelling it out as a key name used to fall past this arm
            // into the function-key arm and out as `None` — a binding on
            // a non-ASCII character silently did nothing, the same class
            // of quiet drop as the names above (issue #1128).
            s if s.chars().count() == 1 => s.chars().next().map(KeyCode::Char),
            // Handle function keys like "f1", "f2", ..., "f12"
            s if s.starts_with('f') && s.len() >= 2 => s[1..].parse::<u8>().ok().map(KeyCode::F),
            _ => None,
        }
    }

    /// Parse modifiers from strings
    fn parse_modifiers(modifiers: &[String]) -> KeyModifiers {
        let mut result = KeyModifiers::empty();
        for m in modifiers {
            match m.to_lowercase().as_str() {
                "ctrl" | "control" => result |= KeyModifiers::CONTROL,
                "shift" => result |= KeyModifiers::SHIFT,
                "alt" => result |= KeyModifiers::ALT,
                "super" | "cmd" | "command" | "meta" => result |= KeyModifiers::SUPER,
                _ => {}
            }
        }
        result
    }

    /// Create default keybindings organized by context
    /// Get all keybindings (for help display)
    /// Returns a Vec of (key_description, action_description)
    pub fn get_all_bindings(&self) -> Vec<(String, String)> {
        let mut bindings = Vec::new();

        // Collect all bindings from all contexts
        for context in &[
            KeyContext::Normal,
            KeyContext::Prompt,
            KeyContext::Popup,
            KeyContext::FileExplorer,
            KeyContext::Menu,
            KeyContext::CompositeBuffer,
        ] {
            let mut all_keys: HashMap<(KeyCode, KeyModifiers), Action> = HashMap::new();

            // Start with defaults for this context
            if let Some(context_defaults) = self.default_bindings.get(context) {
                for (key, action) in context_defaults {
                    all_keys.insert(*key, action.clone());
                }
            }

            // Override with custom bindings for this context
            if let Some(context_bindings) = self.bindings.get(context) {
                for (key, action) in context_bindings {
                    all_keys.insert(*key, action.clone());
                }
            }

            // Convert to readable format with context prefix
            let context_str = if *context != KeyContext::Normal {
                format!("[{}] ", context.to_when_clause())
            } else {
                String::new()
            };

            for ((key_code, modifiers), action) in all_keys {
                let key_str = Self::format_key(key_code, modifiers);
                let action_str = format!("{}{}", context_str, Self::format_action(&action));
                bindings.push((key_str, action_str));
            }
        }

        // Sort by action description for easier browsing
        bindings.sort_by(|a, b| a.1.cmp(&b.1));

        bindings
    }

    /// Format a key combination as a readable string
    fn format_key(key_code: KeyCode, modifiers: KeyModifiers) -> String {
        format_keybinding(&key_code, &modifiers)
    }

    /// Format an action as a readable description
    pub fn format_action(action: &Action) -> String {
        // The keybinding editor can render before `i18n::init`, e.g. from a test.
        crate::i18n::embedded::ensure_registered();
        match action {
            Action::InsertChar(c) => t!("action.insert_char", char = c),
            Action::InsertNewline => t!("action.insert_newline"),
            Action::InsertTab => t!("action.insert_tab"),
            Action::MoveLeft => t!("action.move_left"),
            Action::MoveRight => t!("action.move_right"),
            Action::MoveUp => t!("action.move_up"),
            Action::MoveDown => t!("action.move_down"),
            Action::ViMoveUp => t!("action.move_up"),
            Action::ViMoveDown => t!("action.move_down"),
            Action::MoveWordLeft => t!("action.move_word_left"),
            Action::MoveWordRight => t!("action.move_word_right"),
            Action::MoveWordEnd => t!("action.move_word_end"),
            Action::ViMoveWordEnd => t!("action.move_word_end"),
            Action::MoveLeftInLine => t!("action.move_left"),
            Action::MoveRightInLine => t!("action.move_right"),
            Action::MoveLineStart => t!("action.move_line_start"),
            Action::MoveLineEnd => t!("action.move_line_end"),
            Action::MoveLineUp => t!("action.move_line_up"),
            Action::MoveLineDown => t!("action.move_line_down"),
            Action::MovePageUp => t!("action.move_page_up"),
            Action::MovePageDown => t!("action.move_page_down"),
            Action::MoveDocumentStart => t!("action.move_document_start"),
            Action::MoveDocumentEnd => t!("action.move_document_end"),
            Action::SelectLeft => t!("action.select_left"),
            Action::SelectRight => t!("action.select_right"),
            Action::SelectUp => t!("action.select_up"),
            Action::SelectDown => t!("action.select_down"),
            Action::SelectToParagraphUp => t!("action.select_to_paragraph_up"),
            Action::SelectToParagraphDown => t!("action.select_to_paragraph_down"),
            Action::MoveToParagraphUp => t!("action.move_to_paragraph_up"),
            Action::MoveToParagraphDown => t!("action.move_to_paragraph_down"),
            Action::SelectWordLeft => t!("action.select_word_left"),
            Action::SelectWordRight => t!("action.select_word_right"),
            Action::SelectWordEnd => t!("action.select_word_end"),
            Action::ViSelectWordEnd => t!("action.select_word_end"),
            Action::SelectLineStart => t!("action.select_line_start"),
            Action::SelectLineEnd => t!("action.select_line_end"),
            Action::SelectDocumentStart => t!("action.select_document_start"),
            Action::SelectDocumentEnd => t!("action.select_document_end"),
            Action::SelectPageUp => t!("action.select_page_up"),
            Action::SelectPageDown => t!("action.select_page_down"),
            Action::SelectAll => t!("action.select_all"),
            Action::SelectWord => t!("action.select_word"),
            Action::SelectLine => t!("action.select_line"),
            Action::ExpandSelection => t!("action.expand_selection"),
            Action::ExpandLineSelection => t!("action.expand_line_selection"),
            Action::BlockSelectLeft => t!("action.block_select_left"),
            Action::BlockSelectRight => t!("action.block_select_right"),
            Action::BlockSelectUp => t!("action.block_select_up"),
            Action::BlockSelectDown => t!("action.block_select_down"),
            Action::DeleteBackward => t!("action.delete_backward"),
            Action::DeleteForward => t!("action.delete_forward"),
            Action::DeleteWordBackward => t!("action.delete_word_backward"),
            Action::DeleteWordForward => t!("action.delete_word_forward"),
            Action::DeleteLine => t!("action.delete_line"),
            Action::DeleteToLineEnd => t!("action.delete_to_line_end"),
            Action::DeleteToLineStart => t!("action.delete_to_line_start"),
            Action::DeleteViWordEnd => t!("action.delete_word_forward"),
            Action::TransposeChars => t!("action.transpose_chars"),
            Action::OpenLine => t!("action.open_line"),
            Action::InsertLineBelow => t!("action.insert_line_below"),
            Action::DuplicateLine => t!("action.duplicate_line"),
            Action::DuplicateLineAbove => t!("action.duplicate_line_above"),
            Action::Recenter => t!("action.recenter"),
            Action::SetMark => t!("action.set_mark"),
            Action::CancelMark => t!("action.cancel_mark"),
            Action::ClearMark => t!("action.clear_mark"),
            Action::Copy => t!("action.copy"),
            Action::CopyWithTheme(theme) if theme.is_empty() => t!("action.copy_with_formatting"),
            Action::CopyWithTheme(theme) => t!("action.copy_with_theme", theme = theme),
            Action::Cut => t!("action.cut"),
            Action::Paste => t!("action.paste"),
            Action::CopyFilePath => t!("action.copy_file_path"),
            Action::CopyRelativeFilePath => t!("action.copy_relative_file_path"),
            Action::YankWordForward => t!("action.yank_word_forward"),
            Action::YankWordBackward => t!("action.yank_word_backward"),
            Action::YankToLineEnd => t!("action.yank_to_line_end"),
            Action::YankToLineStart => t!("action.yank_to_line_start"),
            Action::YankViWordEnd => t!("action.yank_word_forward"),
            Action::AddCursorAbove => t!("action.add_cursor_above"),
            Action::AddCursorBelow => t!("action.add_cursor_below"),
            Action::AddCursorNextMatch => t!("action.add_cursor_next_match"),
            Action::AddCursorsToLineEnds => t!("action.add_cursors_to_line_ends"),
            Action::RemoveSecondaryCursors => t!("action.remove_secondary_cursors"),
            Action::Save => t!("action.save"),
            Action::SaveAs => t!("action.save_as"),
            Action::SaveAll => t!("action.save_all"),
            Action::Open => t!("action.open"),
            Action::RecentFiles => t!("action.recent_files"),
            Action::SwitchProject => t!("action.switch_project"),
            Action::New => t!("action.new"),
            Action::Close => t!("action.close"),
            Action::CloseTab => t!("action.close_tab"),
            Action::Quit => t!("action.quit"),
            Action::ForceQuit => t!("action.force_quit"),
            Action::Detach => t!("action.detach"),
            Action::Revert => t!("action.revert"),
            Action::ToggleAutoRevert => t!("action.toggle_auto_revert"),
            Action::ReviewInterruptedSaves => t!("action.review_interrupted_saves"),
            Action::RecoverUnsavedBuffer => t!("action.recover_unsaved_buffer"),
            Action::FormatBuffer => t!("action.format_buffer"),
            Action::TrimTrailingWhitespace => t!("action.trim_trailing_whitespace"),
            Action::EnsureFinalNewline => t!("action.ensure_final_newline"),
            Action::GotoLine => t!("action.goto_line"),
            Action::ScanLineIndex => t!("action.scan_line_index"),
            Action::GoToMatchingBracket => t!("action.goto_matching_bracket"),
            Action::JumpToNextError => t!("action.jump_to_next_error"),
            Action::JumpToPreviousError => t!("action.jump_to_previous_error"),
            Action::SmartHome => t!("action.smart_home"),
            Action::SelectSmartHome => t!("action.select_smart_home"),
            Action::MoveToIndentation => t!("action.move_to_indentation"),
            Action::DedentSelection => t!("action.dedent_selection"),
            Action::ToggleComment => t!("action.toggle_comment"),
            Action::DabbrevExpand => std::borrow::Cow::Borrowed("Expand abbreviation (dabbrev)"),
            Action::ToggleFold => t!("action.toggle_fold"),
            Action::FoldAll => t!("action.fold_all"),
            Action::UnfoldAll => t!("action.unfold_all"),
            Action::SetBookmark(c) => t!("action.set_bookmark", key = c),
            Action::JumpToBookmark(c) => t!("action.jump_to_bookmark", key = c),
            Action::ClearBookmark(c) => t!("action.clear_bookmark", key = c),
            Action::ListBookmarks => t!("action.list_bookmarks"),
            Action::ToggleSearchCaseSensitive => t!("action.toggle_search_case_sensitive"),
            Action::ToggleSearchWholeWord => t!("action.toggle_search_whole_word"),
            Action::ToggleSearchRegex => t!("action.toggle_search_regex"),
            Action::ToggleSearchConfirmEach => t!("action.toggle_search_confirm_each"),
            Action::StartMacroRecording => t!("action.start_macro_recording"),
            Action::StopMacroRecording => t!("action.stop_macro_recording"),
            Action::PlayMacro(c) => t!("action.play_macro", key = c),
            Action::ToggleMacroRecording(c) => t!("action.toggle_macro_recording", key = c),
            Action::ShowMacro(c) => t!("action.show_macro", key = c),
            Action::ListMacros => t!("action.list_macros"),
            Action::PromptRecordMacro => t!("action.prompt_record_macro"),
            Action::PromptPlayMacro => t!("action.prompt_play_macro"),
            Action::PlayLastMacro => t!("action.play_last_macro"),
            Action::PromptSaveMacroToInit => t!("action.prompt_save_macro_to_init"),
            Action::PromptPromoteMacro => t!("action.prompt_promote_macro"),
            Action::PromptSetBookmark => t!("action.prompt_set_bookmark"),
            Action::PromptJumpToBookmark => t!("action.prompt_jump_to_bookmark"),
            Action::Undo => t!("action.undo"),
            Action::Redo => t!("action.redo"),
            Action::ScrollUp => t!("action.scroll_up"),
            Action::ScrollDown => t!("action.scroll_down"),
            Action::ShowHelp => t!("action.show_help"),
            Action::ShowKeyboardShortcuts => t!("action.show_keyboard_shortcuts"),
            Action::ShowWarnings => t!("action.show_warnings"),
            Action::ShowStatusLog => t!("action.show_status_log"),
            Action::ShowLspStatus => t!("action.show_lsp_status"),
            Action::ShowRemoteIndicatorMenu => t!("action.show_remote_indicator_menu"),
            Action::ShowReadOnlyMenu => t!("action.show_read_only_menu"),
            Action::UpdateFresh => t!("action.update_fresh"),
            Action::OpenUpdateLog => t!("action.open_update_log"),
            Action::ClearWarnings => t!("action.clear_warnings"),
            Action::CommandPalette => t!("action.command_palette"),
            Action::QuickOpen => t!("action.quick_open"),
            Action::QuickOpenBuffers => t!("action.quick_open_buffers"),
            Action::QuickOpenFiles => t!("action.quick_open_files"),
            Action::OpenLiveGrep => t!("action.open_live_grep"),
            Action::ResumeLiveGrep => t!("action.resume_live_grep"),
            Action::ToggleUtilityDock => t!("action.toggle_utility_dock"),
            Action::OpenTerminalInDock => t!("action.open_terminal_in_dock"),
            Action::CycleLiveGrepProvider => t!("action.cycle_live_grep_provider"),
            Action::InspectThemeAtCursor => t!("action.inspect_theme_at_cursor"),
            Action::ShowThemeInfoAtPointer => t!("action.show_theme_info_at_pointer"),
            Action::ToggleLineWrap => t!("action.toggle_line_wrap"),
            Action::BidiCycleParagraphDirection => t!("action.bidi_cycle_paragraph_direction"),
            Action::BidiToggleUiDirection => t!("action.bidi_toggle_ui_direction"),
            Action::BidiToggle => t!("action.bidi_toggle"),
            Action::BidiToggleControlMarkers => t!("action.bidi_toggle_control_markers"),
            Action::BidiReorderAuto => t!("action.bidi_reorder_auto"),
            Action::BidiReorderEditor => t!("action.bidi_reorder_editor"),
            Action::BidiReorderTerminal => t!("action.bidi_reorder_terminal"),
            Action::BidiParagraphAuto => t!("action.bidi_paragraph_auto"),
            Action::BidiParagraphRtl => t!("action.bidi_paragraph_rtl"),
            Action::BidiParagraphLtr => t!("action.bidi_paragraph_ltr"),
            Action::ToggleCurrentLineHighlight => t!("action.toggle_current_line_highlight"),
            Action::ToggleOccurrenceHighlight => t!("action.toggle_occurrence_highlight"),
            Action::ToggleReadOnly => t!("action.toggle_read_only"),
            Action::TogglePageView => t!("action.toggle_page_view"),
            Action::SetPageWidth => t!("action.set_page_width"),
            Action::NextBuffer => t!("action.next_buffer"),
            Action::PrevBuffer => t!("action.prev_buffer"),
            Action::NavigateBack => t!("action.navigate_back"),
            Action::NavigateForward => t!("action.navigate_forward"),
            Action::SplitHorizontal => t!("action.split_horizontal"),
            Action::SplitVertical => t!("action.split_vertical"),
            Action::CloseSplit => t!("action.close_split"),
            Action::NextSplit => t!("action.next_split"),
            Action::PrevSplit => t!("action.prev_split"),
            Action::NextWindow => t!("action.next_window"),
            Action::PrevWindow => t!("action.prev_window"),
            Action::ExtractTabToNewWorkspace => t!("action.extract_tab_to_new_workspace"),
            Action::NextPane => t!("action.next_pane"),
            Action::PrevPane => t!("action.prev_pane"),
            Action::IncreaseSplitSize => t!("action.increase_split_size"),
            Action::DecreaseSplitSize => t!("action.decrease_split_size"),
            Action::ToggleMaximizeSplit => t!("action.toggle_maximize_split"),
            Action::PromptConfirm => t!("action.prompt_confirm"),
            Action::PromptConfirmWithText(ref text) => {
                format!("{} ({})", t!("action.prompt_confirm"), text).into()
            }
            Action::PluginNextKey(ref key) => format!("Key for a plugin ({})", key).into(),
            Action::PromptCancel => t!("action.prompt_cancel"),
            Action::PromptBackspace => t!("action.prompt_backspace"),
            Action::PromptDelete => t!("action.prompt_delete"),
            Action::PromptMoveLeft => t!("action.prompt_move_left"),
            Action::PromptMoveRight => t!("action.prompt_move_right"),
            Action::PromptMoveStart => t!("action.prompt_move_start"),
            Action::PromptMoveEnd => t!("action.prompt_move_end"),
            Action::PromptSelectPrev => t!("action.prompt_select_prev"),
            Action::PromptSelectNext => t!("action.prompt_select_next"),
            Action::PromptPageUp => t!("action.prompt_page_up"),
            Action::PromptPageDown => t!("action.prompt_page_down"),
            Action::PromptAcceptSuggestion => t!("action.prompt_accept_suggestion"),
            Action::PromptMoveWordLeft => t!("action.prompt_move_word_left"),
            Action::PromptMoveWordRight => t!("action.prompt_move_word_right"),
            Action::PromptDeleteWordForward => t!("action.prompt_delete_word_forward"),
            Action::PromptDeleteWordBackward => t!("action.prompt_delete_word_backward"),
            Action::PromptDeleteToLineEnd => t!("action.prompt_delete_to_line_end"),
            Action::PromptCopy => t!("action.prompt_copy"),
            Action::PromptCut => t!("action.prompt_cut"),
            Action::PromptPaste => t!("action.prompt_paste"),
            Action::PromptMoveLeftSelecting => t!("action.prompt_move_left_selecting"),
            Action::PromptMoveRightSelecting => t!("action.prompt_move_right_selecting"),
            Action::PromptMoveHomeSelecting => t!("action.prompt_move_home_selecting"),
            Action::PromptMoveEndSelecting => t!("action.prompt_move_end_selecting"),
            Action::PromptSelectWordLeft => t!("action.prompt_select_word_left"),
            Action::PromptSelectWordRight => t!("action.prompt_select_word_right"),
            Action::PromptSelectAll => t!("action.prompt_select_all"),
            Action::FileBrowserToggleHidden => t!("action.file_browser_toggle_hidden"),
            Action::FileBrowserToggleDetectEncoding => {
                t!("action.file_browser_toggle_detect_encoding")
            }
            Action::PopupSelectNext => t!("action.popup_select_next"),
            Action::PopupSelectPrev => t!("action.popup_select_prev"),
            Action::PopupPageUp => t!("action.popup_page_up"),
            Action::PopupPageDown => t!("action.popup_page_down"),
            Action::PopupConfirm => t!("action.popup_confirm"),
            Action::PopupCancel => t!("action.popup_cancel"),
            Action::PopupFocus => t!("action.popup_focus"),
            Action::CompletionAccept => t!("action.completion_accept"),
            Action::CompletionDismiss => t!("action.completion_dismiss"),
            Action::ToggleFileExplorer => t!("action.toggle_file_explorer"),
            Action::ToggleFileExplorerSide => t!("action.toggle_file_explorer_side"),
            Action::ToggleMenuBar => t!("action.toggle_menu_bar"),
            Action::ToggleTabBar => t!("action.toggle_tab_bar"),
            Action::ToggleStatusBar => t!("action.toggle_status_bar"),
            Action::TogglePromptLine => t!("action.toggle_prompt_line"),
            Action::ToggleVerticalScrollbar => t!("action.toggle_vertical_scrollbar"),
            Action::ToggleHorizontalScrollbar => t!("action.toggle_horizontal_scrollbar"),
            Action::FocusFileExplorer => t!("action.focus_file_explorer"),
            Action::FocusEditor => t!("action.focus_editor"),
            Action::ToggleDockFocus => t!("action.toggle_dock_focus"),
            Action::FocusNextSidebarSection => t!("action.focus_next_sidebar_section"),
            Action::FocusPrevSidebarSection => t!("action.focus_prev_sidebar_section"),
            Action::FileExplorerUp => t!("action.file_explorer_up"),
            Action::FileExplorerDown => t!("action.file_explorer_down"),
            Action::FileExplorerPageUp => t!("action.file_explorer_page_up"),
            Action::FileExplorerPageDown => t!("action.file_explorer_page_down"),
            Action::FileExplorerExpand => t!("action.file_explorer_expand"),
            Action::FileExplorerCollapse => t!("action.file_explorer_collapse"),
            Action::FileExplorerOpen => t!("action.file_explorer_open"),
            Action::FileExplorerRefresh => t!("action.file_explorer_refresh"),
            Action::FileExplorerNewFile => t!("action.file_explorer_new_file"),
            Action::FileExplorerNewDirectory => t!("action.file_explorer_new_directory"),
            Action::FileExplorerDelete => t!("action.file_explorer_delete"),
            Action::FileExplorerRename => t!("action.file_explorer_rename"),
            Action::FileExplorerToggleHidden => t!("action.file_explorer_toggle_hidden"),
            Action::FileExplorerToggleGitignored => t!("action.file_explorer_toggle_gitignored"),
            Action::FileExplorerSearchClear => t!("action.file_explorer_search_clear"),
            Action::FileExplorerSearchBackspace => t!("action.file_explorer_search_backspace"),
            Action::FileExplorerCopy => t!("action.file_explorer_copy"),
            Action::FileExplorerCut => t!("action.file_explorer_cut"),
            Action::FileExplorerPaste => t!("action.file_explorer_paste"),
            Action::FileExplorerDuplicate => t!("action.file_explorer_duplicate"),
            Action::FileExplorerCopyFullPath => t!("action.file_explorer_copy_full_path"),
            Action::FileExplorerCopyRelativePath => t!("action.file_explorer_copy_relative_path"),
            Action::FileExplorerExtendSelectionUp => t!("action.file_explorer_extend_selection_up"),
            Action::FileExplorerExtendSelectionDown => {
                t!("action.file_explorer_extend_selection_down")
            }
            Action::FileExplorerToggleSelect => t!("action.file_explorer_toggle_select"),
            Action::FileExplorerSelectAll => t!("action.file_explorer_select_all"),
            Action::LspCompletion => t!("action.lsp_completion"),
            Action::LspGotoDefinition => t!("action.lsp_goto_definition"),
            Action::LspReferences => t!("action.lsp_references"),
            Action::LspImplementation => t!("action.lsp_implementation"),
            Action::LspRename => t!("action.lsp_rename"),
            Action::LspHover => t!("action.lsp_hover"),
            Action::LspSignatureHelp => t!("action.lsp_signature_help"),
            Action::LspCodeActions => t!("action.lsp_code_actions"),
            Action::LspRestart => t!("action.lsp_restart"),
            Action::LspStop => t!("action.lsp_stop"),
            Action::LspToggleForBuffer => t!("action.lsp_toggle_for_buffer"),
            Action::ToggleInlayHints => t!("action.toggle_inlay_hints"),
            Action::ToggleMouseHover => t!("action.toggle_mouse_hover"),
            Action::ToggleLineNumbers => t!("action.toggle_line_numbers"),
            Action::ToggleLineNumbersCurrentBuffer => {
                t!("action.toggle_line_numbers_current_buffer")
            }
            Action::ToggleLineWrapCurrentBuffer => t!("action.toggle_line_wrap_current_buffer"),
            Action::ToggleVirtualSpaceCurrentBuffer => {
                t!("action.toggle_virtual_space_current_buffer")
            }
            Action::ToggleIndentationGuideCurrentBuffer => {
                t!("action.toggle_indentation_guide_current_buffer")
            }
            Action::ToggleFoldIndicatorsCurrentBuffer => {
                t!("action.toggle_fold_indicators_current_buffer")
            }
            Action::ToggleCurrentLineHighlightCurrentBuffer => {
                t!("action.toggle_current_line_highlight_current_buffer")
            }
            Action::ToggleOccurrenceHighlightCurrentBuffer => {
                t!("action.toggle_occurrence_highlight_current_buffer")
            }
            Action::TriggerWaveAnimation => t!("action.trigger_wave_animation"),
            Action::ToggleScrollSync => t!("action.toggle_scroll_sync"),
            Action::ToggleMouseCapture => t!("action.toggle_mouse_capture"),
            Action::ToggleDebugHighlights => t!("action.toggle_debug_highlights"),
            Action::SetBackground => t!("action.set_background"),
            Action::SetBackgroundBlend => t!("action.set_background_blend"),
            Action::AddRuler => t!("action.add_ruler"),
            Action::RemoveRuler => t!("action.remove_ruler"),
            Action::SetTabSize => t!("action.set_tab_size"),
            Action::SetLineEnding => t!("action.set_line_ending"),
            Action::SetEncoding => t!("action.set_encoding"),
            Action::ReloadWithEncoding => t!("action.reload_with_encoding"),
            Action::SetLanguage => t!("action.set_language"),
            Action::ToggleIndentationStyle => t!("action.toggle_indentation_style"),
            Action::ToggleTabIndicators => t!("action.toggle_tab_indicators"),
            Action::ToggleWhitespaceIndicators => t!("action.toggle_whitespace_indicators"),
            Action::ResetBufferSettings => t!("action.reset_buffer_settings"),
            Action::DumpConfig => t!("action.dump_config"),
            Action::DumpUiTree => t!("action.dump_ui_tree"),
            Action::RedrawScreen => t!("action.redraw_screen"),
            Action::Search => t!("action.search"),
            Action::FindInSelection => t!("action.find_in_selection"),
            Action::FindNext => t!("action.find_next"),
            Action::FindPrevious => t!("action.find_previous"),
            Action::FindSelectionNext => t!("action.find_selection_next"),
            Action::FindSelectionPrevious => t!("action.find_selection_previous"),
            Action::ClearSearch => t!("action.clear_search"),
            Action::Replace => t!("action.replace"),
            Action::QueryReplace => t!("action.query_replace"),
            Action::MenuActivate => t!("action.menu_activate"),
            Action::MenuClose => t!("action.menu_close"),
            Action::MenuLeft => t!("action.menu_left"),
            Action::MenuRight => t!("action.menu_right"),
            Action::MenuUp => t!("action.menu_up"),
            Action::MenuDown => t!("action.menu_down"),
            Action::MenuExecute => t!("action.menu_execute"),
            Action::MenuOpen(name) => t!("action.menu_open", name = name),
            Action::SwitchKeybindingMap(map) => t!("action.switch_keybinding_map", map = map),
            Action::PluginAction(name) => t!("action.plugin_action", name = name),
            Action::ScrollTabsLeft => t!("action.scroll_tabs_left"),
            Action::ScrollTabsRight => t!("action.scroll_tabs_right"),
            Action::SelectTheme => t!("action.select_theme"),
            Action::SelectKeybindingMap => t!("action.select_keybinding_map"),
            Action::SelectCursorStyle => t!("action.select_cursor_style"),
            Action::SelectLocale => t!("action.select_locale"),
            Action::SwitchToPreviousTab => t!("action.switch_to_previous_tab"),
            Action::SwitchToTabByName => t!("action.switch_to_tab_by_name"),
            Action::OpenTerminal => t!("action.open_terminal"),
            Action::OpenTerminalRight => t!("action.open_terminal_right"),
            Action::OpenTerminalBelow => t!("action.open_terminal_below"),
            Action::CloseTerminal => t!("action.close_terminal"),
            Action::RestartTerminal => t!("action.restart_terminal"),
            Action::FocusTerminal => t!("action.focus_terminal"),
            Action::TerminalEscape => t!("action.terminal_escape"),
            Action::ToggleKeyboardCapture => t!("action.toggle_keyboard_capture"),
            Action::TerminalPaste => t!("action.terminal_paste"),
            Action::SendSelectionToTerminal => t!("action.send_selection_to_terminal"),
            Action::OpenSettings => t!("action.open_settings"),
            Action::CloseSettings => t!("action.close_settings"),
            Action::SettingsSave => t!("action.settings_save"),
            Action::SettingsReset => t!("action.settings_reset"),
            Action::SettingsToggleFocus => t!("action.settings_toggle_focus"),
            Action::SettingsActivate => t!("action.settings_activate"),
            Action::SettingsSearch => t!("action.settings_search"),
            Action::SettingsHelp => t!("action.settings_help"),
            Action::SettingsIncrement => t!("action.settings_increment"),
            Action::SettingsDecrement => t!("action.settings_decrement"),
            Action::SettingsInherit => t!("action.settings_inherit"),
            Action::ShellCommand => t!("action.shell_command"),
            Action::ShellCommandReplace => t!("action.shell_command_replace"),
            Action::ToUpperCase => t!("action.to_uppercase"),
            Action::ToLowerCase => t!("action.to_lowercase"),
            Action::ToggleCase => t!("action.to_uppercase"),
            Action::SortLines => t!("action.sort_lines"),
            Action::CalibrateInput => t!("action.calibrate_input"),
            Action::EventDebug => t!("action.event_debug"),
            Action::SuspendProcess => t!("action.suspend_process"),
            Action::LoadPluginFromBuffer => "Load Plugin from Buffer".into(),
            Action::InitReload => "Reload init.ts".into(),
            Action::InitEdit => "Edit init.ts".into(),
            Action::InitCheck => "Check init.ts".into(),
            Action::OpenKeybindingEditor => "Keybinding Editor".into(),
            Action::CompositeNextHunk => t!("action.composite_next_hunk"),
            Action::CompositePrevHunk => t!("action.composite_prev_hunk"),
            Action::WorkspaceTrustTrust => t!("action.workspace_trust_trust"),
            Action::WorkspaceTrustRestrict => t!("action.workspace_trust_restrict"),
            Action::WorkspaceTrustBlock => t!("action.workspace_trust_block"),
            Action::WorkspaceTrustPrompt => t!("action.workspace_trust_prompt"),
            Action::None => t!("action.none"),
        }
        .to_string()
    }

    /// Public wrapper for parse_key (for keybinding editor)
    pub fn parse_key_public(key: &str) -> Option<KeyCode> {
        Self::parse_key(key)
    }

    /// Public wrapper for parse_modifiers (for keybinding editor)
    pub fn parse_modifiers_public(modifiers: &[String]) -> KeyModifiers {
        Self::parse_modifiers(modifiers)
    }

    /// Format an action name string as a human-readable description.
    /// Used by the keybinding editor to display action names without needing
    /// a full Action enum parse.
    pub fn format_action_from_str(action_name: &str) -> String {
        Self::format_action_from_str_with_args(action_name, &std::collections::HashMap::new())
    }

    /// Like `format_action_from_str` but uses the provided args so parameterised
    /// actions (e.g. `menu_open` with `{"name": "File"}`) produce distinct,
    /// informative descriptions instead of a generic fallback.
    pub fn format_action_from_str_with_args(
        action_name: &str,
        args: &std::collections::HashMap<String, serde_json::Value>,
    ) -> String {
        // Try to parse as Action enum first
        if let Some(action) = Action::from_str(action_name, args) {
            Self::format_action(&action)
        } else {
            // Fallback: convert snake_case to Title Case
            action_name
                .split('_')
                .map(|word| {
                    let mut chars = word.chars();
                    match chars.next() {
                        Some(c) => {
                            let upper: String = c.to_uppercase().collect();
                            format!("{}{}", upper, chars.as_str())
                        }
                        None => String::new(),
                    }
                })
                .collect::<Vec<_>>()
                .join(" ")
        }
    }

    /// Return a sorted list of all valid action name strings.
    /// Delegates to `Action::all_action_names()` which is generated by the
    /// `define_action_str_mapping!` macro (same source of truth as `Action::from_str`).
    pub fn all_action_names() -> Vec<String> {
        Action::all_action_names()
    }

    /// Get the keybinding string for an action in a specific context
    /// Returns the first keybinding found (prioritizing custom bindings over defaults)
    /// When multiple keybindings exist for the same action, prefers canonical keys over
    /// terminal equivalents (e.g., "Space" over "@")
    /// Returns None if no binding is found
    pub fn get_keybinding_for_action(
        &self,
        action: &Action,
        context: KeyContext,
    ) -> Option<String> {
        self.get_keybinding_event_for_action(action, context)
            .map(|(k, m)| format_keybinding(&k, &m))
    }

    /// Raw-event counterpart to `get_keybinding_for_action`: returns the
    /// `(KeyCode, KeyModifiers)` pair bound to `action` in `context` — or
    /// falls through to the same Normal-context chain the string version
    /// does — so callers (notably tests simulating user input) can feed
    /// the bound key through the editor's key dispatcher without
    /// hardcoding a default that a rebind would invalidate.
    pub fn get_keybinding_event_for_action(
        &self,
        action: &Action,
        context: KeyContext,
    ) -> Option<(KeyCode, KeyModifiers)> {
        // Helper to collect all matching keybindings from a map and pick the best one
        fn find_best_keybinding(
            bindings: &HashMap<(KeyCode, KeyModifiers), Action>,
            action: &Action,
        ) -> Option<(KeyCode, KeyModifiers)> {
            let matches: Vec<_> = bindings
                .iter()
                .filter(|(_, a)| *a == action)
                .map(|((k, m), _)| (*k, *m))
                .collect();

            if matches.is_empty() {
                return None;
            }

            // Sort to prefer canonical keys over terminal equivalents
            // Terminal equivalents like '@' (for space), '7' (for '/'), etc. should be deprioritized
            let mut sorted = matches;
            sorted.sort_by(|(k1, m1), (k2, m2)| {
                let score1 = keybinding_priority_score(k1);
                let score2 = keybinding_priority_score(k2);
                // Lower score = higher priority
                match score1.cmp(&score2) {
                    std::cmp::Ordering::Equal => {
                        // Tie-break by formatted string for full determinism
                        let s1 = format_keybinding(k1, m1);
                        let s2 = format_keybinding(k2, m2);
                        s1.cmp(&s2)
                    }
                    other => other,
                }
            });

            sorted.into_iter().next()
        }

        // Check custom bindings first (higher priority)
        if let Some(context_bindings) = self.bindings.get(&context) {
            if let Some(hit) = find_best_keybinding(context_bindings, action) {
                return Some(hit);
            }
        }

        // Check default bindings for this context
        if let Some(context_bindings) = self.default_bindings.get(&context) {
            if let Some(hit) = find_best_keybinding(context_bindings, action) {
                return Some(hit);
            }
        }

        // For certain contexts, also check Normal context for fallthrough actions
        if context != KeyContext::Normal
            && (context.allows_normal_fallthrough()
                || Self::is_application_wide_action(action)
                || (context.allows_ui_fallthrough() && Self::is_ui_fallthrough_action(action)))
        {
            // Check custom normal bindings
            if let Some(normal_bindings) = self.bindings.get(&KeyContext::Normal) {
                if let Some(hit) = find_best_keybinding(normal_bindings, action) {
                    return Some(hit);
                }
            }

            // Check default normal bindings
            if let Some(normal_bindings) = self.default_bindings.get(&KeyContext::Normal) {
                if let Some(hit) = find_best_keybinding(normal_bindings, action) {
                    return Some(hit);
                }
            }
        }

        None
    }

    /// Reload bindings from config (for hot reload)
    pub fn reload(&mut self, config: &Config) {
        self.bindings.clear();
        for binding in &config.keybindings {
            if let Some(key_code) = Self::parse_key(&binding.key) {
                let modifiers = Self::parse_modifiers(&binding.modifiers);
                if let Some(action) = Action::from_str(&binding.action, &binding.args) {
                    // Determine context from "when" clause
                    let context = if let Some(ref when) = binding.when {
                        KeyContext::from_when_clause(when).unwrap_or(KeyContext::Normal)
                    } else {
                        KeyContext::Normal
                    };

                    self.bindings
                        .entry(context)
                        .or_default()
                        .insert((key_code, modifiers), action);
                }
            }
        }
    }
}

/// The contexts whose labels `getKeybindingLabel` answers for built-in
/// actions.
pub const LABEL_CONTEXTS: [KeyContext; 9] = [
    KeyContext::Normal,
    KeyContext::Prompt,
    KeyContext::Popup,
    KeyContext::Completion,
    KeyContext::FileExplorer,
    KeyContext::Menu,
    KeyContext::Terminal,
    KeyContext::Settings,
    KeyContext::CompositeBuffer,
];

impl KeybindingResolver {
    /// Every bound action's label in each of [`LABEL_CONTEXTS`], as
    /// `(action, context's when-clause, label)` (e.g. `("cycle_live_grep_provider",
    /// "prompt", "Alt+P")`): built-in actions plus any plugin actions that are
    /// actually bound (e.g. the Universal Search scope toggles
    /// `live_grep_toggle_*`), so `getKeybindingLabel` can resolve a plugin
    /// control's accelerator. The editor's plugin snapshot and the workspace
    /// server's `keymap.get` (for the web client's plugins) both read this.
    pub fn action_labels(&self) -> Vec<(String, String, String)> {
        let resolver = self;
        let plugin_action_names = resolver.bound_plugin_action_names();
        let action_names = Action::all_action_names()
            .into_iter()
            .chain(plugin_action_names);
        let mut out = Vec::new();
        for action_name in action_names {
            for ctx in &LABEL_CONTEXTS {
                if let Some(label) = resolver.find_keybinding_for_action(&action_name, ctx.clone())
                {
                    out.push((action_name.clone(), ctx.to_when_clause(), label));
                }
            }
        }
        out
    }

    /// The key to show for each action bound in a plugin's mode, as
    /// `(mode, action name, label)`, for every mode a plugin (`defineMode`)
    /// or the user (`"when": "mode:<name>"`) binds keys in: the key that
    /// pressing runs it there ([`Self::effective_keybinding_for_actions`]),
    /// so the user's own binding is shown over the plugin's, and an action
    /// the user unbound shows none.
    pub fn mode_action_labels(&self) -> Vec<(String, String, String)> {
        let mut modes: std::collections::BTreeMap<String, Vec<Action>> =
            std::collections::BTreeMap::new();
        let singles = [&self.plugin_defaults, &self.bindings]
            .into_iter()
            .flat_map(|m| {
                m.iter()
                    .map(|(c, keys)| (c, keys.values().collect::<Vec<_>>()))
            });
        let chords = [&self.plugin_chord_defaults, &self.chord_bindings]
            .into_iter()
            .flat_map(|m| {
                m.iter()
                    .map(|(c, seqs)| (c, seqs.values().collect::<Vec<_>>()))
            });
        for (context, actions) in singles.chain(chords) {
            let KeyContext::Mode(name) = context else {
                continue;
            };
            let bound = modes.entry(name.clone()).or_default();
            for action in actions {
                if !bound.contains(action) {
                    bound.push(action.clone());
                }
            }
        }
        let mut out = Vec::new();
        for (name, actions) in modes {
            for action in actions {
                let context = KeyContext::Mode(name.clone());
                if let Some(label) =
                    self.effective_keybinding_for_actions(std::slice::from_ref(&action), context)
                {
                    out.push((name.clone(), action.to_action_str(), label));
                }
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {

    #[test]
    fn a_compact_entry_binds_what_its_split_field_equivalent_binds() {
        fn resolver_for(b: crate::config::Keybinding) -> KeybindingResolver {
            let mut config = crate::config::Config::default();
            config.keybindings.push(b);
            KeybindingResolver::new(&config)
        }
        fn entry(action: &str) -> crate::config::Keybinding {
            crate::config::Keybinding {
                key: String::new(),
                modifiers: Vec::new(),
                keys: Vec::new(),
                chord: String::new(),
                action: action.to_string(),
                args: std::collections::HashMap::new(),
                when: Some("normal".to_string()),
            }
        }
        let compact = resolver_for(crate::config::Keybinding {
            chord: "C-S-Left".into(),
            ..entry("save")
        });
        let split = resolver_for(crate::config::Keybinding {
            key: "left".into(),
            modifiers: vec!["ctrl".into(), "shift".into()],
            ..entry("save")
        });
        let ev = KeyEvent::new(KeyCode::Left, KeyModifiers::CONTROL | KeyModifiers::SHIFT);
        assert_eq!(compact.resolve(&ev, KeyContext::Normal), Action::Save);
        assert_eq!(
            compact.resolve(&ev, KeyContext::Normal),
            split.resolve(&ev, KeyContext::Normal)
        );

        let press = |k: &str, m: Vec<String>| crate::config::KeyPress {
            key: k.to_string(),
            modifiers: m,
        };
        let compact = resolver_for(crate::config::Keybinding {
            chord: "C-x C-s".into(),
            ..entry("save")
        });
        let split = resolver_for(crate::config::Keybinding {
            keys: vec![
                press("x", vec!["ctrl".into()]),
                press("s", vec!["ctrl".into()]),
            ],
            ..entry("save")
        });
        let ctrl_x = KeyEvent::new(KeyCode::Char('x'), KeyModifiers::CONTROL);
        let ctrl_s = KeyEvent::new(KeyCode::Char('s'), KeyModifiers::CONTROL);
        for r in [&compact, &split] {
            assert_eq!(
                r.resolve_chord(&[], &ctrl_x, KeyContext::Normal),
                ChordResolution::Partial
            );
            assert_eq!(
                r.resolve_chord(
                    &[(KeyCode::Char('x'), KeyModifiers::CONTROL)],
                    &ctrl_s,
                    KeyContext::Normal
                ),
                ChordResolution::Complete(Action::Save)
            );
        }
    }

    #[test]
    fn a_compact_entry_binds_keys_the_split_fields_cannot_spell() {
        fn bound(chord: &str) -> Option<(KeyCode, KeyModifiers)> {
            let mut config = crate::config::Config::default();
            config.keybindings.push(crate::config::Keybinding {
                key: String::new(),
                modifiers: Vec::new(),
                keys: Vec::new(),
                chord: chord.to_string(),
                action: "save".to_string(),
                args: std::collections::HashMap::new(),
                when: Some("mode:compact".to_string()),
            });
            let r = KeybindingResolver::new(&config);
            let ctx = KeyContext::Mode("compact".to_string());
            let expected = parse_key_press(chord).expect("the test names a real key");
            r.explicit_binding(&KeyEvent::new(expected.code(), expected.mods()), &ctx)
                .map(|_| (expected.code(), expected.mods()))
        }
        for chord in ["Meta-s", "H-s", "kp_begin", "C-kp_begin"] {
            let key = parse_key_press(chord).expect("names a real key");
            assert_eq!(
                bound(chord),
                Some((key.code(), key.mods())),
                "{chord:?} did not bind the key it names"
            );
        }
        // `Meta-s` must leave plain `s` unbound.
        let mut config = crate::config::Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: String::new(),
            modifiers: Vec::new(),
            keys: Vec::new(),
            chord: "Meta-s".into(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("mode:compact".to_string()),
        });
        let r = KeybindingResolver::new(&config);
        assert_eq!(
            r.explicit_binding(
                &KeyEvent::new(KeyCode::Char('s'), KeyModifiers::NONE),
                &KeyContext::Mode("compact".to_string())
            ),
            None,
            "the Meta modifier was dropped and bound bare `s`"
        );
    }

    /// In a mode context of its own, where nothing else is bound.
    #[test]
    fn the_split_fields_take_precedence_over_the_compact_form() {
        let mut config = crate::config::Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "left".into(),
            modifiers: Vec::new(),
            keys: Vec::new(),
            chord: "C-S-Right".into(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("mode:precedence".to_string()),
        });
        let r = KeybindingResolver::new(&config);
        let ctx = KeyContext::Mode("precedence".to_string());
        assert_eq!(
            r.explicit_binding(&KeyEvent::new(KeyCode::Left, KeyModifiers::NONE), &ctx),
            Some(Action::Save),
            "the split fields are what bound"
        );
        assert_eq!(
            r.explicit_binding(
                &KeyEvent::new(KeyCode::Right, KeyModifiers::CONTROL | KeyModifiers::SHIFT),
                &ctx
            ),
            None,
            "and the compact field was ignored, not also applied"
        );
    }

    #[test]
    fn the_compact_form_and_the_split_fields_name_the_same_keys() {
        let modifier_sets: &[(&[&str], &str)] = &[
            (&[], ""),
            (&["ctrl"], "C-"),
            (&["shift"], "S-"),
            (&["alt"], "M-"),
            (&["ctrl", "shift"], "C-S-"),
        ];
        for entry in NAMED_KEYS.iter().chain(PUNCTUATION_KEYS) {
            for name in entry.names {
                for (mod_names, prefix) in modifier_sets {
                    let owned: Vec<String> = mod_names.iter().map(|m| m.to_string()).collect();
                    let code = KeybindingResolver::parse_key_public(name)
                        .unwrap_or_else(|| panic!("{name:?} did not parse as a config key"));
                    let mods = KeybindingResolver::parse_modifiers_public(&owned);
                    assert_eq!(
                        parse_key_press(&format!("{prefix}{name}")),
                        Some(Key::new(code, mods)),
                        "{prefix}{name} vs the split fields"
                    );
                }
            }
        }
    }

    #[test]
    fn the_terminal_only_families_resolve_through_the_one_parser() {
        for name in ["kp_begin", "kp_enter", "kp_0"] {
            assert!(
                parse_key_press(name).is_some(),
                "{name:?} did not resolve through parse_key_seq"
            );
            assert_eq!(
                parse_key_press(name).map(|k| k.code()),
                key_name_to_code(name),
                "{name:?} disagreed with the resolver's own lookup"
            );
        }
        assert_eq!(
            parse_key_press("C-kp_begin").map(|k| k.mods()),
            Some(KeyModifiers::CONTROL)
        );
    }

    #[test]
    fn a_binding_string_is_one_press_or_a_sequence() {
        for single in ["g", "C-f", "M-o", "F", "?", "Esc", "BackTab"] {
            let seq = parse_key_seq(single).unwrap_or_else(|| panic!("{single:?}"));
            assert!(seq.single().is_some(), "{single:?} should be one press");
        }
        for chord in ["g g", "z z", "z a", "C-x C-s"] {
            let seq = parse_key_seq(chord).unwrap_or_else(|| panic!("{chord:?}"));
            assert_eq!(seq.single(), None, "{chord:?} should be a sequence");
            assert_eq!(seq.keys().len(), 2, "{chord:?}");
        }
    }
    use super::*;

    #[test]
    fn test_parse_key() {
        assert_eq!(KeybindingResolver::parse_key("enter"), Some(KeyCode::Enter));
        assert_eq!(
            KeybindingResolver::parse_key("backspace"),
            Some(KeyCode::Backspace)
        );
        assert_eq!(KeybindingResolver::parse_key("tab"), Some(KeyCode::Tab));
        assert_eq!(
            KeybindingResolver::parse_key("backtab"),
            Some(KeyCode::BackTab)
        );
        assert_eq!(
            KeybindingResolver::parse_key("BackTab"),
            Some(KeyCode::BackTab)
        );
        assert_eq!(KeybindingResolver::parse_key("a"), Some(KeyCode::Char('a')));
        assert_eq!(KeybindingResolver::parse_key("ü"), Some(KeyCode::Char('ü')));
        assert_eq!(KeybindingResolver::parse_key("ö"), Some(KeyCode::Char('ö')));
        assert_eq!(KeybindingResolver::parse_key("ä"), Some(KeyCode::Char('ä')));
        assert_eq!(KeybindingResolver::parse_key("Ü"), Some(KeyCode::Char('ü')));
        assert_eq!(KeybindingResolver::parse_key("ab"), None);
    }

    /// A non-ASCII key must register from config, not merely parse: German
    /// layouts bind Ctrl+ü, and the byte-length check dropped it at load.
    #[test]
    fn test_umlaut_key_from_config_resolves() {
        let mut config = Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "ü".to_string(),
            modifiers: vec!["ctrl".to_string()],
            keys: Vec::new(),
            chord: String::new(),
            action: "lsp_hover".to_string(),
            args: HashMap::new(),
            when: Some("normal".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);
        let event = KeyEvent::new(KeyCode::Char('ü'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&event, KeyContext::Normal),
            Action::LspHover,
            "Ctrl+ü from config must resolve after parse_key accepts a Unicode scalar"
        );
    }

    /// Issue #1128: the reporter wrote `"key": "asterisk"` (the X11
    /// keysym spelling) and got a binding that did nothing. Symbolic
    /// punctuation names parse to the character they name, alongside the
    /// single-character spelling that remains canonical, and the keypad
    /// aliases land on the same characters their key transmits.
    #[test]
    fn test_parse_key_symbolic_names() {
        for (name, ch) in [
            ("asterisk", '*'),
            ("kp_multiply", '*'),
            ("plus", '+'),
            ("minus", '-'),
            ("kp_subtract", '-'),
            ("slash", '/'),
            ("backslash", '\\'),
            ("period", '.'),
            ("comma", ','),
            ("underscore", '_'),
            ("quotedbl", '"'),
            ("grave", '`'),
            ("bracketleft", '['),
            ("bracketright", ']'),
        ] {
            assert_eq!(
                KeybindingResolver::parse_key(name),
                Some(KeyCode::Char(ch)),
                "key name {name:?}"
            );
        }
        // Case-insensitive, like every other name in the table.
        assert_eq!(
            KeybindingResolver::parse_key("Asterisk"),
            Some(KeyCode::Char('*'))
        );
        // The single-character spelling still wins where the two overlap,
        // and unrelated names are still rejected.
        assert_eq!(KeybindingResolver::parse_key("*"), Some(KeyCode::Char('*')));
        assert_eq!(KeybindingResolver::parse_key("asterix"), None);
        // A single non-ASCII character is one key name, not two bytes'
        // worth of nothing.
        assert_eq!(KeybindingResolver::parse_key("é"), Some(KeyCode::Char('é')));
        assert_eq!(KeybindingResolver::parse_key("ñ"), Some(KeyCode::Char('ñ')));
    }

    /// The end of the same issue: a config entry spelled with a symbolic
    /// name must actually register, not merely parse.
    #[test]
    fn test_symbolic_key_name_binds_from_config() {
        let mut config = Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "asterisk".to_string(),
            modifiers: vec!["ctrl".to_string()],
            keys: Vec::new(),
            chord: String::new(),
            action: "duplicate_line".to_string(),
            args: HashMap::new(),
            when: None,
        });
        let resolver = KeybindingResolver::new(&config);
        let event = KeyEvent::new(KeyCode::Char('*'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&event, KeyContext::Normal),
            Action::DuplicateLine
        );
    }

    /// A keypad name binds the key the terminal actually sends.
    ///
    /// `kp_enter` is the headline gap issue #1128 left open: the name parsed
    /// as nothing, so the entry was dropped at load and the binding silently
    /// did nothing. It resolves on `Enter`, because that is what a terminal
    /// reports the keypad's Enter as — the aliasing the docs spell out.
    #[test]
    fn keypad_name_binds_from_config() {
        let mut config = Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "kp_enter".to_string(),
            modifiers: vec!["ctrl".to_string()],
            keys: Vec::new(),
            chord: String::new(),
            action: "duplicate_line".to_string(),
            args: HashMap::new(),
            when: None,
        });
        config.keybindings.push(crate::config::Keybinding {
            key: "kp_begin".to_string(),
            modifiers: Vec::new(),
            keys: Vec::new(),
            chord: String::new(),
            action: "select_all".to_string(),
            args: HashMap::new(),
            when: None,
        });
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve(
                &KeyEvent::new(KeyCode::Enter, KeyModifiers::CONTROL),
                KeyContext::Normal
            ),
            Action::DuplicateLine
        );
        // The one keypad key that is not an alias resolves on its own code.
        assert_eq!(
            resolver.resolve(
                &KeyEvent::new(KeyCode::KeypadBegin, KeyModifiers::empty()),
                KeyContext::Normal
            ),
            Action::SelectAll
        );
    }

    #[test]
    fn test_parse_modifiers() {
        let mods = vec!["ctrl".to_string()];
        assert_eq!(
            KeybindingResolver::parse_modifiers(&mods),
            KeyModifiers::CONTROL
        );

        let mods = vec!["ctrl".to_string(), "shift".to_string()];
        assert_eq!(
            KeybindingResolver::parse_modifiers(&mods),
            KeyModifiers::CONTROL | KeyModifiers::SHIFT
        );
    }

    #[test]
    fn test_format_action_from_str_distinguishes_menu_open_by_name() {
        // Regression test for #1407: all menu_open bindings used to render with
        // the identical "Menu Open" fallback because the args weren't considered.
        let mut file_args = HashMap::new();
        file_args.insert(
            "name".to_string(),
            serde_json::Value::String("File".to_string()),
        );
        let mut edit_args = HashMap::new();
        edit_args.insert(
            "name".to_string(),
            serde_json::Value::String("Edit".to_string()),
        );

        let file_display =
            KeybindingResolver::format_action_from_str_with_args("menu_open", &file_args);
        let edit_display =
            KeybindingResolver::format_action_from_str_with_args("menu_open", &edit_args);
        let no_args_display = KeybindingResolver::format_action_from_str("menu_open");

        assert_ne!(
            file_display, edit_display,
            "menu_open with different names should produce different descriptions"
        );
        assert!(
            file_display.contains("File"),
            "expected the File menu description to contain \"File\", got {file_display:?}"
        );
        assert!(
            edit_display.contains("Edit"),
            "expected the Edit menu description to contain \"Edit\", got {edit_display:?}"
        );
        // Without args the parameterised action can't be reconstructed, so the
        // generic fallback is used — which is the bug this fix routes around
        // whenever callers have the args available.
        assert_eq!(no_args_display, "Menu Open");
    }

    #[test]
    fn test_format_action_word_end_actions_are_localized() {
        // Regression test for #1878: `action.move_word_end` and
        // `action.select_word_end` were referenced via `t!()` from
        // `format_action` but missing from every locale file, so the
        // Keyboard Shortcuts menu rendered the raw key as the description.
        crate::i18n::set_locale("en");

        let move_desc = KeybindingResolver::format_action(&Action::MoveWordEnd);
        assert_ne!(
            move_desc, "action.move_word_end",
            "MoveWordEnd should resolve to a translated description"
        );
        let select_desc = KeybindingResolver::format_action(&Action::SelectWordEnd);
        assert_ne!(
            select_desc, "action.select_word_end",
            "SelectWordEnd should resolve to a translated description"
        );

        // Vim aliases share the same translation keys.
        assert_eq!(
            KeybindingResolver::format_action(&Action::ViMoveWordEnd),
            move_desc,
        );
        assert_eq!(
            KeybindingResolver::format_action(&Action::ViSelectWordEnd),
            select_desc,
        );
    }

    #[test]
    fn test_qualify_and_unqualify_roundtrip_menu_open() {
        let mut args = HashMap::new();
        args.insert(
            "name".to_string(),
            serde_json::Value::String("File".to_string()),
        );

        let qualified = Action::qualify_action("menu_open", &args);
        assert_eq!(qualified, "menu_open:File");

        let (bare, parsed_args) = Action::unqualify_action(&qualified);
        assert_eq!(bare, "menu_open");
        assert_eq!(
            parsed_args.get("name").and_then(|v| v.as_str()),
            Some("File")
        );
    }

    #[test]
    fn test_qualify_action_passthrough_for_unparameterised() {
        // Non-parameterised actions should round-trip as-is, with no suffix.
        let args = HashMap::new();
        assert_eq!(Action::qualify_action("save", &args), "save");
        let (bare, parsed) = Action::unqualify_action("save");
        assert_eq!(bare, "save");
        assert!(parsed.is_empty());
    }

    #[test]
    fn test_qualify_action_no_suffix_when_arg_missing() {
        // A parameterised action without its variant arg keeps the bare form —
        // caller (the editor) treats this as "needs a variant picked".
        let args = HashMap::new();
        assert_eq!(Action::qualify_action("menu_open", &args), "menu_open");
    }

    #[test]
    fn test_unqualify_action_ignores_colon_on_unknown_action() {
        // Plugin action names aren't the variant-arg kind, so the colon must
        // not be treated as a variant separator.
        let (bare, parsed) = Action::unqualify_action("my_plugin:action_with:colons");
        assert_eq!(bare, "my_plugin:action_with:colons");
        assert!(parsed.is_empty());
    }

    #[test]
    fn test_to_qualified_action_str_for_menu_open() {
        let action = Action::MenuOpen("Edit".to_string());
        assert_eq!(action.to_qualified_action_str(), "menu_open:Edit");
    }

    /// Issue #1128: a keybinding whose key name doesn't parse is rejected —
    /// the entry must be dropped (binding nothing) while a `tracing::warn!`
    /// at load time names the key and action, and the rest of the config
    /// must still load. The warning itself is emitted by
    /// `warn_invalid_key`; here we assert the dropped-but-load-continues
    /// behavior.
    ///
    /// The names that started that issue — "asterisk" / "kp_multiply" —
    /// are no longer in this group: they parse now (see
    /// `test_parse_key_symbolic_names`). This test needs a name nothing
    /// claims, so it uses one.
    #[test]
    fn test_unknown_key_name_entry_is_dropped_but_load_continues() {
        let mut config = Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "no_such_key_name".to_string(),
            modifiers: vec!["ctrl".to_string()],
            keys: Vec::new(),
            chord: String::new(),
            action: "duplicate_line".to_string(),
            args: HashMap::new(),
            when: None,
        });
        // Same failure inside a chord sequence.
        config.keybindings.push(crate::config::Keybinding {
            key: String::new(),
            modifiers: Vec::new(),
            keys: vec![
                crate::config::KeyPress {
                    key: "x".to_string(),
                    modifiers: vec!["ctrl".to_string()],
                },
                crate::config::KeyPress {
                    key: "also_not_a_key".to_string(),
                    modifiers: Vec::new(),
                },
            ],
            chord: String::new(),
            action: "save".to_string(),
            args: HashMap::new(),
            when: None,
        });
        // A valid entry after the bad ones: loading must not abort mid-config.
        config.keybindings.push(crate::config::Keybinding {
            key: "f6".to_string(),
            modifiers: Vec::new(),
            keys: Vec::new(),
            chord: String::new(),
            action: "save".to_string(),
            args: HashMap::new(),
            when: None,
        });
        let resolver = KeybindingResolver::new(&config);

        // Only the valid entry produced custom bindings; both bad entries were
        // dropped rather than half-registered.
        let custom_single: usize = resolver.bindings.values().map(|m| m.len()).sum();
        assert_eq!(custom_single, 1, "bindings: {:?}", resolver.bindings);
        let custom_chords: usize = resolver.chord_bindings.values().map(|m| m.len()).sum();
        assert_eq!(custom_chords, 0, "chords: {:?}", resolver.chord_bindings);

        // The valid entry still resolves.
        let event = KeyEvent::new(KeyCode::F(6), KeyModifiers::empty());
        assert_eq!(resolver.resolve(&event, KeyContext::Normal), Action::Save);
    }

    #[test]
    fn test_resolve_basic() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        let event = KeyEvent::new(KeyCode::Left, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&event, KeyContext::Normal),
            Action::MoveLeft
        );

        let event = KeyEvent::new(KeyCode::Char('a'), KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&event, KeyContext::Normal),
            Action::InsertChar('a')
        );
    }

    /// Editor-global navigation actions (split nav, save, palette, …)
    /// must resolve when a plugin `Mode(_)` context is active, even
    /// though the mode itself doesn't bind those keys. Without this,
    /// focus inside a panel (search/replace, dashboard, git log, …)
    /// swallows `Alt+]`, `Ctrl+S`, `Ctrl+P`, etc. Regression guard for
    /// §18 of `docs/internal/search-replace-scope-replan-on-widgets.md`.
    #[test]
    fn test_panel_mode_passthrough_for_ui_actions() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);
        let mode_ctx = KeyContext::Mode("search-replace-list".to_string());

        // Alt+] is bound to next_split in the keymap (Normal context).
        let alt_close = KeyEvent::new(KeyCode::Char(']'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_close, mode_ctx.clone()),
            Action::NextSplit,
            "Alt+] should fall through to next_split inside a panel mode"
        );

        // Alt+[ → prev_split.
        let alt_open = KeyEvent::new(KeyCode::Char('['), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_open, mode_ctx.clone()),
            Action::PrevSplit,
            "Alt+[ should fall through to prev_split inside a panel mode"
        );

        // Ctrl+S is application-wide (covered by `is_application_wide_action`),
        // but also `is_ui_fallthrough_action`-true — verify the UI fallthrough
        // path doesn't accidentally exclude it.
        let ctrl_s = KeyEvent::new(KeyCode::Char('s'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&ctrl_s, mode_ctx.clone()),
            Action::Save,
            "Ctrl+S should still save while a panel mode is active"
        );

        // Editing actions on the source buffer must NOT pass through.
        // Ctrl+D (add cursor next match) is editor-only and absent from
        // `is_ui_fallthrough_action`.
        let ctrl_d = KeyEvent::new(KeyCode::Char('d'), KeyModifiers::CONTROL);
        assert_ne!(
            resolver.resolve(&ctrl_d, mode_ctx),
            Action::AddCursorNextMatch,
            "Ctrl+D (add cursor next match) must not pass through to a panel mode"
        );
    }

    #[test]
    fn test_shift_backspace_matches_backspace() {
        // Regression test for https://github.com/sinelaw/fresh/issues/1588
        // Shift+Backspace should resolve to the same action as plain Backspace
        // in every context where Backspace has a binding.
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        let backspace = KeyEvent::new(KeyCode::Backspace, KeyModifiers::empty());
        let shift_backspace = KeyEvent::new(KeyCode::Backspace, KeyModifiers::SHIFT);

        // Normal context: backspace deletes backward
        assert_eq!(
            resolver.resolve(&backspace, KeyContext::Normal),
            Action::DeleteBackward,
            "Backspace should resolve to DeleteBackward in Normal context"
        );
        assert_eq!(
            resolver.resolve(&shift_backspace, KeyContext::Normal),
            Action::DeleteBackward,
            "Shift+Backspace should resolve to DeleteBackward (same as Backspace) in Normal context"
        );

        // Prompt context: prompt_backspace
        assert_eq!(
            resolver.resolve(&backspace, KeyContext::Prompt),
            Action::PromptBackspace,
            "Backspace should resolve to PromptBackspace in Prompt context"
        );
        assert_eq!(
            resolver.resolve(&shift_backspace, KeyContext::Prompt),
            Action::PromptBackspace,
            "Shift+Backspace should resolve to PromptBackspace (same as Backspace) in Prompt context"
        );

        // FileExplorer context: file_explorer_search_backspace
        assert_eq!(
            resolver.resolve(&backspace, KeyContext::FileExplorer),
            Action::FileExplorerSearchBackspace,
            "Backspace should resolve to FileExplorerSearchBackspace in FileExplorer context"
        );
        assert_eq!(
            resolver.resolve(&shift_backspace, KeyContext::FileExplorer),
            Action::FileExplorerSearchBackspace,
            "Shift+Backspace should resolve to FileExplorerSearchBackspace (same as Backspace) in FileExplorer context"
        );
    }

    #[test]
    fn test_shift_letter_binding_works_without_terminal_shift_modifier() {
        // Regression test for https://github.com/sinelaw/fresh/issues/1899
        // Most terminals don't report the SHIFT modifier when sending an
        // uppercase letter — the case carries the shift information instead.
        // A binding defined as `Shift+P` (key=p, modifiers=[shift]) must
        // still trigger when the terminal sends `Char('P')` with no modifiers.
        let mut config = Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "p".to_string(),
            modifiers: vec!["shift".to_string()],
            keys: Vec::new(),
            chord: String::new(),
            action: "save".to_string(),
            args: HashMap::new(),
            when: Some("normal".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);

        // Case 1: kitty keyboard protocol — explicit SHIFT modifier alongside uppercase.
        let kitty_upper_shift = KeyEvent::new(KeyCode::Char('P'), KeyModifiers::SHIFT);
        assert_eq!(
            resolver.resolve(&kitty_upper_shift, KeyContext::Normal),
            Action::Save,
            "Char('P')+SHIFT should match Shift+P binding"
        );

        // Case 2: kitty protocol with lowercased char (caps lock or some terminals).
        let kitty_lower_shift = KeyEvent::new(KeyCode::Char('p'), KeyModifiers::SHIFT);
        assert_eq!(
            resolver.resolve(&kitty_lower_shift, KeyContext::Normal),
            Action::Save,
            "Char('p')+SHIFT should match Shift+P binding"
        );

        // Case 3: typical terminal without kitty protocol — uppercase only, no modifier.
        // This is the case that failed before the fix.
        let plain_upper = KeyEvent::new(KeyCode::Char('P'), KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&plain_upper, KeyContext::Normal),
            Action::Save,
            "Char('P') with no modifier should match Shift+P binding \
             (typical terminal behavior — case alone carries shift)"
        );
    }

    #[test]
    fn test_alt_shift_letter_binding_matches_across_terminal_encodings() {
        // Alt+Shift+F is encoded differently by different terminals: some send
        // `Char('F')` + ALT (no SHIFT bit — the case carries the shift), others
        // send `Char('F')` + ALT + SHIFT. Both must match an `Alt+Shift+F`
        // binding, and both must stay distinct from a plain `Alt+F` (Alt+f).
        let mut config = Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "f".to_string(),
            modifiers: vec!["alt".to_string(), "shift".to_string()],
            keys: Vec::new(),
            chord: String::new(),
            action: "save".to_string(),
            args: HashMap::new(),
            when: Some("normal".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);

        // Encoding A: uppercase + ALT, terminal omits the SHIFT bit.
        let no_shift_bit = KeyEvent::new(KeyCode::Char('F'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&no_shift_bit, KeyContext::Normal),
            Action::Save,
            "Char('F')+ALT (no SHIFT bit) should match Alt+Shift+F"
        );

        // Encoding B: uppercase + ALT + SHIFT, terminal reports the SHIFT bit.
        let with_shift_bit =
            KeyEvent::new(KeyCode::Char('F'), KeyModifiers::ALT | KeyModifiers::SHIFT);
        assert_eq!(
            resolver.resolve(&with_shift_bit, KeyContext::Normal),
            Action::Save,
            "Char('F')+ALT+SHIFT should match Alt+Shift+F"
        );

        // Plain Alt+f (no shift) must NOT match the Alt+Shift+F binding.
        let alt_f = KeyEvent::new(KeyCode::Char('f'), KeyModifiers::ALT);
        assert_ne!(
            resolver.resolve(&alt_f, KeyContext::Normal),
            Action::Save,
            "Alt+f (lowercase, no shift) must stay distinct from Alt+Shift+F"
        );
    }

    #[test]
    fn test_capslock_ctrl_letter_still_matches_ctrl_letter_binding() {
        // The fix above must not regress the long-standing behavior where
        // CapsLock+Ctrl+A is treated equivalently to Ctrl+A. When the
        // character arrives uppercase with another modifier (CONTROL), we
        // don't infer SHIFT — that case is ambiguous and the existing intent
        // is to fold caps lock away.
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Ctrl+A (lowercase, real key press).
        let ctrl_a = KeyEvent::new(KeyCode::Char('a'), KeyModifiers::CONTROL);
        let action_ctrl_a = resolver.resolve(&ctrl_a, KeyContext::Normal);

        // CapsLock+Ctrl+A (uppercase from caps, CONTROL modifier only).
        let caps_ctrl_a = KeyEvent::new(KeyCode::Char('A'), KeyModifiers::CONTROL);
        let action_caps_ctrl_a = resolver.resolve(&caps_ctrl_a, KeyContext::Normal);

        assert_eq!(
            action_ctrl_a, action_caps_ctrl_a,
            "CapsLock+Ctrl+A must resolve to the same action as Ctrl+A"
        );
    }

    #[test]
    fn test_uppercase_without_binding_falls_through_to_insert_char() {
        // When there's no binding for a Shift+letter, an uppercase letter must
        // still be inserted as text. The fix to normalize uppercase → SHIFT
        // for lookup must not interfere with the InsertChar fallback (which
        // uses the original event, not the normalized one).
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // 'Z' has no Shift+z binding in the default config.
        let upper_z_no_mod = KeyEvent::new(KeyCode::Char('Z'), KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&upper_z_no_mod, KeyContext::Normal),
            Action::InsertChar('Z'),
            "Char('Z') with no modifier should still be inserted as 'Z'"
        );

        let upper_z_shift = KeyEvent::new(KeyCode::Char('Z'), KeyModifiers::SHIFT);
        assert_eq!(
            resolver.resolve(&upper_z_shift, KeyContext::Normal),
            Action::InsertChar('Z'),
            "Char('Z')+SHIFT should still be inserted as 'Z'"
        );
    }

    #[test]
    fn test_file_explorer_ui_fallthrough() {
        // Regression test for https://github.com/sinelaw/fresh/issues/1903
        // From the FileExplorer context, application-level UI / navigation
        // bindings (next/prev buffer, scroll tabs, close tab, next/prev
        // split, ...) bound only in Normal must still fire — the user
        // expects to act on the "tabbed files" without first transferring
        // focus out of the explorer.
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        let cases = [
            (
                KeyCode::PageUp,
                KeyModifiers::CONTROL,
                Action::PrevBuffer,
                "Ctrl+PageUp -> prev_buffer",
            ),
            (
                KeyCode::PageDown,
                KeyModifiers::CONTROL,
                Action::NextBuffer,
                "Ctrl+PageDown -> next_buffer",
            ),
            (
                KeyCode::PageUp,
                KeyModifiers::ALT,
                Action::ScrollTabsLeft,
                "Alt+PageUp -> scroll_tabs_left",
            ),
            (
                KeyCode::PageDown,
                KeyModifiers::ALT,
                Action::ScrollTabsRight,
                "Alt+PageDown -> scroll_tabs_right",
            ),
            (
                KeyCode::Char('w'),
                KeyModifiers::ALT,
                Action::CloseTab,
                "Alt+W -> close_tab",
            ),
        ];

        for (code, mods, expected, label) in cases {
            let event = KeyEvent::new(code, mods);
            assert_eq!(
                resolver.resolve(&event, KeyContext::FileExplorer),
                expected,
                "{label} should fall through from FileExplorer to Normal"
            );
        }

        // Cursor-level Normal bindings (e.g. arrow keys for cursor movement)
        // must NOT fall through — the explorer has its own arrow handlers.
        // Up arrow in FileExplorer is bound to file_explorer_up; verify
        // the explorer binding wins over a hypothetical Normal MoveUp.
        let up = KeyEvent::new(KeyCode::Up, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&up, KeyContext::FileExplorer),
            Action::FileExplorerUp,
            "Up must continue to navigate the explorer, not move the cursor"
        );

        // Plain InsertChar fallthrough must NOT happen for non-UI Normal
        // bindings: 'd' (without Alt/Ctrl) is part of FileExplorer text
        // input (search-as-you-type), it must remain InsertChar and not
        // resolve to AddCursorNextMatch (Ctrl+D) or anything else.
        let plain_d = KeyEvent::new(KeyCode::Char('d'), KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&plain_d, KeyContext::FileExplorer),
            Action::InsertChar('d'),
            "Plain 'd' must remain text input for explorer search-as-you-type"
        );
    }

    #[test]
    fn test_split_resize_ui_fallthrough_preserves_context_precedence() {
        let mut config = Config::default();
        for (key, action, when) in [
            ("l", "increase_split_size", "normal"),
            ("k", "decrease_split_size", "normal"),
            ("l", "file_explorer_down", "file_explorer"),
            ("k", "next_buffer", "global"),
        ] {
            config.keybindings.push(crate::config::Keybinding {
                key: key.to_string(),
                modifiers: vec!["ctrl".into(), "shift".into(), "super".into()],
                keys: Vec::new(),
                chord: String::new(),
                action: action.to_string(),
                args: HashMap::new(),
                when: Some(when.to_string()),
            });
        }
        let modifiers = KeyModifiers::CONTROL | KeyModifiers::SHIFT | KeyModifiers::SUPER;
        let increase = KeyEvent::new(KeyCode::Char('l'), modifiers);
        let decrease = KeyEvent::new(KeyCode::Char('k'), modifiers);
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve(&increase, KeyContext::FileExplorer),
            Action::FileExplorerDown
        );
        assert_eq!(
            resolver.resolve_terminal_ui_action(&decrease),
            Action::NextBuffer
        );
        config.keybindings.truncate(2);
        let resolver = KeybindingResolver::new(&config);
        for (event, action) in [
            (increase, Action::IncreaseSplitSize),
            (decrease, Action::DecreaseSplitSize),
        ] {
            assert_eq!(resolver.resolve_terminal_ui_action(&event), action);
            assert_eq!(resolver.resolve(&event, KeyContext::FileExplorer), action);
        }
    }

    #[test]
    fn to_action_spec_round_trips_through_from_str() {
        // A representative spread: no-arg, char-payload, and string-payload
        // actions. Each must survive Action -> ActionSpec -> Action unchanged,
        // which is the invariant the macro<->code bridge relies on.
        let cases = vec![
            Action::MoveLeft,
            Action::DeleteLine,
            Action::InsertChar('x'),
            Action::InsertChar(' '),
            Action::SetBookmark('3'),
            Action::PlayMacro('q'),
            Action::ShowMacro('0'),
            Action::PromptConfirmWithText("hello world".to_string()),
            Action::MenuOpen("File".to_string()),
            Action::SwitchKeybindingMap("emacs".to_string()),
            Action::CopyWithTheme("one-dark".to_string()),
        ];
        for action in cases {
            let spec = action.to_action_spec();
            assert_eq!(spec.count, 1, "to_action_spec emits count == 1");
            let back = Action::from_str(&spec.action, &spec.args)
                .unwrap_or_else(|| panic!("from_str failed for {:?}", action));
            assert_eq!(back, action, "round-trip mismatch via spec {:?}", spec);
        }
    }

    #[test]
    fn to_action_spec_omits_args_for_plain_actions() {
        assert!(Action::MoveRight.to_action_spec().args.is_empty());
        // Char actions carry their payload.
        let spec = Action::InsertChar('z').to_action_spec();
        assert_eq!(spec.args.get("char").and_then(|v| v.as_str()), Some("z"));
    }

    #[test]
    fn test_action_from_str() {
        let args = HashMap::new();
        assert_eq!(Action::from_str("move_left", &args), Some(Action::MoveLeft));
        assert_eq!(Action::from_str("save", &args), Some(Action::Save));
        // Unknown action names are treated as plugin actions
        assert_eq!(
            Action::from_str("unknown", &args),
            Some(Action::PluginAction("unknown".to_string()))
        );

        // Test new context-specific actions
        assert_eq!(
            Action::from_str("keyboard_shortcuts", &args),
            Some(Action::ShowKeyboardShortcuts)
        );
        assert_eq!(
            Action::from_str("prompt_confirm", &args),
            Some(Action::PromptConfirm)
        );
        assert_eq!(
            Action::from_str("popup_cancel", &args),
            Some(Action::PopupCancel)
        );

        // Test calibrate_input action
        assert_eq!(
            Action::from_str("calibrate_input", &args),
            Some(Action::CalibrateInput)
        );
    }

    #[test]
    fn test_key_context_from_when_clause() {
        assert_eq!(
            KeyContext::from_when_clause("normal"),
            Some(KeyContext::Normal)
        );
        assert_eq!(
            KeyContext::from_when_clause("prompt"),
            Some(KeyContext::Prompt)
        );
        assert_eq!(
            KeyContext::from_when_clause("searchPrompt"),
            Some(KeyContext::SearchPrompt)
        );
        assert_eq!(
            KeyContext::from_when_clause("search_prompt"),
            Some(KeyContext::SearchPrompt)
        );
        assert_eq!(
            KeyContext::from_when_clause("popup"),
            Some(KeyContext::Popup)
        );
        assert_eq!(KeyContext::from_when_clause("help"), None);
        assert_eq!(KeyContext::from_when_clause("  help  "), None); // Test trimming
        assert_eq!(KeyContext::from_when_clause("unknown"), None);
        assert_eq!(KeyContext::from_when_clause(""), None);
    }

    #[test]
    fn test_key_context_to_when_clause() {
        assert_eq!(KeyContext::Normal.to_when_clause(), "normal");
        assert_eq!(KeyContext::Prompt.to_when_clause(), "prompt");
        assert_eq!(KeyContext::SearchPrompt.to_when_clause(), "searchPrompt");
        assert_eq!(KeyContext::Popup.to_when_clause(), "popup");
        // Round-trips through from_when_clause.
        assert_eq!(
            KeyContext::from_when_clause(&KeyContext::SearchPrompt.to_when_clause()),
            Some(KeyContext::SearchPrompt)
        );
    }

    #[test]
    fn test_context_specific_bindings() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Test prompt context bindings
        let enter_event = KeyEvent::new(KeyCode::Enter, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&enter_event, KeyContext::Prompt),
            Action::PromptConfirm
        );
        assert_eq!(
            resolver.resolve(&enter_event, KeyContext::Normal),
            Action::InsertNewline
        );

        // Test popup context bindings
        let up_event = KeyEvent::new(KeyCode::Up, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&up_event, KeyContext::Popup),
            Action::PopupSelectPrev
        );
        assert_eq!(
            resolver.resolve(&up_event, KeyContext::Normal),
            Action::MoveUp
        );
    }

    #[test]
    fn test_search_prompt_owns_toggles_and_inherits_prompt() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        let alt_w = KeyEvent::new(KeyCode::Char('w'), KeyModifiers::ALT);

        // Alt+W toggles whole-word ONLY in the SearchPrompt context.
        assert_eq!(
            resolver.resolve(&alt_w, KeyContext::SearchPrompt),
            Action::ToggleSearchWholeWord,
        );
        // In the broad Prompt context (e.g. the save/discard/cancel close
        // confirmation) Alt+W must NOT toggle whole-word — that was the bug.
        assert_ne!(
            resolver.resolve(&alt_w, KeyContext::Prompt),
            Action::ToggleSearchWholeWord,
        );

        // The other match-mode toggles are likewise SearchPrompt-only.
        let alt_c = KeyEvent::new(KeyCode::Char('c'), KeyModifiers::ALT);
        let alt_r = KeyEvent::new(KeyCode::Char('r'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_c, KeyContext::SearchPrompt),
            Action::ToggleSearchCaseSensitive,
        );
        assert_eq!(
            resolver.resolve(&alt_r, KeyContext::SearchPrompt),
            Action::ToggleSearchRegex,
        );

        // SearchPrompt inherits all generic editing/navigation keys from its
        // parent Prompt context (Enter confirms, Esc cancels, text types).
        let enter = KeyEvent::new(KeyCode::Enter, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&enter, KeyContext::SearchPrompt),
            resolver.resolve(&enter, KeyContext::Prompt),
        );
        let esc = KeyEvent::new(KeyCode::Esc, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&esc, KeyContext::SearchPrompt),
            resolver.resolve(&esc, KeyContext::Prompt),
        );
        assert_eq!(
            resolver.resolve(
                &KeyEvent::new(KeyCode::Char('x'), KeyModifiers::empty()),
                KeyContext::SearchPrompt,
            ),
            Action::InsertChar('x'),
        );
    }

    #[test]
    fn test_context_fallback_to_normal() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Ctrl+S should work in all contexts (falls back to normal)
        let save_event = KeyEvent::new(KeyCode::Char('s'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&save_event, KeyContext::Normal),
            Action::Save
        );
        assert_eq!(
            resolver.resolve(&save_event, KeyContext::Popup),
            Action::Save
        );
        // Note: Prompt context might handle this differently in practice
    }

    #[test]
    fn test_context_priority_resolution() {
        use crate::config::Keybinding;

        // Create a config with a custom binding that overrides default in help context
        let mut config = Config::default();
        config.keybindings.push(Keybinding {
            key: "esc".to_string(),
            modifiers: vec![],
            keys: vec![],
            chord: String::new(),
            action: "quit".to_string(), // Override Esc in popup context to quit
            args: HashMap::new(),
            when: Some("popup".to_string()),
        });

        let resolver = KeybindingResolver::new(&config);
        let esc_event = KeyEvent::new(KeyCode::Esc, KeyModifiers::empty());

        // In popup context, custom binding should override default PopupCancel
        assert_eq!(
            resolver.resolve(&esc_event, KeyContext::Popup),
            Action::Quit
        );

        // In normal context, should still be RemoveSecondaryCursors
        assert_eq!(
            resolver.resolve(&esc_event, KeyContext::Normal),
            Action::RemoveSecondaryCursors
        );
    }

    #[test]
    fn test_character_input_in_contexts() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        let char_event = KeyEvent::new(KeyCode::Char('a'), KeyModifiers::empty());

        // Character input should work in Normal and Prompt contexts
        assert_eq!(
            resolver.resolve(&char_event, KeyContext::Normal),
            Action::InsertChar('a')
        );
        assert_eq!(
            resolver.resolve(&char_event, KeyContext::Prompt),
            Action::InsertChar('a')
        );

        // But not in Popup contexts (returns None)
        assert_eq!(
            resolver.resolve(&char_event, KeyContext::Popup),
            Action::None
        );
    }

    #[test]
    fn test_custom_keybinding_loading() {
        use crate::config::Keybinding;

        let mut config = Config::default();

        // Add a custom keybinding for normal context
        config.keybindings.push(Keybinding {
            key: "f".to_string(),
            modifiers: vec!["ctrl".to_string()],
            keys: vec![],
            chord: String::new(),
            action: "command_palette".to_string(),
            args: HashMap::new(),
            when: None, // Default to normal context
        });

        let resolver = KeybindingResolver::new(&config);

        // Test normal context custom binding
        let ctrl_f = KeyEvent::new(KeyCode::Char('f'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&ctrl_f, KeyContext::Normal),
            Action::CommandPalette
        );

        // Test prompt context custom binding
        let ctrl_k = KeyEvent::new(KeyCode::Char('k'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&ctrl_k, KeyContext::Prompt),
            Action::PromptDeleteToLineEnd
        );
        assert_eq!(
            resolver.resolve(&ctrl_k, KeyContext::Normal),
            Action::DeleteToLineEnd
        );
    }

    /// Regression guard for issue #2720: a user-defined binding for an
    /// Alt+letter chord must take precedence over the built-in menu-bar
    /// mnemonic, which lives in the default keymap as a *global* binding
    /// (`Alt+H → menu_open Help`). A user binding with no `when` clause loads
    /// into the Normal context; before the fix the default-global tier was
    /// checked ahead of the custom-context tier, so the override was shadowed
    /// (opening the Help menu, or silently no-op'ing when mnemonics were off).
    #[test]
    fn test_user_alt_letter_binding_overrides_menu_mnemonic() {
        use crate::config::Keybinding;

        let alt_h = KeyEvent::new(KeyCode::Char('h'), KeyModifiers::ALT);

        // Pin the keymap: on macOS `Config::default()` selects the macos
        // keymap, which deliberately binds Alt+F to word movement in Normal —
        // that context-specific binding outranks the File mnemonic there, so
        // the mnemonic assertions below only hold on the default keymap.
        let baseline = Config {
            active_keybinding_map: "default".into(),
            ..Default::default()
        };

        // Baseline: with no user override, Alt+H is the Help menu mnemonic
        // (a default *global* binding).
        let default_resolver = KeybindingResolver::new(&baseline);
        assert_eq!(
            default_resolver.resolve(&alt_h, KeyContext::Normal),
            Action::MenuOpen("Help".to_string()),
            "unbound Alt+H must still open the Help menu by default"
        );

        // User binds Alt+H → command_palette (no `when` clause → Normal context).
        let mut config = baseline.clone();
        config.keybindings.push(Keybinding {
            key: "h".to_string(),
            modifiers: vec!["alt".to_string()],
            keys: vec![],
            chord: String::new(),
            action: "command_palette".to_string(),
            args: HashMap::new(),
            when: None,
        });
        let resolver = KeybindingResolver::new(&config);

        assert_eq!(
            resolver.resolve(&alt_h, KeyContext::Normal),
            Action::CommandPalette,
            "a user Alt+H binding must win over the default-global Help mnemonic"
        );

        // Other unbound Alt-letter mnemonics must remain intact.
        let alt_f = KeyEvent::new(KeyCode::Char('f'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_f, KeyContext::Normal),
            Action::MenuOpen("File".to_string()),
            "unrelated Alt+F mnemonic must not regress when Alt+H is overridden"
        );
    }

    /// A user override placed explicitly in the `global` context must also win
    /// over the default-global mnemonic for the same chord.
    #[test]
    fn test_user_global_binding_overrides_default_global() {
        use crate::config::Keybinding;

        let mut config = Config::default();
        config.keybindings.push(Keybinding {
            key: "h".to_string(),
            modifiers: vec!["alt".to_string()],
            keys: vec![],
            chord: String::new(),
            action: "command_palette".to_string(),
            args: HashMap::new(),
            when: Some("global".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);

        let alt_h = KeyEvent::new(KeyCode::Char('h'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_h, KeyContext::Normal),
            Action::CommandPalette,
            "a user global Alt+H binding must win over the default-global mnemonic"
        );
    }

    /// Issue #2941, core rule: within one source layer, a context-specific
    /// binding outranks a `global` binding for the same chord. A broad
    /// global fallback must never make the narrower binding unreachable.
    #[test]
    fn test_context_binding_outranks_global_binding_same_source() {
        use crate::config::Keybinding;

        // User binds Alt+N globally (broad fallback) AND in Normal
        // (specific job). In Normal the specific one must win.
        let mut config = Config::default();
        config.keybindings.push(Keybinding {
            key: "n".to_string(),
            modifiers: vec!["alt".to_string()],
            keys: vec![],
            chord: String::new(),
            action: "move_down".to_string(),
            args: HashMap::new(),
            when: Some("global".to_string()),
        });
        config.keybindings.push(Keybinding {
            key: "n".to_string(),
            modifiers: vec!["alt".to_string()],
            keys: vec![],
            chord: String::new(),
            action: "move_word_right".to_string(),
            args: HashMap::new(),
            when: Some("normal".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);

        let alt_n = KeyEvent::new(KeyCode::Char('n'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_n, KeyContext::Normal),
            Action::MoveWordRight,
            "the user's normal-context binding must outrank their own global fallback"
        );
        // Where no narrower binding exists, the global fallback applies.
        assert_eq!(
            resolver.resolve(&alt_n, KeyContext::Popup),
            Action::MoveDown,
            "the global fallback must still apply in contexts without a narrower binding"
        );
    }

    /// A user's single-key binding must outrank a built-in chord's prefix.
    /// On the emacs keymap, `Alt+G → goto_line` was unreachable: the
    /// keymap's `Alt+G G` / `Alt+G Alt+G` chords held `Alt+G` as a pending
    /// prefix, and the keybinding editor reported no conflict.
    #[test]
    fn test_chord_prefix_user_single_key_outranks_keymap() {
        use crate::config::Keybinding;

        let baseline = Config {
            active_keybinding_map: "emacs".into(),
            ..Default::default()
        };
        let alt_g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::ALT);
        let alt_g_single = |action: &str, when: &str| -> Keybinding {
            serde_json::from_value(serde_json::json!({
                "key": "g", "modifiers": ["alt"], "action": action, "when": when
            }))
            .unwrap()
        };

        // Regression guard: with nothing else bound, the keymap chords do
        // hold Alt+G as a prefix.
        let resolver = KeybindingResolver::new(&baseline);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::Partial,
            "the emacs goto-line chords must hold Alt+G while nothing outranks them"
        );

        for when in ["normal", "global"] {
            let mut config = baseline.clone();
            config.keybindings.push(alt_g_single("goto_line", when));
            let resolver = KeybindingResolver::new(&config);
            assert_eq!(
                resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
                ChordResolution::NoMatch,
                "a user `{when}` Alt+G binding must release the keymap chord prefix"
            );
            assert_eq!(
                resolver.resolve(&alt_g, KeyContext::Normal),
                Action::GotoLine,
                "the user's `{when}` Alt+G binding must then fire"
            );
        }

        // The user's own chord on the same prefix still wins over their
        // single-key binding: they wrote both, and the sequence completes.
        let mut config = baseline.clone();
        config.keybindings.push(alt_g_single("goto_line", "normal"));
        config.keybindings.push(
            serde_json::from_value(serde_json::json!({
                "keys": [{"key": "g", "modifiers": ["alt"]}, {"key": "l"}],
                "action": "goto_line", "when": "normal"
            }))
            .unwrap(),
        );
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::Partial,
            "a user chord must keep holding the prefix over the user's own single-key binding"
        );
        let l = KeyEvent::new(KeyCode::Char('l'), KeyModifiers::NONE);
        assert_eq!(
            resolver.resolve_chord(
                &[(KeyCode::Char('g'), KeyModifiers::ALT)],
                &l,
                KeyContext::Normal
            ),
            ChordResolution::Complete(Action::GotoLine),
            "the user chord must complete"
        );

        // A `noop` single-key binding disables the key; it is not a claim
        // on it, so the keymap chords keep their prefix.
        let mut config = baseline.clone();
        config.keybindings.push(alt_g_single("noop", "normal"));
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::Partial,
            "a noop single-key override must not release a keymap chord prefix"
        );
    }

    /// Disabling a keymap chord — the `noop` override the keybinding
    /// editor's `d` writes — must release the chord's prefix once no live
    /// chord starts with it. Before, the disabled emacs goto-line chords
    /// kept swallowing `Alt+G`: the key did nothing, and the global Go-menu
    /// mnemonic behind it stayed unreachable.
    #[test]
    fn test_chord_prefix_released_by_noop_override() {
        use crate::config::Keybinding;

        let baseline = Config {
            active_keybinding_map: "emacs".into(),
            ..Default::default()
        };
        let alt_g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::ALT);
        let g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::NONE);
        let alt_g_state = [(KeyCode::Char('g'), KeyModifiers::ALT)];
        let noop_chord = |second: serde_json::Value| -> Keybinding {
            serde_json::from_value(serde_json::json!({
                "keys": [{"key": "g", "modifiers": ["alt"]}, second],
                "action": "noop", "when": "normal"
            }))
            .unwrap()
        };

        // Only `Alt+G G` disabled: `Alt+G Alt+G` is still live, so the
        // prefix stays held; the disabled chord completes as a no-op.
        let mut config = baseline.clone();
        config
            .keybindings
            .push(noop_chord(serde_json::json!({"key": "g"})));
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::Partial,
            "a live chord on the prefix must keep holding it"
        );
        assert_eq!(
            resolver.resolve_chord(&alt_g_state, &g, KeyContext::Normal),
            ChordResolution::Complete(Action::None),
            "the disabled chord must complete as a no-op, not fall through to goto_line"
        );
        assert_eq!(
            resolver.resolve_chord(&alt_g_state, &alt_g, KeyContext::Normal),
            ChordResolution::Complete(Action::GotoLine),
            "the live chord must still fire"
        );

        // Both disabled: nothing live starts with Alt+G, so the prefix is
        // released and the key resolves on its own — here to the global
        // Go-menu mnemonic the chords were shadowing.
        config.keybindings.push(noop_chord(
            serde_json::json!({"key": "g", "modifiers": ["alt"]}),
        ));
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::NoMatch,
            "with every chord on the prefix disabled, Alt+G must not be held"
        );
        assert_eq!(
            resolver.resolve(&alt_g, KeyContext::Normal),
            Action::MenuOpen("Go".to_string()),
            "the released key must resolve as a single key"
        );
    }

    /// An `unbind` entry removes a built-in binding outright, so the key
    /// falls through to whatever else binds it — unlike a `noop` override,
    /// which is itself a binding and leaves the key dead.
    #[test]
    fn test_unbind_removes_builtin_binding_and_falls_through() {
        use crate::config::Keybinding;

        // A keymap with F5 bound in both `global` and `normal`.
        let mut config = Config::default();
        config.keybinding_maps.insert(
            "t".to_string(),
            serde_json::from_value(serde_json::json!({
                "inherits": "default",
                "bindings": [
                    {"key": "f5", "action": "save", "when": "global"},
                    {"key": "f5", "action": "move_down", "when": "normal"}
                ]
            }))
            .unwrap(),
        );
        config.active_keybinding_map = "t".into();
        let f5 = KeyEvent::new(KeyCode::F(5), KeyModifiers::NONE);
        let entry = |action: &str| -> Keybinding {
            serde_json::from_value(serde_json::json!({
                "key": "f5", "action": action, "when": "normal"
            }))
            .unwrap()
        };

        let resolver = KeybindingResolver::new(&config);
        assert_eq!(resolver.resolve(&f5, KeyContext::Normal), Action::MoveDown);

        let mut removed = config.clone();
        removed.keybindings.push(entry("unbind"));
        let resolver = KeybindingResolver::new(&removed);
        assert!(
            !resolver.has_explicit_binding(&f5, &KeyContext::Normal),
            "the unbound normal binding must be gone, not shadowed"
        );
        assert_eq!(
            resolver.resolve(&f5, KeyContext::Normal),
            Action::Save,
            "the global binding underneath must take over"
        );

        let mut disabled = config.clone();
        disabled.keybindings.push(entry("noop"));
        let resolver = KeybindingResolver::new(&disabled);
        assert_eq!(
            resolver.resolve(&f5, KeyContext::Normal),
            Action::None,
            "a noop override is a binding: the key stays dead"
        );
    }

    /// Unbinding the emacs goto-line chords removes them: `Alt+G` is not held
    /// as a prefix, nothing is swallowed after it, and the global Go-menu
    /// mnemonic the chords hid becomes reachable.
    #[test]
    fn test_unbind_removes_keymap_chord_and_releases_prefix() {
        use crate::config::Keybinding;

        let mut config = Config {
            active_keybinding_map: "emacs".into(),
            ..Default::default()
        };
        let alt_g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::ALT);
        let g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::NONE);
        let alt_g_state = [(KeyCode::Char('g'), KeyModifiers::ALT)];
        let unbind_chord = |second: serde_json::Value| -> Keybinding {
            serde_json::from_value(serde_json::json!({
                "keys": [{"key": "g", "modifiers": ["alt"]}, second],
                "action": "unbind", "when": "normal"
            }))
            .unwrap()
        };

        // One chord removed: the other still holds the prefix, and the
        // removed sequence no longer matches anything.
        config
            .keybindings
            .push(unbind_chord(serde_json::json!({"key": "g"})));
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::Partial
        );
        assert_eq!(
            resolver.resolve_chord(&alt_g_state, &g, KeyContext::Normal),
            ChordResolution::NoMatch,
            "a removed chord must not match — or swallow its last key"
        );

        // Both removed: the prefix is released and Alt+G resolves alone.
        config.keybindings.push(unbind_chord(
            serde_json::json!({"key": "g", "modifiers": ["alt"]}),
        ));
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve_chord(&[], &alt_g, KeyContext::Normal),
            ChordResolution::NoMatch
        );
        assert_eq!(
            resolver.resolve(&alt_g, KeyContext::Normal),
            Action::MenuOpen("Go".to_string())
        );
    }

    /// A keymap binding registers its terminal aliases (`Ctrl+/` → `Ctrl+7`);
    /// unbinding it must take the aliases along, or the "removed" key keeps
    /// firing from the terminal's own spelling of it.
    #[test]
    fn test_unbind_takes_terminal_aliases_along() {
        let mut config = Config {
            active_keybinding_map: "default".into(),
            ..Default::default()
        };
        let ctrl_slash = KeyEvent::new(KeyCode::Char('/'), KeyModifiers::CONTROL);
        let ctrl_7 = KeyEvent::new(KeyCode::Char('7'), KeyModifiers::CONTROL);

        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve(&ctrl_slash, KeyContext::Normal),
            Action::ToggleComment
        );
        assert_eq!(
            resolver.resolve(&ctrl_7, KeyContext::Normal),
            Action::ToggleComment,
            "the alias must be registered for this test to mean anything"
        );

        config.keybindings.push(
            serde_json::from_value(serde_json::json!({
                "key": "/", "modifiers": ["ctrl"], "action": "unbind", "when": "normal"
            }))
            .unwrap(),
        );
        let resolver = KeybindingResolver::new(&config);
        assert!(!resolver.has_explicit_binding(&ctrl_slash, &KeyContext::Normal));
        assert!(
            !resolver.has_explicit_binding(&ctrl_7, &KeyContext::Normal),
            "the terminal alias must go with the binding it was derived from"
        );
    }

    /// A removal must outlive plugin registration: a plugin can't put a
    /// removed mode binding back, and a reload after the user removed a
    /// binding the plugin had already registered must drop it.
    #[test]
    fn test_unbind_outlives_plugin_registration_and_reload() {
        let ctx = KeyContext::Mode("nav".to_string());
        let j = KeyEvent::new(KeyCode::Char('j'), KeyModifiers::NONE);
        let mut removed = Config {
            active_keybinding_map: "default".into(),
            ..Default::default()
        };
        removed.keybindings.push(
            serde_json::from_value(serde_json::json!({
                "key": "j", "action": "unbind", "when": "mode:nav"
            }))
            .unwrap(),
        );

        let mut resolver = KeybindingResolver::new(&removed);
        resolver.load_plugin_default(ctx.clone(), j.code, j.modifiers, Action::MoveDown);
        assert!(
            !resolver.has_explicit_binding(&j, &ctx),
            "a plugin must not re-register a removed key"
        );

        let pristine = Config {
            active_keybinding_map: "default".into(),
            ..Default::default()
        };
        let mut resolver = KeybindingResolver::new(&pristine);
        resolver.load_plugin_default(ctx.clone(), j.code, j.modifiers, Action::MoveDown);
        assert!(resolver.has_explicit_binding(&j, &ctx));
        resolver.reload_from_config(&removed);
        assert!(
            !resolver.has_explicit_binding(&j, &ctx),
            "a reload must apply the new removal to bindings a plugin registered earlier"
        );
    }

    /// Issue #2941: the default keymap's own prompt-context bindings
    /// (Universal Search toggles, file-browser encoding toggle) must be
    /// reachable over the default-global menu mnemonics on the same chords.
    /// Before the fix these only worked via a hard-coded Alt+Char bypass in
    /// the prompt dispatch path.
    #[test]
    fn test_default_prompt_bindings_outrank_menu_mnemonics() {
        // Pin the keymap so the assertions don't depend on the host OS
        // (macOS defaults to the macos keymap).
        let config = Config {
            active_keybinding_map: "default".into(),
            ..Default::default()
        };
        let resolver = KeybindingResolver::new(&config);

        // Alt+G: `live_grep_toggle_regex` (prompt) vs `menu_open Go` (global).
        let alt_g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_g, KeyContext::Prompt),
            Action::PluginAction("live_grep_toggle_regex".to_string()),
            "prompt-context Alt+G toggle must outrank the global Go-menu mnemonic"
        );
        assert_eq!(
            resolver.resolve(&alt_g, KeyContext::Normal),
            Action::MenuOpen("Go".to_string()),
            "Alt+G must still open the Go menu outside the prompt"
        );

        // Alt+E: `file_browser_toggle_detect_encoding` (prompt) vs
        // `menu_open Edit` (global).
        let alt_e = KeyEvent::new(KeyCode::Char('e'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_e, KeyContext::Prompt),
            Action::FileBrowserToggleDetectEncoding,
            "prompt-context Alt+E toggle must outrank the global Edit-menu mnemonic"
        );

        // SearchPrompt narrows Prompt and must inherit the same outcome
        // through the context chain.
        assert_eq!(
            resolver.resolve(&alt_g, KeyContext::SearchPrompt),
            Action::PluginAction("live_grep_toggle_regex".to_string()),
            "SearchPrompt must inherit Prompt's Alt+G toggle through the context chain"
        );
    }

    /// Issue #2941: `editor.menu_bar_mnemonics = false` promises to free the
    /// Alt+letter chords. The mnemonic bindings must be suppressed at
    /// resolution — neither firing nor consuming the key — instead of
    /// resolving to a MenuOpen that dispatch silently drops (a dead key).
    #[test]
    fn test_mnemonics_disabled_releases_alt_letter_chords() {
        use crate::config::Keybinding;

        // Pin the keymap: on macOS `Config::default()` selects the macos
        // keymap, whose own `normal` Alt+F word-movement binding would
        // resolve here (correctly) instead of Action::None.
        let mut baseline = Config {
            active_keybinding_map: "default".into(),
            ..Default::default()
        };
        baseline.editor.menu_bar_mnemonics = false;

        let resolver = KeybindingResolver::new(&baseline);

        // With nothing else bound, Alt+F is genuinely unbound now — not a
        // swallowed MenuOpen.
        let alt_f = KeyEvent::new(KeyCode::Char('f'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_f, KeyContext::Normal),
            Action::None,
            "with mnemonics off, Alt+F must not resolve to a (dropped) MenuOpen"
        );

        // The freed chord is available to user bindings.
        let mut config = baseline.clone();
        config.keybindings.push(Keybinding {
            key: "f".to_string(),
            modifiers: vec!["alt".to_string()],
            keys: vec![],
            chord: String::new(),
            action: "move_word_right".to_string(),
            args: HashMap::new(),
            when: Some("normal".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);
        assert_eq!(
            resolver.resolve(&alt_f, KeyContext::Normal),
            Action::MoveWordRight,
            "with mnemonics off, a user Alt+F binding must fire"
        );

        // The option governs Alt+letter mnemonics only: a menu_open binding
        // on a non-mnemonic chord (e.g. F2) stays live.
        let mut config = baseline.clone();
        config.keybindings.push(Keybinding {
            key: "f2".to_string(),
            modifiers: vec![],
            keys: vec![],
            chord: String::new(),
            action: "menu_open".to_string(),
            args: [(
                "name".to_string(),
                serde_json::Value::String("File".to_string()),
            )]
            .into_iter()
            .collect(),
            when: Some("normal".to_string()),
        });
        let resolver = KeybindingResolver::new(&config);
        let f2 = KeyEvent::new(KeyCode::F(2), KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&f2, KeyContext::Normal),
            Action::MenuOpen("File".to_string()),
            "menu_open on a non-Alt chord must not be suppressed by the mnemonics option"
        );
    }

    /// Issue #2941: a plugin mode's own bindings (specific) must outrank the
    /// keymap's `global` entries (broad), while the keymap's *mode* bindings
    /// still outrank the plugin's — at equal specificity the chosen keymap
    /// wins over plugin defaults.
    #[test]
    fn test_plugin_mode_binding_outranks_default_global() {
        let mut resolver = KeybindingResolver::new(&Config::default());
        let mode_ctx = KeyContext::Mode("test-mode".to_string());
        resolver
            .plugin_defaults
            .entry(mode_ctx.clone())
            .or_default()
            .insert(
                (KeyCode::Char('h'), KeyModifiers::ALT),
                Action::PluginAction("test_mode_help".to_string()),
            );

        // Alt+H is the global Help mnemonic; inside the plugin mode the
        // mode's own binding must win.
        let alt_h = KeyEvent::new(KeyCode::Char('h'), KeyModifiers::ALT);
        assert_eq!(
            resolver.resolve(&alt_h, mode_ctx.clone()),
            Action::PluginAction("test_mode_help".to_string()),
            "a plugin mode binding must outrank the default-global mnemonic"
        );

        // Same specificity, keymap side: a default-keymap binding for the
        // same mode context outranks the plugin default.
        resolver
            .default_bindings
            .entry(mode_ctx.clone())
            .or_default()
            .insert(
                (KeyCode::Char('h'), KeyModifiers::ALT),
                Action::CommandPalette,
            );
        assert_eq!(
            resolver.resolve(&alt_h, mode_ctx),
            Action::CommandPalette,
            "at equal specificity the active keymap outranks plugin defaults"
        );
    }

    /// Issue #2941: chord resolution shares `resolve`'s precedence order. A
    /// custom context-specific chord must outrank a default global chord for
    /// the same sequence (the chord path previously kept the pre-#2720
    /// default-global-first order).
    #[test]
    fn test_chord_resolution_context_outranks_global() {
        let mut resolver = KeybindingResolver::new(&Config::default());
        let seq = vec![
            (KeyCode::Char('k'), KeyModifiers::CONTROL),
            (KeyCode::Char('z'), KeyModifiers::empty()),
        ];
        resolver
            .default_chord_bindings
            .entry(KeyContext::Global)
            .or_default()
            .insert(seq.clone(), Action::Quit);
        resolver
            .chord_bindings
            .entry(KeyContext::Normal)
            .or_default()
            .insert(seq.clone(), Action::CommandPalette);

        let chord_state = vec![(KeyCode::Char('k'), KeyModifiers::CONTROL)];
        let key_z = KeyEvent::new(KeyCode::Char('z'), KeyModifiers::empty());
        assert_eq!(
            resolver.resolve_chord(&chord_state, &key_z, KeyContext::Normal),
            ChordResolution::Complete(Action::CommandPalette),
            "a custom context chord must outrank a default global chord"
        );
    }

    /// A keymap that rebinds a chord must take its terminal-equivalent
    /// spelling with it. `default` binds Ctrl+/ (which also registers the
    /// Ctrl+7 alias many terminals send); `emacs` rebinds Ctrl+/ to Undo, so
    /// Ctrl+7 must be Undo too — otherwise the same physical keypress means
    /// Undo or Toggle Comment depending on the terminal.
    #[test]
    fn child_keymap_override_claims_the_terminal_equivalent() {
        let config = Config {
            active_keybinding_map: "emacs".into(),
            ..Config::default()
        };
        let resolver = KeybindingResolver::new(&config);

        for key in ['/', '7'] {
            let event = KeyEvent::new(KeyCode::Char(key), KeyModifiers::CONTROL);
            assert_eq!(
                resolver.resolve(&event, KeyContext::Normal),
                Action::Undo,
                "Ctrl+{} must resolve to the emacs binding, not default's",
                key
            );
        }
        // Same for the Ctrl+Space / Ctrl+@ pair: default binds it to LSP
        // completion, emacs to set-mark.
        for key in [' ', '@'] {
            let event = KeyEvent::new(KeyCode::Char(key), KeyModifiers::CONTROL);
            assert_eq!(
                resolver.resolve(&event, KeyContext::Normal),
                Action::SetMark,
                "Ctrl+{:?} must resolve to the emacs binding, not default's",
                key
            );
        }
    }

    /// The emacs keymap inherits `default`, so every context the editor can
    /// put the keyboard into keeps a working set of keys. Before this it was
    /// the one built-in map with `inherits: null` and left whole contexts
    /// (completion, search prompt, terminal, dock, settings) unbound.
    #[test]
    fn emacs_keymap_inherits_the_default_contexts() {
        let config = Config {
            active_keybinding_map: "emacs".into(),
            ..Config::default()
        };
        let resolver = KeybindingResolver::new(&config);

        let cases: &[(KeyContext, KeyCode, KeyModifiers, Action)] = &[
            (
                KeyContext::Completion,
                KeyCode::Tab,
                KeyModifiers::NONE,
                Action::CompletionAccept,
            ),
            (
                KeyContext::SearchPrompt,
                KeyCode::Char('c'),
                KeyModifiers::ALT,
                Action::ToggleSearchCaseSensitive,
            ),
            (
                KeyContext::Terminal,
                KeyCode::Char(']'),
                KeyModifiers::CONTROL,
                Action::TerminalEscape,
            ),
            (
                KeyContext::Normal,
                KeyCode::Char(']'),
                KeyModifiers::CONTROL,
                Action::GoToMatchingBracket,
            ),
            (
                KeyContext::Normal,
                KeyCode::Down,
                KeyModifiers::CONTROL | KeyModifiers::ALT,
                Action::AddCursorBelow,
            ),
        ];
        for (context, code, modifiers, expected) in cases {
            let event = KeyEvent::new(*code, *modifiers);
            assert_eq!(
                &resolver.resolve(&event, context.clone()),
                expected,
                "emacs keymap lost the inherited {:?} binding for {:?}+{:?}",
                context,
                modifiers,
                code
            );
        }
    }

    /// The Emacs bindings whose key was previously spelled as the *unshifted*
    /// character plus a `shift` modifier (`M-<` as `alt+shift+,`). A terminal
    /// sends `ESC <`, so those entries never matched and the commands were
    /// dead. Guard the shifted spelling that actually fires.
    #[test]
    fn emacs_shifted_symbol_bindings_resolve() {
        let config = Config {
            active_keybinding_map: "emacs".into(),
            ..Config::default()
        };
        let resolver = KeybindingResolver::new(&config);

        let cases: &[(char, Action)] = &[
            ('<', Action::MoveDocumentStart),
            ('>', Action::MoveDocumentEnd),
            ('%', Action::QueryReplace),
            ('_', Action::Redo),
        ];
        for (ch, expected) in cases {
            for modifiers in [
                KeyModifiers::ALT,
                // Terminals on the kitty protocol report Shift alongside the
                // shifted glyph; legacy ones send the glyph alone.
                KeyModifiers::ALT | KeyModifiers::SHIFT,
            ] {
                let event = KeyEvent::new(KeyCode::Char(*ch), modifiers);
                assert_eq!(
                    &resolver.resolve(&event, KeyContext::Normal),
                    expected,
                    "M-{} must fire with modifiers {:?}",
                    ch,
                    modifiers
                );
            }
        }

        // Undo's three terminal spellings: C-/ , C-_ (as ctrl+- plus the alias
        // `terminal_key_equivalents` derives) and the kitty ctrl+shift+_ form.
        for (ch, modifiers) in [
            ('/', KeyModifiers::CONTROL),
            ('-', KeyModifiers::CONTROL),
            ('_', KeyModifiers::CONTROL),
            ('_', KeyModifiers::CONTROL | KeyModifiers::SHIFT),
        ] {
            let event = KeyEvent::new(KeyCode::Char(ch), modifiers);
            assert_eq!(
                resolver.resolve(&event, KeyContext::Normal),
                Action::Undo,
                "C-{} ({:?}) must undo",
                ch,
                modifiers
            );
        }
    }

    /// Emacs `C-k` is kill-line: it kills from point to end of line. Binding
    /// it to `delete_line` threw away the text *before* the cursor too.
    #[test]
    fn emacs_ctrl_k_kills_to_end_of_line() {
        let config = Config {
            active_keybinding_map: "emacs".into(),
            ..Config::default()
        };
        let resolver = KeybindingResolver::new(&config);
        let event = KeyEvent::new(KeyCode::Char('k'), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&event, KeyContext::Normal),
            Action::DeleteToLineEnd
        );
    }

    /// The `C-x` prefix commands an Emacs user reaches for first.
    #[test]
    fn emacs_ctrl_x_chords_are_bound() {
        let config = Config {
            active_keybinding_map: "emacs".into(),
            ..Config::default()
        };
        let resolver = KeybindingResolver::new(&config);
        let ctrl_x = [(KeyCode::Char('x'), KeyModifiers::CONTROL)];

        let cases: &[(KeyCode, KeyModifiers, Action)] = &[
            (KeyCode::Char('s'), KeyModifiers::CONTROL, Action::Save),
            (KeyCode::Char('f'), KeyModifiers::CONTROL, Action::Open),
            (KeyCode::Char('w'), KeyModifiers::CONTROL, Action::SaveAs),
            (KeyCode::Char('s'), KeyModifiers::NONE, Action::SaveAll),
            (KeyCode::Char('u'), KeyModifiers::NONE, Action::Undo),
            (KeyCode::Char('h'), KeyModifiers::NONE, Action::SelectAll),
            (
                KeyCode::Char('b'),
                KeyModifiers::NONE,
                Action::QuickOpenBuffers,
            ),
        ];
        for (code, modifiers, expected) in cases {
            let event = KeyEvent::new(*code, *modifiers);
            assert_eq!(
                resolver.resolve_chord(&ctrl_x, &event, KeyContext::Normal),
                ChordResolution::Complete(expected.clone()),
                "C-x {:?}+{:?} must run {:?}",
                modifiers,
                code,
                expected
            );
        }
    }

    /// Reachability guard for issue #2941: every binding shipped in every
    /// built-in keymap must actually fire in its own context — no entry may
    /// be dead because a broader binding shadows its chord. This is what
    /// keeps the resolver's precedence rule and the keymap data honest with
    /// each other (the old global-first order shipped four dead entries).
    #[test]
    fn test_builtin_keymap_bindings_are_reachable() {
        for map_name in crate::config::KeybindingMapName::BUILTIN_OPTIONS {
            let config = Config {
                active_keybinding_map: (*map_name).into(),
                ..Default::default()
            };
            let resolver = KeybindingResolver::new(&config);

            for (context, bindings) in &resolver.default_bindings {
                for ((code, modifiers), action) in bindings {
                    let event = KeyEvent::new(*code, *modifiers);
                    let resolved = resolver.resolve(&event, context.clone());
                    assert_eq!(
                        &resolved, action,
                        "keymap '{}': binding {:?}+{:?} → {:?} in context {:?} is \
                         unreachable — it resolves to {:?} instead (shadowed by a \
                         broader binding)",
                        map_name, modifiers, code, action, context, resolved,
                    );
                }
            }
        }
    }

    #[test]
    fn test_all_context_default_bindings_exist() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Verify that default bindings exist for all contexts
        assert!(resolver.default_bindings.contains_key(&KeyContext::Normal));
        assert!(resolver.default_bindings.contains_key(&KeyContext::Prompt));
        assert!(resolver.default_bindings.contains_key(&KeyContext::Popup));
        assert!(resolver
            .default_bindings
            .contains_key(&KeyContext::FileExplorer));
        assert!(resolver.default_bindings.contains_key(&KeyContext::Menu));

        // Verify each context has some bindings
        assert!(!resolver.default_bindings[&KeyContext::Normal].is_empty());
        assert!(!resolver.default_bindings[&KeyContext::Prompt].is_empty());
        assert!(!resolver.default_bindings[&KeyContext::Popup].is_empty());
        assert!(!resolver.default_bindings[&KeyContext::FileExplorer].is_empty());
        assert!(!resolver.default_bindings[&KeyContext::Menu].is_empty());
    }

    /// Validate that every action name in every built-in keymap resolves to a
    /// known built-in action, not a `PluginAction`.  This catches typos like
    /// `"prompt_delete_to_end"` (should be `"prompt_delete_to_line_end"`).
    ///
    /// A built-in keymap may also legitimately bind to a plugin action when
    /// the plugin ships with the editor and the host has no native equivalent
    /// (e.g. Alt+A → search/replace, see §10 of
    /// docs/internal/search-replace-scope-replan-on-widgets.md). Such actions
    /// are listed in `ALLOWED_PLUGIN_ACTIONS_IN_DEFAULTS` below; any new
    /// addition must be added there explicitly so genuine typos still fail.
    #[test]
    fn test_all_builtin_keymaps_have_valid_action_names() {
        let known_actions: std::collections::HashSet<String> =
            Action::all_action_names().into_iter().collect();

        const ALLOWED_PLUGIN_ACTIONS_IN_DEFAULTS: &[&str] = &[
            "start_search_replace",
            // Project Search & Replace match navigation (issue #2434) —
            // handled by the search_replace plugin; bound in the default
            // keymap so reviewing a result set costs one keystroke per
            // match from the editor.
            "search_replace_next_match",
            "search_replace_prev_match",
            // Universal Search scope toggles — handled by the live_grep
            // plugin; dispatched as plugin actions from the prompt context.
            "live_grep_toggle_files",
            "live_grep_toggle_ignored",
            "live_grep_toggle_buffers",
            "live_grep_toggle_terminals",
            "live_grep_toggle_diagnostics",
            "live_grep_toggle_workspaces",
            "live_grep_toggle_word",
            "live_grep_toggle_regex",
            "live_grep_toggle_case",
            // Export current Live Grep results to the Quickfix dock panel
            // — handled by the live_grep plugin (Finder panel), dispatched
            // as a plugin action from the prompt context.
            "live_grep_export_quickfix",
            // Code Tour step navigation — handled by the code-tour plugin;
            // bound in the default keymap so a tour can be stepped from the
            // editor split while the tour panel stays docked below.
            "tour_next",
            "tour_prev",
            // Compare Files difference navigation — handled by the
            // compare_files plugin (`fresh --diff A B`).
            "compare_next_difference",
            "compare_prev_difference",
            "compare_switch_side",
        ];

        let config = Config::default();

        for map_name in crate::config::KeybindingMapName::BUILTIN_OPTIONS {
            let bindings = config.resolve_keymap(map_name);
            for binding in &bindings {
                let is_known_builtin = known_actions.contains(&binding.action);
                let is_allowed_plugin =
                    ALLOWED_PLUGIN_ACTIONS_IN_DEFAULTS.contains(&binding.action.as_str());
                assert!(
                    is_known_builtin || is_allowed_plugin,
                    "Keymap '{}' contains unknown action '{}' (key: '{}', when: {:?}). \
                     This will be treated as a plugin action at runtime. \
                     Check for typos in the keymap JSON file, or add the action to \
                     ALLOWED_PLUGIN_ACTIONS_IN_DEFAULTS if it's an intentional \
                     plugin-action binding.",
                    map_name,
                    binding.action,
                    binding.key,
                    binding.when,
                );
            }
        }
    }

    #[test]
    fn test_resolve_determinism() {
        // Property: Resolving the same key in the same context should always return the same action
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        let test_cases = vec![
            (KeyCode::Left, KeyModifiers::empty(), KeyContext::Normal),
            (
                KeyCode::Esc,
                KeyModifiers::empty(),
                KeyContext::FileExplorer,
            ),
            (KeyCode::Enter, KeyModifiers::empty(), KeyContext::Prompt),
            (KeyCode::Down, KeyModifiers::empty(), KeyContext::Popup),
        ];

        for (key_code, modifiers, context) in test_cases {
            let event = KeyEvent::new(key_code, modifiers);
            let action1 = resolver.resolve(&event, context.clone());
            let action2 = resolver.resolve(&event, context.clone());
            let action3 = resolver.resolve(&event, context);

            assert_eq!(action1, action2, "Resolve should be deterministic");
            assert_eq!(action2, action3, "Resolve should be deterministic");
        }
    }

    #[test]
    fn test_modifier_combinations() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Test that modifier combinations are distinguished correctly
        let char_s = KeyCode::Char('s');

        let no_mod = KeyEvent::new(char_s, KeyModifiers::empty());
        let ctrl = KeyEvent::new(char_s, KeyModifiers::CONTROL);
        let shift = KeyEvent::new(char_s, KeyModifiers::SHIFT);
        let ctrl_shift = KeyEvent::new(char_s, KeyModifiers::CONTROL | KeyModifiers::SHIFT);

        let action_no_mod = resolver.resolve(&no_mod, KeyContext::Normal);
        let action_ctrl = resolver.resolve(&ctrl, KeyContext::Normal);
        let action_shift = resolver.resolve(&shift, KeyContext::Normal);
        let action_ctrl_shift = resolver.resolve(&ctrl_shift, KeyContext::Normal);

        // These should all be different actions (or at least distinguishable)
        assert_eq!(action_no_mod, Action::InsertChar('s'));
        assert_eq!(action_ctrl, Action::Save);
        assert_eq!(action_shift, Action::InsertChar('s')); // Shift alone is still character input
                                                           // Ctrl+Shift+S is not bound by default, should return None
        assert_eq!(action_ctrl_shift, Action::None);
    }

    #[test]
    fn test_scroll_keybindings() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Test Ctrl+Up -> ScrollUp
        let ctrl_up = KeyEvent::new(KeyCode::Up, KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&ctrl_up, KeyContext::Normal),
            Action::ScrollUp,
            "Ctrl+Up should resolve to ScrollUp"
        );

        // Test Ctrl+Down -> ScrollDown
        let ctrl_down = KeyEvent::new(KeyCode::Down, KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&ctrl_down, KeyContext::Normal),
            Action::ScrollDown,
            "Ctrl+Down should resolve to ScrollDown"
        );
    }

    #[test]
    fn test_lsp_completion_keybinding() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Test Ctrl+Space -> LspCompletion
        let ctrl_space = KeyEvent::new(KeyCode::Char(' '), KeyModifiers::CONTROL);
        assert_eq!(
            resolver.resolve(&ctrl_space, KeyContext::Normal),
            Action::LspCompletion,
            "Ctrl+Space should resolve to LspCompletion"
        );
    }

    #[test]
    fn test_terminal_key_equivalents() {
        // Test that terminal_key_equivalents returns correct mappings
        let ctrl = KeyModifiers::CONTROL;

        // Ctrl+/ <-> Ctrl+7
        let slash_equivs = terminal_key_equivalents(KeyCode::Char('/'), ctrl);
        assert_eq!(slash_equivs, vec![(KeyCode::Char('7'), ctrl)]);

        let seven_equivs = terminal_key_equivalents(KeyCode::Char('7'), ctrl);
        assert_eq!(seven_equivs, vec![(KeyCode::Char('/'), ctrl)]);

        // Ctrl+Backspace <-> Ctrl+H
        let backspace_equivs = terminal_key_equivalents(KeyCode::Backspace, ctrl);
        assert_eq!(backspace_equivs, vec![(KeyCode::Char('h'), ctrl)]);

        let h_equivs = terminal_key_equivalents(KeyCode::Char('h'), ctrl);
        assert_eq!(h_equivs, vec![(KeyCode::Backspace, ctrl)]);

        // No equivalents for regular keys
        let a_equivs = terminal_key_equivalents(KeyCode::Char('a'), ctrl);
        assert!(a_equivs.is_empty());

        // No equivalents without Ctrl
        let slash_no_ctrl = terminal_key_equivalents(KeyCode::Char('/'), KeyModifiers::empty());
        assert!(slash_no_ctrl.is_empty());
    }

    #[test]
    fn test_terminal_key_equivalents_auto_binding() {
        let config = Config::default();
        let resolver = KeybindingResolver::new(&config);

        // Ctrl+/ should be bound to toggle_comment
        let ctrl_slash = KeyEvent::new(KeyCode::Char('/'), KeyModifiers::CONTROL);
        let action_slash = resolver.resolve(&ctrl_slash, KeyContext::Normal);
        assert_eq!(
            action_slash,
            Action::ToggleComment,
            "Ctrl+/ should resolve to ToggleComment"
        );

        // Ctrl+7 should also be bound to toggle_comment (auto-generated equivalent)
        let ctrl_7 = KeyEvent::new(KeyCode::Char('7'), KeyModifiers::CONTROL);
        let action_7 = resolver.resolve(&ctrl_7, KeyContext::Normal);
        assert_eq!(
            action_7,
            Action::ToggleComment,
            "Ctrl+7 should resolve to ToggleComment (terminal equivalent of Ctrl+/)"
        );
    }

    #[test]
    fn test_terminal_key_equivalents_normalization() {
        // This test verifies that all terminal key equivalents are correctly mapped
        // These mappings exist because terminals send different key codes for certain
        // key combinations due to historical terminal emulation reasons.

        let ctrl = KeyModifiers::CONTROL;

        // === Ctrl+/ <-> Ctrl+7 ===
        // Most terminals send Ctrl+7 (0x1F) when user presses Ctrl+/
        let slash_equivs = terminal_key_equivalents(KeyCode::Char('/'), ctrl);
        assert_eq!(
            slash_equivs,
            vec![(KeyCode::Char('7'), ctrl)],
            "Ctrl+/ should map to Ctrl+7"
        );
        let seven_equivs = terminal_key_equivalents(KeyCode::Char('7'), ctrl);
        assert_eq!(
            seven_equivs,
            vec![(KeyCode::Char('/'), ctrl)],
            "Ctrl+7 should map back to Ctrl+/"
        );

        // === Ctrl+Backspace <-> Ctrl+H ===
        // Many terminals send Ctrl+H (0x08, ASCII backspace) for Ctrl+Backspace
        let backspace_equivs = terminal_key_equivalents(KeyCode::Backspace, ctrl);
        assert_eq!(
            backspace_equivs,
            vec![(KeyCode::Char('h'), ctrl)],
            "Ctrl+Backspace should map to Ctrl+H"
        );
        let h_equivs = terminal_key_equivalents(KeyCode::Char('h'), ctrl);
        assert_eq!(
            h_equivs,
            vec![(KeyCode::Backspace, ctrl)],
            "Ctrl+H should map back to Ctrl+Backspace"
        );

        // === Ctrl+Space <-> Ctrl+@ ===
        // Ctrl+Space sends NUL (0x00), same as Ctrl+@
        let space_equivs = terminal_key_equivalents(KeyCode::Char(' '), ctrl);
        assert_eq!(
            space_equivs,
            vec![(KeyCode::Char('@'), ctrl)],
            "Ctrl+Space should map to Ctrl+@"
        );
        let at_equivs = terminal_key_equivalents(KeyCode::Char('@'), ctrl);
        assert_eq!(
            at_equivs,
            vec![(KeyCode::Char(' '), ctrl)],
            "Ctrl+@ should map back to Ctrl+Space"
        );

        // === Ctrl+- <-> Ctrl+_ ===
        // Ctrl+- and Ctrl+_ both send 0x1F in some terminals
        let minus_equivs = terminal_key_equivalents(KeyCode::Char('-'), ctrl);
        assert_eq!(
            minus_equivs,
            vec![(KeyCode::Char('_'), ctrl)],
            "Ctrl+- should map to Ctrl+_"
        );
        let underscore_equivs = terminal_key_equivalents(KeyCode::Char('_'), ctrl);
        assert_eq!(
            underscore_equivs,
            vec![(KeyCode::Char('-'), ctrl)],
            "Ctrl+_ should map back to Ctrl+-"
        );

        // === No equivalents for regular keys ===
        assert!(
            terminal_key_equivalents(KeyCode::Char('a'), ctrl).is_empty(),
            "Ctrl+A should have no terminal equivalents"
        );
        assert!(
            terminal_key_equivalents(KeyCode::Char('z'), ctrl).is_empty(),
            "Ctrl+Z should have no terminal equivalents"
        );
        assert!(
            terminal_key_equivalents(KeyCode::Enter, ctrl).is_empty(),
            "Ctrl+Enter should have no terminal equivalents"
        );

        // === No equivalents without Ctrl modifier ===
        assert!(
            terminal_key_equivalents(KeyCode::Char('/'), KeyModifiers::empty()).is_empty(),
            "/ without Ctrl should have no equivalents"
        );
        assert!(
            terminal_key_equivalents(KeyCode::Char('7'), KeyModifiers::SHIFT).is_empty(),
            "Shift+7 should have no equivalents"
        );
        assert!(
            terminal_key_equivalents(KeyCode::Char('h'), KeyModifiers::ALT).is_empty(),
            "Alt+H should have no equivalents"
        );

        // === Ctrl+H only maps to Backspace when ONLY Ctrl is pressed ===
        // Ctrl+Shift+H or Ctrl+Alt+H should NOT map to Backspace
        let ctrl_shift = KeyModifiers::CONTROL | KeyModifiers::SHIFT;
        let ctrl_shift_h_equivs = terminal_key_equivalents(KeyCode::Char('h'), ctrl_shift);
        assert!(
            ctrl_shift_h_equivs.is_empty(),
            "Ctrl+Shift+H should NOT map to Ctrl+Shift+Backspace"
        );
    }

    #[test]
    fn test_macos_command_shortcuts() {
        for map in ["macos", "macos-gui"] {
            let config = Config {
                active_keybinding_map: map.into(),
                ..Config::default()
            };
            let resolver = KeybindingResolver::new(&config);
            for (key, modifiers, context, action) in [
                (
                    'a',
                    KeyModifiers::SUPER,
                    KeyContext::Normal,
                    Action::SelectAll,
                ),
                (
                    'a',
                    KeyModifiers::SUPER,
                    KeyContext::SearchPrompt,
                    Action::PromptSelectAll,
                ),
                ('c', KeyModifiers::SUPER, KeyContext::Normal, Action::Copy),
                (
                    'v',
                    KeyModifiers::SUPER,
                    KeyContext::Prompt,
                    Action::PromptPaste,
                ),
                ('s', KeyModifiers::SUPER, KeyContext::Normal, Action::Save),
                (
                    'z',
                    KeyModifiers::SUPER | KeyModifiers::SHIFT,
                    KeyContext::Normal,
                    Action::Redo,
                ),
                (
                    'a',
                    KeyModifiers::CONTROL,
                    KeyContext::Normal,
                    Action::MoveLineStart,
                ),
            ] {
                let event = KeyEvent::new(KeyCode::Char(key), modifiers);
                assert_eq!(
                    resolver.resolve(&event, context.clone()),
                    action,
                    "{map}: {key} with {modifiers:?} in {context:?}"
                );
            }
        }
    }

    #[test]
    fn test_no_duplicate_keybindings_in_keymaps() {
        // Load all keymaps and check for duplicate bindings within the same context
        // A duplicate is when the same key+modifiers+context is defined more than once
        use std::collections::HashMap;

        let keymaps: &[(&str, &str)] = &[
            (
                "default",
                crate::config::builtin_keymap_json("default").unwrap(),
            ),
            (
                "macos",
                crate::config::builtin_keymap_json("macos").unwrap(),
            ),
        ];

        for (keymap_name, json_content) in keymaps {
            let keymap: crate::config::KeymapConfig = serde_json::from_str(json_content)
                .unwrap_or_else(|e| panic!("Failed to parse keymap '{}': {}", keymap_name, e));

            // Track seen bindings per context: (key, modifiers, context) -> action
            let mut seen: HashMap<(String, Vec<String>, String), String> = HashMap::new();
            let mut duplicates: Vec<String> = Vec::new();

            for binding in &keymap.bindings {
                let when = binding.when.clone().unwrap_or_default();
                let key_id = (binding.key.clone(), binding.modifiers.clone(), when.clone());

                if let Some(existing_action) = seen.get(&key_id) {
                    duplicates.push(format!(
                        "Duplicate in '{}': key='{}', modifiers={:?}, when='{}' -> '{}' vs '{}'",
                        keymap_name,
                        binding.key,
                        binding.modifiers,
                        when,
                        existing_action,
                        binding.action
                    ));
                } else {
                    seen.insert(key_id, binding.action.clone());
                }
            }

            assert!(
                duplicates.is_empty(),
                "Found duplicate keybindings:\n{}",
                duplicates.join("\n")
            );
        }
    }

    /// `reload_from_config` rebuilds config-derived bindings but must preserve
    /// plugin-contributed runtime state — single keys, chords, and the
    /// inheriting-modes set — that does not live in config (issue #2307).
    #[test]
    fn test_reload_from_config_preserves_plugin_state() {
        let config = Config::default();
        let mut resolver = KeybindingResolver::new(&config);

        let mode_ctx = KeyContext::Mode("test-plugin-mode".to_string());
        let single_action = Action::PluginAction("test-plugin.single".to_string());
        let chord_action = Action::PluginAction("test-plugin.chord".to_string());

        // Simulate a plugin's defineMode(): a single key, a chord, and a
        // request to inherit Normal bindings.
        resolver.load_plugin_default(
            mode_ctx.clone(),
            KeyCode::Char('z'),
            KeyModifiers::NONE,
            single_action.clone(),
        );
        resolver.load_plugin_chord_default(
            mode_ctx.clone(),
            vec![
                (KeyCode::Char('g'), KeyModifiers::NONE),
                (KeyCode::Char('g'), KeyModifiers::NONE),
            ],
            chord_action.clone(),
        );
        resolver.set_mode_inherits_normal_bindings("test-plugin-mode", true);

        // A config-triggered rebuild (e.g. switching the active keybinding map).
        resolver.reload_from_config(&config);

        // Single-key plugin binding survives.
        let single_event = KeyEvent::new(KeyCode::Char('z'), KeyModifiers::NONE);
        assert_eq!(
            resolver.resolve(&single_event, mode_ctx.clone()),
            single_action,
            "single-key plugin binding must survive reload_from_config"
        );

        // Chord plugin binding survives: feed the first `g` as chord state and
        // the second `g` as the new event to complete the `g g` sequence.
        let chord_prefix = [(KeyCode::Char('g'), KeyModifiers::NONE)];
        let second_g = KeyEvent::new(KeyCode::Char('g'), KeyModifiers::NONE);
        assert_eq!(
            resolver.resolve_chord(&chord_prefix, &second_g, mode_ctx.clone()),
            ChordResolution::Complete(chord_action),
            "chord plugin binding must survive reload_from_config"
        );

        // The inheriting-modes set survives: an unbound key falls through to a
        // Normal binding (Left → MoveLeft) only when the mode inherits.
        let left = KeyEvent::new(KeyCode::Left, KeyModifiers::empty());
        assert_eq!(
            resolver.resolve(&left, mode_ctx),
            Action::MoveLeft,
            "inheriting-modes membership must survive reload_from_config"
        );
    }

    /// Every keypad key the input parser decodes is nameable in config.
    ///
    /// This is the half of issue #1128 that the first pass left open: the
    /// table stopped at the five arithmetic keysyms, so `kp_enter`,
    /// `kp_0`…`kp_9`, `kp_equal`, `kp_separator` and the navigation names
    /// parsed as nothing and their bindings were dropped. Both sides now read
    /// one table, so this cannot regress by omission.
    #[test]
    fn every_keypad_key_has_a_config_name() {
        for k in fresh_input_parser::keypad::KEYPAD_KEYS {
            assert_eq!(
                KeybindingResolver::parse_key(k.keysym),
                Some(k.code),
                "keypad name {:?} does not parse",
                k.keysym
            );
            // Case-insensitive, like every other name.
            assert_eq!(
                KeybindingResolver::parse_key(&k.keysym.to_uppercase()),
                Some(k.code),
                "keypad name {:?} is case-sensitive",
                k.keysym
            );
        }
    }

    /// `kp_begin` is the one keypad name that does not alias a main-keyboard
    /// key — the distinction the generated docs promise.
    #[test]
    fn keypad_begin_is_the_only_distinct_keypad_binding() {
        assert_eq!(
            KeybindingResolver::parse_key("kp_begin"),
            Some(KeyCode::KeypadBegin)
        );
        assert_eq!(
            KeybindingResolver::parse_key("kp_enter"),
            Some(KeyCode::Enter)
        );
        assert_eq!(
            KeybindingResolver::parse_key("kp_multiply"),
            Some(KeyCode::Char('*'))
        );
        assert_eq!(
            KeybindingResolver::parse_key("kp_left"),
            Some(KeyCode::Left)
        );
    }

    /// Anything the keybinding editor can write, the loader can read back.
    ///
    /// The editor records a chord and serialises it with
    /// `key_code_to_config_name`; if `parse_key` then rejects that spelling,
    /// the editor has written a binding that silently does nothing. `Insert`
    /// was exactly that — emitted as `"Insert"`, and no `insert` arm existed —
    /// and `KeypadBegin` fell through to a `{:?}` spelling nothing claimed.
    ///
    /// **The codes come from the decoder, not from the name tables.** Asking
    /// the tables which codes to check only ever asks whether the names name
    /// themselves: `Media(MuteVolume)` and `Modifier(LeftHyper)` are keys the
    /// input parser decodes and the keybinding editor can record, and they
    /// stayed unnamed — the same bug, one family over — while a test called
    /// `config_names_round_trip` passed. Sweeping the Private Use Area is
    /// what makes "the editor can write it" and "the loader can read it" two
    /// different questions.
    #[test]
    fn config_names_round_trip() {
        use crate::app::keybinding_editor::helpers::key_code_to_config_name;

        let mut codes: Vec<KeyCode> = NAMED_KEYS.iter().map(|k| k.code).collect();
        codes.extend(PUNCTUATION_KEYS.iter().map(|k| k.code));
        // Every key the kitty keyboard protocol can deliver.
        codes.extend((0xe000..=0xf8ff).filter_map(fresh_input_parser::kitty_functional_key));
        codes.extend((1..=24).map(KeyCode::F));
        codes.extend("azAZ09".chars().map(KeyCode::Char));

        for code in codes {
            let name = key_code_to_config_name(code);
            let parsed = KeybindingResolver::parse_key(&name);
            // `Char` is written lowercase, so an uppercase input round-trips
            // to its lowercase self — that is the documented behaviour, not a
            // loss (modifiers carry the shift).
            let expected = match code {
                KeyCode::Char(c) => KeyCode::Char(c.to_lowercase().next().unwrap_or(c)),
                other => other,
            };
            assert_eq!(
                parsed,
                Some(expected),
                "{code:?} serialises to {name:?}, which does not parse back"
            );
        }
    }

    /// No spelling is claimed twice. A duplicate would make one of the two
    /// entries unreachable, silently, depending on table order.
    #[test]
    fn key_names_are_unique() {
        let mut all: Vec<&str> = NAMED_KEYS
            .iter()
            .chain(PUNCTUATION_KEYS)
            .flat_map(|k| k.names.iter().copied())
            .chain(
                fresh_input_parser::keypad::KEYPAD_KEYS
                    .iter()
                    .map(|k| k.keysym),
            )
            .chain(fresh_input_parser::media_modifier::all().map(|k| k.keysym))
            .collect();
        all.sort_unstable();
        let total = all.len();
        all.dedup();
        assert_eq!(all.len(), total, "a key name is claimed by two entries");
    }

    /// Every documented name is lowercase, since `parse_key` lowercases its
    /// input before looking it up — an upper-case entry would be dead.
    #[test]
    fn key_names_are_lowercase() {
        for name in NAMED_KEYS
            .iter()
            .chain(PUNCTUATION_KEYS)
            .flat_map(|k| k.names.iter().copied())
        {
            assert_eq!(name, &name.to_lowercase(), "{name:?} is not lowercase");
        }
    }

    /// Only a binding, a `noop` or a chord binds a key; typing it doesn't.
    /// On Windows, Ctrl+Alt+<char> is typed (AltGr), yet an unbound
    /// Ctrl+Alt+J — ESC LF, from the input parser — must still be free to
    /// read as Alt+Enter (`router::ctrl_j_reading`).
    #[test]
    fn typing_a_key_does_not_bind_it() {
        let config = Config {
            active_keybinding_map: "default".into(),
            ..Config::default()
        };
        let resolver = KeybindingResolver::new(&config);
        let typed = KeyEvent::new(KeyCode::Char('j'), KeyModifiers::NONE);
        assert!(!resolver.binds_key(&typed, &KeyContext::Normal));
        let ctrl_alt_j = KeyEvent::new(
            KeyCode::Char('j'),
            KeyModifiers::CONTROL | KeyModifiers::ALT,
        );
        assert!(!resolver.binds_key(&ctrl_alt_j, &KeyContext::Normal));
        let bound = KeyEvent::new(KeyCode::Char('s'), KeyModifiers::CONTROL);
        assert!(resolver.binds_key(&bound, &KeyContext::Normal));
    }
}
