//! File open dialog state and logic
//!
//! This module provides a plugin-free file browser for the Open File command.
//! It renders a structured popup above the prompt with sortable columns,
//! navigation shortcuts, and filtering.

use crate::input::fuzzy::fuzzy_match;
use crate::model::filesystem::{DirEntry, EntryType, FileSystem};
use fresh_editor_core::model::host_path::{AsHostPath, HostPathBuf};
use fresh_i18n::t;
use std::cmp::Ordering;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::SystemTime;

/// A file entry in the browser with filter match state
#[derive(Debug, Clone)]
pub struct FileOpenEntry {
    /// The filesystem entry
    pub fs_entry: DirEntry,
    /// Whether this entry matches the current filter
    pub matches_filter: bool,
    /// Fuzzy match score (higher is better match, used for sorting when filter is active)
    pub match_score: i32,
}

/// Sort mode for file list
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum SortMode {
    #[default]
    Name,
    Size,
    Modified,
    Type,
}

/// One of the dialog's two checkboxes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Toggle {
    ShowHidden,
    DetectEncoding,
}

impl Toggle {
    /// Stable name for the scene projection / frontend.
    pub fn name(self) -> &'static str {
        match self {
            Toggle::ShowHidden => "showHidden",
            Toggle::DetectEncoding => "detectEncoding",
        }
    }
}

/// One of the dialog's own controls, for the pointer's hover. The entry rows
/// are not here: their hover is the list's own state.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BrowserPart {
    Toggle(Toggle),
    Shortcut(usize),
    Column(SortMode),
}

/// Which section of the file browser is active
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum FileOpenSection {
    /// Navigation shortcuts (parent, root, home)
    Navigation,
    /// Main file list
    #[default]
    Files,
}

/// Navigation shortcut entry
#[derive(Debug, Clone)]
pub struct NavigationShortcut {
    /// Display label (e.g., "~", "..", "/")
    pub label: String,
    /// Full path to navigate to
    pub path: PathBuf,
    /// Description (e.g., "Home directory")
    pub description: String,
}

/// State for the file open dialog
#[derive(Clone)]
pub struct FileOpenState {
    /// Current directory being browsed
    pub current_dir: PathBuf,

    /// Raw, unfiltered directory entries as loaded from the filesystem
    /// (excludes the synthesized ".." entry). Hidden files are kept here
    /// even when not currently displayed, so the visible `entries` list can
    /// be rebuilt — to reveal or hide dotfiles — without re-reading the
    /// directory from disk.
    raw_entries: Vec<DirEntry>,

    /// Directory entries with metadata (the currently displayed subset of
    /// `raw_entries`, with the synthesized ".." prepended), in shared storage.
    ///
    /// The browser's list holds this handle and formats the entries its
    /// window asks for, so a frame costs the window rather than the
    /// directory. Edited copy-on-write (`Rc::make_mut`): a frame that holds
    /// the listing keeps what it was drawn from.
    pub entries: std::rc::Rc<Vec<FileOpenEntry>>,

    /// Whether directory is currently loading
    pub loading: bool,

    /// Error message if directory load failed
    pub error: Option<String>,

    /// Current sort mode
    pub sort_mode: SortMode,

    /// Sort direction (true = ascending)
    pub sort_ascending: bool,

    /// The selected entry in the Files section, held by its path so it
    /// stays on its file when the listing is re-sorted or refreshed.
    /// Read and written through [`Self::selected_index`] and
    /// [`Self::select_index`].
    selection: crate::view::keyed_selection::KeyedSelection<PathBuf>,

    /// Which section is currently active
    pub active_section: FileOpenSection,

    /// Filter text (from prompt input)
    pub filter: String,

    /// Navigation shortcuts
    pub shortcuts: Vec<NavigationShortcut>,

    /// Selected shortcut index (when in Navigation section)
    pub selected_shortcut: usize,

    /// Whether to show hidden files
    pub show_hidden: bool,

    /// Whether to auto-detect encoding when opening files (true by default)
    /// When false, user will be prompted to select encoding after file selection
    pub detect_encoding: bool,

    /// Filesystem for checking path existence (used for drive letter detection on Windows)
    filesystem: Arc<dyn FileSystem + Send + Sync>,

    /// The list's page: its layout records the window it was given here,
    /// and PageUp/PageDown ask it for the entry a page away.
    pub pager: std::rc::Rc<fresh_ui::behavior::Pager>,
}

impl FileOpenState {
    /// Create a new file open state for the given directory.
    /// Only builds basic shortcuts synchronously; async shortcuts (documents, downloads,
    /// Windows drives) should be loaded separately via the async bridge.
    pub fn new(
        dir: PathBuf,
        show_hidden: bool,
        filesystem: Arc<dyn FileSystem + Send + Sync>,
    ) -> Self {
        // Only build sync shortcuts immediately - async shortcuts are loaded in background
        let shortcuts = Self::build_shortcuts_sync(&dir, &*filesystem);
        Self {
            current_dir: dir,
            raw_entries: Vec::new(),
            entries: Default::default(),
            loading: true,
            error: None,
            sort_mode: SortMode::Name,
            sort_ascending: true,
            selection: Default::default(),
            active_section: FileOpenSection::Files,
            filter: String::new(),
            shortcuts,
            selected_shortcut: 0,
            show_hidden,
            detect_encoding: true,
            filesystem,
            pager: fresh_ui::behavior::Pager::new(),
        }
    }

    /// Build basic navigation shortcuts synchronously (no slow filesystem checks).
    /// These shortcuts are available immediately when the dialog opens.
    fn build_shortcuts_sync(
        current_dir: &Path,
        filesystem: &dyn FileSystem,
    ) -> Vec<NavigationShortcut> {
        let mut shortcuts = Vec::new();

        // Parent directory
        if let Some(parent) = current_dir.parent() {
            shortcuts.push(NavigationShortcut {
                label: "..".to_string(),
                path: parent.to_path_buf(),
                description: t!("file_browser.parent_dir").to_string(),
            });
        }

        // Root directory
        #[cfg(unix)]
        {
            shortcuts.push(NavigationShortcut {
                label: "/".to_string(),
                path: PathBuf::from("/"),
                description: t!("file_browser.root_dir").to_string(),
            });
        }

        // Home directory - use filesystem trait for remote filesystem support
        // home_dir() is typically fast (reads env vars or registry)
        if let Ok(home) = filesystem.home_dir() {
            shortcuts.push(NavigationShortcut {
                label: "~".to_string(),
                path: (home).into_path_buf(),
                description: t!("file_browser.home_dir").to_string(),
            });
        }

        shortcuts
    }

    /// Build additional shortcuts that require filesystem existence checks.
    /// This is called asynchronously to avoid blocking the UI.
    /// On Windows, this includes drive letter detection which can hang on unreachable network drives.
    /// See issue #903.
    pub fn build_shortcuts_async(filesystem: &dyn FileSystem) -> Vec<NavigationShortcut> {
        let mut shortcuts = Vec::new();

        // Documents directory - check existence via filesystem trait
        if let Some(docs) = dirs::document_dir() {
            if filesystem.exists(docs.as_host()) {
                shortcuts.push(NavigationShortcut {
                    label: t!("file_browser.documents").to_string(),
                    path: docs,
                    description: t!("file_browser.documents_folder").to_string(),
                });
            }
        }

        // Downloads directory - check existence via filesystem trait
        if let Some(downloads) = dirs::download_dir() {
            if filesystem.exists(downloads.as_host()) {
                shortcuts.push(NavigationShortcut {
                    label: t!("file_browser.downloads").to_string(),
                    path: downloads,
                    description: t!("file_browser.downloads_folder").to_string(),
                });
            }
        }

        // Windows: Add drive letters
        // Note: This uses the FileSystem trait's exists() method to allow mocking in tests.
        // On Windows with unreachable network drives, exists() can block for network timeout.
        // This is now called asynchronously to prevent UI freezing (issue #903).
        #[cfg(windows)]
        {
            for letter in b'A'..=b'Z' {
                let path = PathBuf::from(format!("{}:\\", letter as char));
                if filesystem.exists(path.as_host()) {
                    shortcuts.push(NavigationShortcut {
                        label: format!("{}:", letter as char),
                        path,
                        description: t!("file_browser.drive").to_string(),
                    });
                }
            }
        }

        shortcuts
    }

    /// Merge asynchronously-loaded shortcuts into the shortcuts list.
    /// Called when async shortcut loading completes.
    pub fn merge_async_shortcuts(&mut self, async_shortcuts: Vec<NavigationShortcut>) {
        // Append async shortcuts to the existing list
        self.shortcuts.extend(async_shortcuts);
    }

    /// Update shortcuts when directory changes (sync part only).
    /// Async shortcuts should be loaded separately via load_file_open_shortcuts_async.
    pub fn update_shortcuts(&mut self) {
        self.shortcuts = Self::build_shortcuts_sync(&self.current_dir, &*self.filesystem);
        self.selected_shortcut = 0;
    }

    /// Set entries from filesystem and apply initial sort.
    ///
    /// Stores the full listing in `raw_entries` and builds the displayed
    /// `entries` from it via [`Self::rebuild_entries`], honoring the current
    /// hidden-file visibility and filter.
    pub fn set_entries(&mut self, entries: Vec<DirEntry>) {
        self.raw_entries = entries;
        self.loading = false;
        self.error = None;
        self.rebuild_entries();
        self.sort_entries();
        // No selection by default - user must type or navigate to select
        self.select_index(None);
    }

    /// Rebuild the displayed `entries` from `raw_entries`, prepending the
    /// synthesized ".." entry and filtering out hidden files unless they are
    /// currently revealed (see [`Self::is_revealed`]). Re-evaluates the active
    /// filter against the resulting set.
    fn rebuild_entries(&mut self) {
        let mut result: Vec<FileOpenEntry> = Vec::new();

        // Add ".." entry for parent directory navigation (unless at root)
        if let Some(parent) = self.current_dir.parent() {
            let parent_entry = DirEntry::new(
                HostPathBuf::from_path_buf(parent.to_path_buf()),
                "..".to_string(),
                EntryType::Directory,
            );
            result.push(FileOpenEntry {
                fs_entry: parent_entry,
                matches_filter: true,
                match_score: 0,
            });
        }

        let show_hidden = self.show_hidden;
        let filter = self.filter.as_str();
        result.extend(
            self.raw_entries
                .iter()
                .filter(|e| Self::is_revealed(&e.name, show_hidden, filter))
                .cloned()
                .map(|fs_entry| FileOpenEntry {
                    fs_entry,
                    matches_filter: true,
                    match_score: 0,
                }),
        );

        self.entries = std::rc::Rc::new(result);
        self.apply_filter_internal();
    }

    /// Whether an entry named `name` should be displayed in the list.
    ///
    /// Visible (non-dot) files are always shown. Hidden files are shown when
    /// the user has explicitly enabled "Show Hidden", or when the active
    /// filter is a prefix of the file's name (issue #2407). Using a prefix
    /// rather than a special-cased "." means hidden files stay out of the way
    /// until the query explicitly reaches for them: typing "." surfaces every
    /// dotfile (it prefixes them all), while ".ba" narrows to just `.bashrc`,
    /// and a non-dot query like "bash" never drags dotfiles in. The filter is
    /// only the filename component (directory parts are stripped upstream in
    /// `update_file_open_filter`), so the comparison is unambiguous.
    fn is_revealed(name: &str, show_hidden: bool, filter: &str) -> bool {
        if show_hidden || !Self::is_hidden(name) {
            return true;
        }
        !filter.is_empty() && name.to_lowercase().starts_with(&filter.to_lowercase())
    }

    /// Set error state
    pub fn set_error(&mut self, error: String) {
        self.loading = false;
        self.error = Some(error);
        std::rc::Rc::make_mut(&mut self.entries).clear();
    }

    /// Check if a filename is hidden (starts with .)
    fn is_hidden(name: &str) -> bool {
        name.starts_with('.')
    }

    /// Apply filter text to entries
    /// When filter is active, entries are sorted by fuzzy match score (best matches first).
    /// Non-matching entries are de-emphasized visually but stay at the bottom.
    pub fn apply_filter(&mut self, filter: &str) {
        self.filter = filter.to_string();
        // Rebuild the displayed set so a filter that prefixes a hidden file's
        // name reveals it (and clearing the filter hides it again). This also
        // re-evaluates the fuzzy match state via `apply_filter_internal`.
        self.rebuild_entries();

        // When filter is non-empty, sort by match score (best matches first)
        if !filter.is_empty() {
            std::rc::Rc::make_mut(&mut self.entries).sort_by(|a, b| {
                // ".." always stays at top
                let a_is_parent = a.fs_entry.name == "..";
                let b_is_parent = b.fs_entry.name == "..";

                if a_is_parent && !b_is_parent {
                    return Ordering::Less;
                }
                if !a_is_parent && b_is_parent {
                    return Ordering::Greater;
                }

                // Matching entries before non-matching
                match (a.matches_filter, b.matches_filter) {
                    (true, false) => Ordering::Less,
                    (false, true) => Ordering::Greater,
                    (true, true) => {
                        // Both match: sort by score descending (higher score = better match)
                        b.match_score.cmp(&a.match_score)
                    }
                    (false, false) => {
                        // Neither match: keep alphabetical order
                        a.fs_entry
                            .name
                            .to_lowercase()
                            .cmp(&b.fs_entry.name.to_lowercase())
                    }
                }
            });

            // Select first matching entry (skip "..")
            let first_match = self
                .entries
                .iter()
                .position(|e| e.matches_filter && e.fs_entry.name != "..");
            if let Some(idx) = first_match {
                self.select_index(Some(idx));
            } else {
                self.select_index(None);
            }
        } else {
            // No filter: restore normal sort order and clear selection
            self.sort_entries();
            self.select_index(None);
        }
    }

    fn apply_filter_internal(&mut self) {
        for entry in std::rc::Rc::make_mut(&mut self.entries).iter_mut() {
            if self.filter.is_empty() {
                entry.matches_filter = true;
                entry.match_score = 0;
            } else {
                let result = fuzzy_match(&self.filter, &entry.fs_entry.name);
                entry.matches_filter = result.matched;
                entry.match_score = result.score;
            }
        }
    }

    /// Sort entries according to current sort mode
    pub fn sort_entries(&mut self) {
        let sort_mode = self.sort_mode;
        let ascending = self.sort_ascending;

        std::rc::Rc::make_mut(&mut self.entries).sort_by(|a, b| {
            // ".." always stays at top
            let a_is_parent = a.fs_entry.name == "..";
            let b_is_parent = b.fs_entry.name == "..";
            match (a_is_parent, b_is_parent) {
                (true, false) => return Ordering::Less,
                (false, true) => return Ordering::Greater,
                (true, true) => return Ordering::Equal,
                _ => {}
            }

            // Don't reorder based on filter match - just de-emphasize non-matching
            // entries visually. Keep original sort order.

            // Directories before files
            match (a.fs_entry.is_dir(), b.fs_entry.is_dir()) {
                (true, false) => return Ordering::Less,
                (false, true) => return Ordering::Greater,
                _ => {}
            }

            // Apply sort mode
            let ord = match sort_mode {
                SortMode::Name => a
                    .fs_entry
                    .name
                    .to_lowercase()
                    .cmp(&b.fs_entry.name.to_lowercase()),
                SortMode::Size => {
                    let a_size = a.fs_entry.metadata.as_ref().map(|m| m.size).unwrap_or(0);
                    let b_size = b.fs_entry.metadata.as_ref().map(|m| m.size).unwrap_or(0);
                    a_size.cmp(&b_size)
                }
                SortMode::Modified => {
                    let a_mod = a.fs_entry.metadata.as_ref().and_then(|m| m.modified);
                    let b_mod = b.fs_entry.metadata.as_ref().and_then(|m| m.modified);
                    match (a_mod, b_mod) {
                        (Some(a), Some(b)) => a.cmp(&b),
                        (Some(_), None) => Ordering::Less,
                        (None, Some(_)) => Ordering::Greater,
                        (None, None) => Ordering::Equal,
                    }
                }
                SortMode::Type => {
                    let a_ext = std::path::Path::new(&a.fs_entry.name)
                        .extension()
                        .and_then(|e| e.to_str())
                        .unwrap_or("");
                    let b_ext = std::path::Path::new(&b.fs_entry.name)
                        .extension()
                        .and_then(|e| e.to_str())
                        .unwrap_or("");
                    a_ext.to_lowercase().cmp(&b_ext.to_lowercase())
                }
            };

            if ascending {
                ord
            } else {
                ord.reverse()
            }
        });
    }

    /// Set sort mode and re-sort
    pub fn set_sort_mode(&mut self, mode: SortMode) {
        if self.sort_mode == mode {
            // Toggle direction if same mode
            self.sort_ascending = !self.sort_ascending;
        } else {
            self.sort_mode = mode;
            self.sort_ascending = true;
        }
        self.sort_entries();
    }

    /// Toggle encoding detection mode
    pub fn toggle_detect_encoding(&mut self) {
        self.detect_encoding = !self.detect_encoding;
    }

    /// Where the selected entry is in the listing: `None` when nothing is
    /// selected or the selected file has left the listing.
    pub fn selected_index(&self) -> Option<usize> {
        let entries = &self.entries;
        self.selection
            .index(entries.len(), |i| entries[i].fs_entry.path.as_path())
    }

    /// Select the entry at `index` (`None`, or an index past the end,
    /// clears the selection).
    pub fn select_index(&mut self, index: Option<usize>) {
        self.selection = match index.and_then(|i| self.entries.get(i).map(|e| (i, e))) {
            Some((i, e)) => {
                crate::view::keyed_selection::KeyedSelection::at(i, e.fs_entry.path.clone())
            }
            None => Default::default(),
        };
    }

    /// Move selection up
    pub fn select_prev(&mut self) {
        match self.active_section {
            FileOpenSection::Navigation => {
                if self.selected_shortcut > 0 {
                    self.selected_shortcut -= 1;
                }
            }
            FileOpenSection::Files => {
                if let Some(idx) = self.selected_index() {
                    if idx > 0 {
                        self.select_index(Some(idx - 1));
                    }
                } else if !self.entries.is_empty() {
                    // No selection, select last entry
                    self.select_index(Some(self.entries.len() - 1));
                }
            }
        }
    }

    /// Move selection down
    pub fn select_next(&mut self) {
        match self.active_section {
            FileOpenSection::Navigation => {
                if self.selected_shortcut + 1 < self.shortcuts.len() {
                    self.selected_shortcut += 1;
                }
            }
            FileOpenSection::Files => {
                if let Some(idx) = self.selected_index() {
                    if idx + 1 < self.entries.len() {
                        self.select_index(Some(idx + 1));
                    }
                } else if !self.entries.is_empty() {
                    // No selection, select first entry
                    self.select_index(Some(0));
                }
            }
        }
    }

    /// Page up
    pub fn page_up(&mut self) {
        self.page(-1);
    }

    /// Page down
    pub fn page_down(&mut self) {
        self.page(1);
    }

    /// Move the selection `pages` pages, by the window the list was last
    /// laid out with. With nothing selected, a page up lands on the first
    /// entry and a page down on the last.
    fn page(&mut self, pages: i32) {
        if self.active_section != FileOpenSection::Files || self.entries.is_empty() {
            return;
        }
        let to = match self.selected_index() {
            Some(idx) => self.pager.target(idx, pages, self.entries.len()),
            None if pages < 0 => Some(0),
            None => Some(self.entries.len() - 1),
        };
        if let Some(to) = to {
            self.select_index(Some(to));
        }
    }

    /// Jump to first entry
    pub fn select_first(&mut self) {
        match self.active_section {
            FileOpenSection::Navigation => self.selected_shortcut = 0,
            FileOpenSection::Files => {
                if !self.entries.is_empty() {
                    self.select_index(Some(0));
                }
            }
        }
    }

    /// Jump to last entry
    pub fn select_last(&mut self) {
        match self.active_section {
            FileOpenSection::Navigation => {
                self.selected_shortcut = self.shortcuts.len().saturating_sub(1);
            }
            FileOpenSection::Files => {
                if !self.entries.is_empty() {
                    self.select_index(Some(self.entries.len() - 1));
                }
            }
        }
    }

    /// Get the currently selected entry (file or directory)
    pub fn selected_entry(&self) -> Option<&FileOpenEntry> {
        if self.active_section == FileOpenSection::Files {
            self.selected_index().and_then(|idx| self.entries.get(idx))
        } else {
            None
        }
    }

    /// Get the path to open/navigate to based on current selection
    pub fn get_selected_path(&self) -> Option<PathBuf> {
        match self.active_section {
            FileOpenSection::Navigation => self
                .shortcuts
                .get(self.selected_shortcut)
                .map(|s| s.path.clone()),
            FileOpenSection::Files => self
                .selected_index()
                .and_then(|idx| self.entries.get(idx))
                .map(|e| e.fs_entry.path.clone().into_path_buf()),
        }
    }

    /// Check if selected item is a directory
    pub fn selected_is_dir(&self) -> bool {
        match self.active_section {
            FileOpenSection::Navigation => true, // Shortcuts are always directories
            FileOpenSection::Files => self
                .selected_index()
                .and_then(|idx| self.entries.get(idx))
                .map(|e| e.fs_entry.is_dir())
                .unwrap_or(false),
        }
    }

    /// Count matching entries
    #[cfg(test)]
    pub fn matching_count(&self) -> usize {
        self.entries.iter().filter(|e| e.matches_filter).count()
    }
}

/// What confirming in the browser chooses, by what it was opened for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BrowseMode {
    /// Open File: a file is opened, and a new file's name makes it.
    Open,
    /// A plugin's `pickFile`: a file that exists is delivered; a name of
    /// nothing on disk is refused, since a pick has nothing to make.
    Pick,
    /// Switch Project: a folder is chosen.
    Folder,
    /// Save As: the path to save to.
    Save,
}

/// What a step of the browser leaves to the host showing it. The state and
/// the prompt's text are already changed; this is what the host does next.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Browse {
    /// Nothing more.
    Stay,
    /// The directory now browsed (`current_dir`, marked loading) is to be
    /// listed: its listing goes to [`FileOpenState::listed`].
    List(PathBuf),
    /// A file chosen, with the line and column typed after its name: opened
    /// (Open File), or delivered (a pick).
    File {
        path: PathBuf,
        line: Option<usize>,
        column: Option<usize>,
    },
    /// A new file's name typed (Open File): the file is made.
    Create(PathBuf),
    /// The path to save to (Save As).
    Save(PathBuf),
    /// Save As confirmed with no name typed or selected.
    SaveWithoutName,
    /// A folder chosen (Switch Project).
    Folder(PathBuf),
    /// The browser is given up.
    Cancel,
}

/// The browser's behaviour, whoever hosts it: the editor's prompt, or a
/// workspace server's hosted browser for a client that draws no tree of its
/// own. Each step reads and writes the prompt's text (`input`) and says what
/// the host does next ([`Browse`]); the filesystem it asks is the one being
/// browsed (`filesystem`), never the client's.
impl FileOpenState {
    /// Browse `dir`: marked loading until its listing comes
    /// ([`Self::listed`]).
    pub fn begin_listing(&mut self, dir: PathBuf) -> Browse {
        self.current_dir = dir.clone();
        self.loading = true;
        self.error = None;
        self.update_shortcuts();
        Browse::List(dir)
    }

    /// The listing of the directory browsed came (or failed): shown, the
    /// prompt's text filtering it.
    pub fn listed(&mut self, result: std::io::Result<Vec<DirEntry>>, input: &str) {
        match result {
            Ok(entries) => {
                self.set_entries(entries);
                // The filter selects its first match in the new entries.
                if !input.is_empty() {
                    self.apply_filter(input);
                }
            }
            Err(e) => self.set_error(e.to_string()),
        }
    }

    /// Go into `dir`, the prompt's text cleared, and the filter it drove:
    /// the new listing is built against the state's filter, and an empty
    /// prompt re-applies nothing on load, so a leftover filter would keep
    /// dimming non-matches and revealing the dotfiles it prefixes (#3874).
    pub fn navigate(&mut self, dir: PathBuf, input: &mut String) -> Browse {
        input.clear();
        self.filter.clear();
        self.begin_listing(dir)
    }

    /// Go up to the parent directory, if there is one.
    pub fn go_parent(&mut self, input: &mut String) -> Browse {
        match self.current_dir.parent().map(Path::to_path_buf) {
            Some(parent) => self.navigate(parent, input),
            None => Browse::Stay,
        }
    }

    /// One of the prompt's actions, as the browser reads it: `None` for one
    /// it leaves to the prompt (editing the text, moving its caret).
    pub fn on_action(
        &mut self,
        action: &crate::input::keybindings::Action,
        input: &mut String,
        mode: BrowseMode,
    ) -> Option<Browse> {
        use crate::input::keybindings::Action;
        Some(match action {
            Action::PromptSelectPrev => {
                self.select_prev();
                Browse::Stay
            }
            Action::PromptSelectNext => {
                self.select_next();
                Browse::Stay
            }
            Action::PromptPageUp => {
                self.page_up();
                Browse::Stay
            }
            Action::PromptPageDown => {
                self.page_down();
                Browse::Stay
            }
            // Home and End are the prompt's caret's.
            Action::PromptConfirm => self.confirm(input, mode),
            Action::PromptAcceptSuggestion => self.accept_suggestion(input),
            // Backspace with nothing typed goes up; with text, it deletes.
            Action::PromptBackspace if self.filter.is_empty() && input.is_empty() => {
                self.go_parent(input)
            }
            Action::PromptCancel => Browse::Cancel,
            _ => return None,
        })
    }

    /// Tab: the selected directory is gone into; the selected file's name
    /// becomes the prompt's text.
    pub fn accept_suggestion(&mut self, input: &mut String) -> Browse {
        let Some(e) = self.selected_index().and_then(|i| self.entries.get(i)) else {
            return Browse::Stay;
        };
        if e.fs_entry.is_dir() {
            let dir = e.fs_entry.path.clone().into_path_buf();
            return self.navigate(dir, input);
        }
        *input = e.fs_entry.name.clone();
        self.filter_typed(input)
    }

    /// The prompt's text changed: it filters the listing. A path typed or
    /// pasted into it (one with a separator) goes to the directory it
    /// names, if that is another existing one, and filters by its last part.
    pub fn filter_typed(&mut self, input: &mut String) -> Browse {
        let fs = self.filesystem.clone();
        // What separates is the browsed filesystem's business. On a POSIX
        // host a `\` is an ordinary character in a name, so only `/` counts;
        // on a Windows host both do.
        let style = fs.style();
        let is_separator = |c: char| c.is_ascii() && style.is_separator(c as u8);
        if input.contains(is_separator) {
            // Resolved by the filesystem being browsed: `~`, rooted-ness and
            // the join all belong to it, not to the client.
            let full_path = fs
                .resolve_typed_path(self.current_dir.as_host(), input)
                .into_path_buf();
            // The parent directory and the name, split under the same rules
            // (`Path::parent` splits a remote path on the client's
            // separator, which is the wrong place or no place at all).
            let (target_dir, filename) = if input.ends_with(is_separator) {
                (full_path.clone(), String::new())
            } else {
                let at = fs.at(full_path.as_host());
                let parent = at
                    .parent()
                    .map(|p| p.to_host_path_buf().into_path_buf())
                    .unwrap_or_else(|| full_path.clone());
                let name = at
                    .file_name()
                    .map(|n| n.to_string_lossy().to_string())
                    .unwrap_or_default();
                (parent, name)
            };
            let target_is_dir = fs.is_dir(target_dir.as_host()).unwrap_or(false);
            if target_is_dir && target_dir != self.current_dir {
                // The prompt keeps only the name: the directory is shown on
                // the browser's title.
                *input = filename;
                let list = self.begin_listing(target_dir);
                self.apply_filter(input);
                return list;
            }
        }
        self.apply_filter(input);
        Browse::Stay
    }

    /// Enter: what the prompt's text names, when it names something (a
    /// directory is gone into, a file chosen, a new name made), else the
    /// selected entry.
    pub fn confirm(&mut self, input: &mut String, mode: BrowseMode) -> Browse {
        let fs = self.filesystem.clone();
        let (path_input, line, column) = super::prompt_actions::parse_path_line_col(input);
        let current_dir = self.current_dir.clone();
        if !path_input.is_empty() {
            // Resolved by the filesystem being browsed, which need not be the
            // client's: it knows where `~` is, whether the typed path is
            // already rooted, and which separator to join with.
            let expanded_path = fs
                .resolve_typed_path(current_dir.as_host(), &path_input)
                .into_path_buf();
            // A prefix of the highlighted directory (typically a partial
            // dotfile name) is a filter, not a new filename.
            let names_new_file =
                should_create_new_file(&path_input) && !self.highlighted_dir_extends(&path_input);
            // Asked of that filesystem too: `Path::is_dir` / `Path::is_file`
            // stat the client, so a remote directory was taken for a new
            // file name, and a path the client happens to have was browsed
            // into while the host had nothing there.
            let is_dir = fs.is_dir(expanded_path.as_host()).unwrap_or(false);
            let is_file = fs.is_file(expanded_path.as_host()).unwrap_or(false);
            match mode {
                BrowseMode::Folder if is_dir => return Browse::Folder(expanded_path),
                _ if is_dir => return self.navigate(expanded_path, input),
                BrowseMode::Save => return Browse::Save(expanded_path),
                // A file that exists: chosen directly (a pasted path, before
                // its directory's listing came).
                BrowseMode::Open | BrowseMode::Pick if is_file => {
                    return Browse::File {
                        path: expanded_path,
                        line,
                        column,
                    }
                }
                // A pick has nothing to make: a name of nothing on disk is
                // refused, the browser staying open with the text as typed.
                BrowseMode::Pick if names_new_file => return Browse::Stay,
                BrowseMode::Open if names_new_file => return Browse::Create(expanded_path),
                // A name that is neither: a filter, and the selected entry
                // is what is confirmed (`bar` for `bar.txt`).
                _ => {}
            }
        }
        let Some(path) = self.get_selected_path() else {
            return match mode {
                BrowseMode::Save => Browse::SaveWithoutName,
                BrowseMode::Folder => Browse::Folder(current_dir),
                BrowseMode::Open | BrowseMode::Pick => Browse::Stay,
            };
        };
        match (self.selected_is_dir(), mode) {
            (true, BrowseMode::Folder) => Browse::Folder(path),
            (true, _) => self.navigate(path, input),
            (false, BrowseMode::Save) => Browse::Save(path),
            (false, BrowseMode::Open | BrowseMode::Pick) => Browse::File {
                path,
                line: None,
                column: None,
            },
            // A file is no folder: nothing.
            (false, BrowseMode::Folder) => Browse::Stay,
        }
    }

    /// Whether the highlighted entry is a directory whose name starts with
    /// `input` (case-insensitively, like the filter).
    fn highlighted_dir_extends(&self, input: &str) -> bool {
        self.selected_entry().is_some_and(|e| {
            e.fs_entry.is_dir()
                && e.fs_entry
                    .name
                    .to_lowercase()
                    .starts_with(&input.to_lowercase())
        })
    }

    /// A checkbox flipped. Hidden files are listed again from the
    /// directory, with or without them.
    pub fn toggle(&mut self, t: Toggle) -> Browse {
        match t {
            Toggle::ShowHidden => {
                self.show_hidden = !self.show_hidden;
                let dir = self.current_dir.clone();
                self.begin_listing(dir)
            }
            Toggle::DetectEncoding => {
                self.toggle_detect_encoding();
                Browse::Stay
            }
        }
    }

    /// A navigation shortcut pressed: the keyboard's section follows the
    /// press, and the browser goes where the shortcut points.
    pub fn press_shortcut(&mut self, index: usize, input: &mut String) -> Browse {
        let Some(path) = self.shortcuts.get(index).map(|sc| sc.path.clone()) else {
            return Browse::Stay;
        };
        self.active_section = FileOpenSection::Navigation;
        self.selected_shortcut = index;
        self.navigate(path, input)
    }

    /// An entry row clicked: it is the selection, and its name is the
    /// prompt's text.
    pub fn select_entry(&mut self, index: usize, input: &mut String) {
        let Some(name) = self.entries.get(index).map(|e| e.fs_entry.name.clone()) else {
            return;
        };
        self.active_section = FileOpenSection::Files;
        self.select_index(Some(index));
        *input = name;
    }

    /// An entry row double-clicked: confirmed. In Switch Project, a
    /// directory is gone into, as a file manager would, rather than chosen
    /// as the project at once (Enter, or a typed path, chooses it).
    pub fn activate_entry(&mut self, index: usize, input: &mut String, mode: BrowseMode) -> Browse {
        self.select_entry(index, input);
        if mode == BrowseMode::Folder {
            let dir = self
                .entries
                .get(index)
                .filter(|e| e.fs_entry.is_dir())
                .map(|e| e.fs_entry.path.clone().into_path_buf());
            if let Some(dir) = dir {
                return self.navigate(dir, input);
            }
        }
        self.confirm(input, mode)
    }

    /// The browser as the shell describes it, `height` rows tall: what the
    /// editor's prompt and a hosted browser both draw. `shortcut_of` names
    /// the key bound to an action in the prompt's context; `hover` is the
    /// control the pointer is over.
    pub fn description(
        &self,
        height: u16,
        shortcut_of: impl Fn(crate::input::keybindings::Action) -> Option<String>,
        hover: Option<BrowserPart>,
    ) -> crate::view::shell::file_browser::Browser {
        use crate::input::keybindings::Action;
        use crate::view::shell::file_browser::{
            Browser, Entries, Entry, Listing, Shortcut, ToggleItem,
        };
        // The label is localized; the mnemonic is wherever its `E` landed,
        // or nowhere.
        let detect = t!("file_browser.detect_encoding").to_string();
        let toggles = vec![
            ToggleItem {
                id: Toggle::ShowHidden,
                label: t!("file_browser.show_hidden").to_string(),
                mnemonic: None,
                shortcut: shortcut_of(Action::FileBrowserToggleHidden),
                active: self.show_hidden,
            },
            ToggleItem {
                id: Toggle::DetectEncoding,
                mnemonic: detect.find('E'),
                label: detect,
                shortcut: shortcut_of(Action::FileBrowserToggleDetectEncoding),
                active: self.detect_encoding,
            },
        ];
        let listing = if self.loading {
            Listing::Loading
        } else if let Some(e) = &self.error {
            Listing::Error(e.clone())
        } else {
            // A handle on the model's listing: the window's entries are
            // formatted when the list asks for them, and only those.
            Listing::Entries(Entries::new(
                self.entries.clone(),
                self.entries.len(),
                |v, i| v[i].fs_entry.path.to_string_lossy().into_owned(),
                |v, i| {
                    let e = &v[i];
                    let meta = e.fs_entry.metadata.as_ref();
                    Entry {
                        id: e.fs_entry.path.to_string_lossy().into_owned(),
                        name: e.fs_entry.name.clone(),
                        is_dir: e.fs_entry.is_dir(),
                        is_symlink: e.fs_entry.is_symlink(),
                        size: (!e.fs_entry.is_dir())
                            .then(|| meta.map(|m| format_size(m.size)))
                            .flatten(),
                        modified: meta.and_then(|m| m.modified).map(format_modified),
                        matches: e.matches_filter,
                    }
                },
                |v, i| v[i].matches_filter,
            ))
        };
        let files = self.active_section == FileOpenSection::Files;
        Browser {
            height,
            dir: self.current_dir.clone(),
            toggles,
            shortcuts: self
                .shortcuts
                .iter()
                .map(|s| Shortcut {
                    label: s.label.clone(),
                    description: s.description.clone(),
                })
                .collect(),
            selected_shortcut: (!files).then_some(self.selected_shortcut),
            sort: self.sort_mode,
            ascending: self.sort_ascending,
            listing,
            selected: files.then_some(self.selected_index()).flatten(),
            hover,
            pager: self.pager.clone(),
        }
    }
}

/// Where a browser opened for a pick starts: the directory asked for (a
/// relative one under `working_dir`), else the active file's, else
/// `working_dir`.
pub fn pick_anchor(
    directory: Option<&str>,
    active_file: Option<&Path>,
    working_dir: &Path,
) -> PathBuf {
    match directory.map(PathBuf::from) {
        Some(dir) if dir.is_absolute() => dir,
        Some(dir) => working_dir.join(dir),
        None => active_file
            .and_then(Path::parent)
            .map(Path::to_path_buf)
            .unwrap_or_else(|| working_dir.to_path_buf()),
    }
}

/// Whether typed text looks like a file's name to make: it has an extension
/// or a path separator.
fn should_create_new_file(input: &str) -> bool {
    let has_extension = input.rfind('.').is_some_and(|pos| {
        // Something after the dot that is not a path separator.
        let after_dot = &input[pos + 1..];
        !after_dot.is_empty() && !after_dot.contains('/') && !after_dot.contains('\\')
    });
    let has_path_separator = input.contains('/') || input.contains('\\');
    has_extension || has_path_separator
}

/// Format file size in human-readable form
pub fn format_size(size: u64) -> String {
    const KB: u64 = 1024;
    const MB: u64 = KB * 1024;
    const GB: u64 = MB * 1024;

    if size >= GB {
        format!("{:.1} GB", size as f64 / GB as f64)
    } else if size >= MB {
        format!("{:.1} MB", size as f64 / MB as f64)
    } else if size >= KB {
        format!("{:.1} KB", size as f64 / KB as f64)
    } else {
        format!("{} B", size)
    }
}

/// Format timestamp in relative or absolute form
pub fn format_modified(time: SystemTime) -> String {
    let now = SystemTime::now();
    match now.duration_since(time) {
        Ok(duration) => {
            let secs = duration.as_secs();
            if secs < 60 {
                "just now".to_string()
            } else if secs < 3600 {
                format!("{} min ago", secs / 60)
            } else if secs < 86400 {
                format!("{} hr ago", secs / 3600)
            } else if secs < 86400 * 7 {
                format!("{} days ago", secs / 86400)
            } else {
                // Format as date
                let datetime: chrono::DateTime<chrono::Local> = time.into();
                datetime.format("%Y-%m-%d").to_string()
            }
        }
        Err(_) => {
            // Time is in the future
            let datetime: chrono::DateTime<chrono::Local> = time.into();
            datetime.format("%Y-%m-%d").to_string()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;

    fn test_filesystem() -> Arc<dyn FileSystem + Send + Sync> {
        Arc::new(StdFileSystem)
    }

    fn make_entry(name: &str, is_dir: bool) -> DirEntry {
        DirEntry::new(
            HostPathBuf::from_path_buf(PathBuf::from(format!("/test/{}", name))),
            name.to_string(),
            if is_dir {
                EntryType::Directory
            } else {
                EntryType::File
            },
        )
    }

    fn make_entry_with_size(name: &str, size: u64) -> DirEntry {
        make_entry(name, false).with_metadata(crate::model::filesystem::FileMetadata::new(size))
    }

    #[test]
    fn test_sort_by_name() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("zebra.txt", false),
            make_entry("alpha.txt", false),
            make_entry("beta", true),
        ]);

        assert_eq!(state.entries[0].fs_entry.name, "beta"); // Dir first
        assert_eq!(state.entries[1].fs_entry.name, "alpha.txt");
        assert_eq!(state.entries[2].fs_entry.name, "zebra.txt");
    }

    #[test]
    fn test_sort_by_size() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.sort_mode = SortMode::Size;
        state.set_entries(vec![
            make_entry_with_size("big.txt", 1000),
            make_entry_with_size("small.txt", 100),
            make_entry_with_size("medium.txt", 500),
        ]);

        assert_eq!(state.entries[0].fs_entry.name, "small.txt");
        assert_eq!(state.entries[1].fs_entry.name, "medium.txt");
        assert_eq!(state.entries[2].fs_entry.name, "big.txt");
    }

    #[test]
    fn test_filter() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("foo.txt", false),
            make_entry("bar.txt", false),
            make_entry("foobar.txt", false),
        ]);

        state.apply_filter("foo");

        // With fuzzy matching, matching entries are sorted by score and appear first
        // foo.txt has a better score (starts with "foo") than foobar.txt
        // Non-matching bar.txt appears last
        assert_eq!(state.entries[0].fs_entry.name, "foo.txt");
        assert!(state.entries[0].matches_filter);

        assert_eq!(state.entries[1].fs_entry.name, "foobar.txt");
        assert!(state.entries[1].matches_filter);

        assert_eq!(state.entries[2].fs_entry.name, "bar.txt");
        assert!(!state.entries[2].matches_filter);

        assert_eq!(state.matching_count(), 2);
    }

    #[test]
    fn test_filter_case_insensitive() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("README.md", false),
            make_entry("readme.txt", false),
            make_entry("other.txt", false),
        ]);

        state.apply_filter("readme");

        // Matching entries first (sorted by score), non-matching last
        // Both README.md and readme.txt match with similar scores
        assert!(state.entries[0].matches_filter);
        assert!(state.entries[1].matches_filter);

        assert_eq!(state.entries[2].fs_entry.name, "other.txt");
        assert!(!state.entries[2].matches_filter);
    }

    #[test]
    fn test_hidden_files() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.show_hidden = false;
        state.set_entries(vec![
            make_entry(".hidden", false),
            make_entry("visible.txt", false),
        ]);

        // Hidden file should be filtered out
        assert_eq!(state.entries.len(), 1);
        assert_eq!(state.entries[0].fs_entry.name, "visible.txt");
    }

    /// Issue #2407: a filter that prefixes a hidden file's name reveals it,
    /// even though "Show Hidden" is off, and clearing the filter hides it
    /// again. Typing "." prefixes every dotfile, so it surfaces them all.
    #[test]
    fn test_prefix_filter_reveals_hidden() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.show_hidden = false;
        state.set_entries(vec![
            make_entry(".bashrc", false),
            make_entry(".config", true),
            make_entry("visible.txt", false),
        ]);

        // Hidden by default.
        assert!(
            !state.entries.iter().any(|e| e.fs_entry.name == ".bashrc"),
            "hidden file should not be listed before typing a dot"
        );

        // Typing "." prefixes every dotfile, surfacing the hidden entries.
        state.apply_filter(".");
        assert!(
            state.entries.iter().any(|e| e.fs_entry.name == ".bashrc"),
            "'.' should reveal hidden files"
        );
        assert!(
            state.entries.iter().any(|e| e.fs_entry.name == ".config"),
            "'.' should reveal hidden directories"
        );

        // Clearing the filter hides them again.
        state.apply_filter("");
        assert!(
            !state.entries.iter().any(|e| e.fs_entry.name == ".bashrc"),
            "clearing the filter should hide dotfiles again"
        );
    }

    /// A more specific prefix (e.g. ".bash") reveals only the hidden files it
    /// prefixes — `.bashrc` shows, `.gitignore` stays hidden.
    #[test]
    fn test_prefix_filter_reveals_only_matching_hidden_files() {
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.show_hidden = false;
        state.set_entries(vec![
            make_entry(".bashrc", false),
            make_entry(".gitignore", false),
            make_entry("visible.txt", false),
        ]);

        state.apply_filter(".bash");

        let bashrc = state
            .entries
            .iter()
            .find(|e| e.fs_entry.name == ".bashrc")
            .expect(".bashrc should be revealed by the '.bash' prefix");
        assert!(bashrc.matches_filter, ".bashrc should match '.bash'");

        // A hidden file the prefix does not reach stays out of the list.
        assert!(
            !state
                .entries
                .iter()
                .any(|e| e.fs_entry.name == ".gitignore"),
            ".gitignore is not prefixed by '.bash' and should stay hidden"
        );
    }

    /// A query that does not start with a dot never drags hidden files in,
    /// even if it would fuzzy-match them as a subsequence (e.g. "bash" is a
    /// subsequence of ".bashrc"). The reveal is prefix-based, so the leading
    /// dot must be typed explicitly.
    #[test]
    fn test_non_dot_filter_keeps_hidden_files_hidden() {
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.show_hidden = false;
        state.set_entries(vec![
            make_entry(".bashrc", false),
            make_entry("visible.txt", false),
        ]);

        state.apply_filter("bash");
        assert!(
            !state.entries.iter().any(|e| e.fs_entry.name == ".bashrc"),
            "a non-dot query must not reveal dotfiles"
        );
    }

    #[test]
    fn test_format_size() {
        assert_eq!(format_size(500), "500 B");
        assert_eq!(format_size(1024), "1.0 KB");
        assert_eq!(format_size(1536), "1.5 KB");
        assert_eq!(format_size(1048576), "1.0 MB");
        assert_eq!(format_size(1073741824), "1.0 GB");
    }

    #[test]
    fn test_navigation() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("a.txt", false),
            make_entry("b.txt", false),
            make_entry("c.txt", false),
        ]);

        // Initially no selection
        assert_eq!(state.selected_index(), None);

        // First down selects first entry
        state.select_next();
        assert_eq!(state.selected_index(), Some(0));

        state.select_next();
        assert_eq!(state.selected_index(), Some(1));

        state.select_next();
        assert_eq!(state.selected_index(), Some(2));

        state.select_next(); // Should stay at last
        assert_eq!(state.selected_index(), Some(2));

        state.select_prev();
        assert_eq!(state.selected_index(), Some(1));

        state.select_first();
        assert_eq!(state.selected_index(), Some(0));

        state.select_last();
        assert_eq!(state.selected_index(), Some(2));
    }

    /// Re-sorting moves the rows under the selection; the selection moves
    /// with its file rather than staying on the row number.
    #[test]
    fn a_resort_keeps_the_selected_file_selected() {
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("a.txt", false),
            make_entry("b.txt", false),
            make_entry("c.txt", false),
        ]);
        state.select_index(Some(0));
        assert_eq!(state.selected_entry().unwrap().fs_entry.name, "a.txt");

        // Name again: descending, so a.txt moves to the bottom.
        state.set_sort_mode(SortMode::Name);
        assert_eq!(state.selected_index(), Some(2));
        assert_eq!(state.selected_entry().unwrap().fs_entry.name, "a.txt");
    }

    #[test]
    fn test_fuzzy_filter() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("command_registry.rs", false),
            make_entry("commands.rs", false),
            make_entry("keybindings.rs", false),
            make_entry("mod.rs", false),
        ]);

        // Fuzzy match "cmdreg" should match "command_registry.rs"
        state.apply_filter("cmdreg");

        // command_registry.rs should match and be first
        assert!(state.entries[0].matches_filter);
        assert_eq!(state.entries[0].fs_entry.name, "command_registry.rs");

        // commands.rs might also match "cmd" part
        // Other files shouldn't match
        assert_eq!(state.matching_count(), 1);
    }

    #[test]
    fn test_fuzzy_filter_sparse_match() {
        // Use root path so no ".." entry is added
        let mut state = FileOpenState::new(PathBuf::from("/"), false, test_filesystem());
        state.set_entries(vec![
            make_entry("Save File", false),
            make_entry("Select All", false),
            make_entry("something_else.txt", false),
        ]);

        // "sf" should match "Save File" (S and F)
        state.apply_filter("sf");

        assert_eq!(state.matching_count(), 1);
        assert!(state.entries[0].matches_filter);
        assert_eq!(state.entries[0].fs_entry.name, "Save File");
    }
}
