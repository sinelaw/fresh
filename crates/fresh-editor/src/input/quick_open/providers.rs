//! Built-in Quick Open Providers
//!
//! This module contains the standard providers:
//! - FileProvider: Find files in the project (default, no prefix)
//! - CommandProvider: Command palette (prefix: ">")
//! - BufferProvider: Switch between open buffers (prefix: "#")
//! - GotoLineProvider: Go to a specific line (prefix: ":")

use super::{
    parse_goto_line_input, GotoLineTarget, QuickOpenContext, QuickOpenProvider, QuickOpenResult,
};
use crate::input::commands::Suggestion;
use crate::input::fuzzy::FuzzyMatcher;
use crate::services::project_files;
use crate::view::file_tree::ignore::CustomIgnore;
use fresh_editor_core::model::host_path::AsHostPath;
use fresh_i18n::t;

// ============================================================================
// Command Provider (prefix: ">")
// ============================================================================

/// Provider for the command palette
pub struct CommandProvider {
    /// Reference to the command registry for filtering
    command_registry:
        std::sync::Arc<std::sync::RwLock<crate::input::command_registry::CommandRegistry>>,
    /// Keybinding resolver for showing shortcuts
    keybinding_resolver:
        std::sync::Arc<std::sync::RwLock<crate::input::keybindings::KeybindingResolver>>,
}

impl CommandProvider {
    pub fn new(
        command_registry: std::sync::Arc<
            std::sync::RwLock<crate::input::command_registry::CommandRegistry>,
        >,
        keybinding_resolver: std::sync::Arc<
            std::sync::RwLock<crate::input::keybindings::KeybindingResolver>,
        >,
    ) -> Self {
        Self {
            command_registry,
            keybinding_resolver,
        }
    }
}

impl QuickOpenProvider for CommandProvider {
    fn prefix(&self) -> &str {
        ">"
    }

    fn suggestions(&self, query: &str, context: &QuickOpenContext) -> Vec<Suggestion> {
        let registry = self.command_registry.read().unwrap();
        let keybindings = self.keybinding_resolver.read().unwrap();

        registry.filter(
            query,
            context.key_context.clone(),
            &keybindings,
            context.has_selection,
            &context.custom_contexts,
            context.buffer_mode.as_deref(),
            context.has_lsp_config,
            context.buffer_caps,
        )
    }

    fn on_select(
        &self,
        suggestion: Option<&Suggestion>,
        _query: &str,
        _context: &QuickOpenContext,
    ) -> QuickOpenResult {
        let suggestion = match suggestion {
            Some(s) if !s.disabled => s,
            Some(_) => {
                return QuickOpenResult::Error(t!("status.command_not_available").to_string())
            }
            None => return QuickOpenResult::None,
        };

        let registry = self.command_registry.read().unwrap();
        // By identity, not by the label: a plugin command can share a
        // built-in's name, and the row the user chose is the one to run.
        let cmd = registry
            .get_all()
            .into_iter()
            .find(|c| c.id() == suggestion.id);

        let Some(cmd) = cmd else {
            return QuickOpenResult::None;
        };

        let action = cmd.action.clone();
        let name = cmd.name.clone();
        drop(registry);

        if let Ok(mut reg) = self.command_registry.write() {
            reg.record_usage(&name);
        }
        QuickOpenResult::ExecuteAction(action)
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

// ============================================================================
// Buffer Provider (prefix: "#")
// ============================================================================

/// Marks a suggestion value as a buffer-group leaf id rather than a buffer
/// id. The two are separate id spaces and would otherwise collide.
const GROUP_VALUE_PREFIX: &str = "group:";

/// Provider for switching between open buffers
pub struct BufferProvider;

impl BufferProvider {
    pub fn new() -> Self {
        Self
    }
}

impl Default for BufferProvider {
    fn default() -> Self {
        Self::new()
    }
}

impl QuickOpenProvider for BufferProvider {
    fn prefix(&self) -> &str {
        "#"
    }

    fn suggestions(&self, query: &str, context: &QuickOpenContext) -> Vec<Suggestion> {
        // Build the matcher once and reuse it across all buffers.
        let mut matcher = FuzzyMatcher::new(query);
        let mut scored: Vec<(Suggestion, i32, usize)> = context
            .open_buffers
            .iter()
            // Virtual buffers (plugin panels) have no path but should still be
            // listed; file buffers without a path are unnamed scratch buffers.
            .filter(|buf| buf.is_virtual || !buf.path.is_empty())
            .filter_map(|buf| {
                let m = matcher.match_target(&buf.name);
                if !m.matched {
                    return None;
                }

                let display_name = if buf.modified {
                    format!("{} [+]", buf.name)
                } else {
                    buf.name.clone()
                };

                // A group entry is selected by its leaf id, not a buffer
                // id, so the two namespaces are kept apart in the value.
                let value = match buf.group_leaf {
                    Some(leaf) => format!("{GROUP_VALUE_PREFIX}{leaf}"),
                    None => buf.id.to_string(),
                };
                // The value is the row's identity too: a buffer id, or a
                // group's leaf in its own namespace.
                let suggestion = Suggestion::new(value.clone(), display_name)
                    .with_description(buf.path.clone())
                    .with_value(value);
                Some((suggestion, m.score, buf.id))
            })
            .collect();

        // Sort by score (higher is better), then by ID (lower = older = higher priority when tied)
        scored.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.2.cmp(&b.2)));
        scored.into_iter().map(|(s, _, _)| s).collect()
    }

    fn on_select(
        &self,
        suggestion: Option<&Suggestion>,
        _query: &str,
        _context: &QuickOpenContext,
    ) -> QuickOpenResult {
        let Some(value) = suggestion.and_then(|s| s.value.as_deref()) else {
            return QuickOpenResult::None;
        };
        match value.strip_prefix(GROUP_VALUE_PREFIX) {
            Some(leaf) => leaf
                .parse::<usize>()
                .map(QuickOpenResult::ShowBufferGroup)
                .unwrap_or(QuickOpenResult::None),
            None => value
                .parse::<usize>()
                .map(QuickOpenResult::ShowBuffer)
                .unwrap_or(QuickOpenResult::None),
        }
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

// ============================================================================
// Go to Line Provider (prefix: ":")
// ============================================================================

/// Provider for jumping to a specific line number
pub struct GotoLineProvider;

impl GotoLineProvider {
    pub fn new() -> Self {
        Self
    }
}

impl Default for GotoLineProvider {
    fn default() -> Self {
        Self::new()
    }
}

impl QuickOpenProvider for GotoLineProvider {
    fn prefix(&self) -> &str {
        ":"
    }

    fn suggestions(&self, query: &str, _context: &QuickOpenContext) -> Vec<Suggestion> {
        if query.is_empty() {
            return vec![Suggestion::disabled(
                "status:goto-line-hint",
                t!("quick_open.goto_line_hint").to_string(),
            )
            .with_description(t!("quick_open.goto_line_desc").to_string())];
        }

        // A bare sign isn't yet a valid number — show a hint and wait for digits.
        if query == "-" || query == "+" {
            return vec![Suggestion::disabled(
                "status:relative-line-hint",
                t!("quick_open.goto_line_hint").to_string(),
            )
            .with_description(t!("quick_open.relative_line_desc").to_string())];
        }

        match parse_goto_line_input(query) {
            Some(target) => {
                let label = match target {
                    GotoLineTarget::Absolute(n) => {
                        t!("quick_open.goto_line", line = n.to_string()).to_string()
                    }
                    GotoLineTarget::Relative(d) => {
                        // Format with explicit sign so "+3" reads back as "+3", not "3".
                        t!("quick_open.goto_line", line = format!("{:+}", d)).to_string()
                    }
                };
                vec![Suggestion::new(format!("line:{query}"), label)
                    .with_description(t!("quick_open.press_enter").to_string())
                    .with_value(query.to_string())]
            }
            None => vec![Suggestion::disabled(
                "status:invalid-line",
                t!("quick_open.invalid_line").to_string(),
            )
            .with_description(query.to_string())],
        }
    }

    fn on_select(
        &self,
        suggestion: Option<&Suggestion>,
        _query: &str,
        _context: &QuickOpenContext,
    ) -> QuickOpenResult {
        suggestion
            .and_then(|s| s.value.as_deref())
            .and_then(parse_goto_line_input)
            .map(QuickOpenResult::GotoLine)
            .unwrap_or(QuickOpenResult::None)
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

// ============================================================================
// File Provider (default, no prefix)
// ============================================================================

const MAX_FILES: usize = 50_000;

/// A single file entry in the Quick Open file list.
#[derive(Clone, Debug)]
pub struct FileEntry {
    relative_path: String,
    frecency_score: f64,
}

#[derive(Clone)]
struct FrecencyData {
    access_count: u32,
    last_access: std::time::Instant,
}

/// Shared state between the FileProvider and its background loading task.
///
/// Wrapped in a single `Arc<Mutex<>>` to keep the FileProvider struct flat.
struct FileCache {
    /// The cached file list, or `None` if not yet loaded.
    files: Option<std::sync::Arc<Vec<FileEntry>>>,
    /// Whether a background load is in progress.
    loading: bool,
    /// The cwd the cached `files` (and the in-progress load) belong
    /// to. A cache hit only counts when this matches the requested
    /// cwd — otherwise switching windows/projects would keep serving
    /// the first project's files. Late-arriving results for a stale
    /// cwd are dropped on the same check.
    loaded_cwd: Option<String>,
    /// Counts loads started: each load's results carry the number it was
    /// started under, and only the latest load's are kept. A visibility or
    /// pattern change reloads the same cwd, so the cwd alone can't tell a
    /// stale load's late results from the current one's.
    generation: u64,
    /// The latest load's cancel flag. Each load gets its own, so starting a
    /// new one can't revive one that was told to stop.
    cancel: std::sync::Arc<std::sync::atomic::AtomicBool>,
    /// Set when the file finder opens: the cached list was built at some
    /// earlier point and the tree may have moved under it since. The next
    /// request for the list serves the cached entries *and* starts a reload,
    /// so the user waits for no walk but also never holds a list that only a
    /// restart can refresh.
    ///
    /// A load already in flight satisfies the mark — it was started no
    /// earlier than the previous time the finder opened.
    stale: bool,
    /// Whether `files` is a *complete* list rather than a partial snapshot
    /// from a walk still in progress. A cancelled walk can leave a short list
    /// behind, so "there are entries" is not the same as "the list is whole":
    /// partial suppression and the scanning indicator both key off this.
    complete: bool,
    /// Whether the in-flight load is refreshing a list that is already on
    /// screen and complete. Such a load's partial results are dropped: swapping a
    /// complete list for a growing prefix of a new walk makes rows the user
    /// is reading vanish and come back.
    revalidating: bool,
}

/// Provider for finding files in the project.
///
/// Lists the files [`project_files`] defines: `git ls-files` via
/// [`ProcessSpawner`] as the fast path (respects `.gitignore` unless the
/// explorer shows gitignored files, works on remote hosts), then a recursive
/// directory walk via the [`FileSystem`] trait.
///
/// [`project_files`]: crate::services::project_files
///
/// File enumeration runs on a background thread to avoid blocking the UI.
/// When the cache is empty, `suggestions()` returns a "Loading…" placeholder
/// and kicks off a background task.  When the task finishes it sends an
/// `AsyncMessage::QuickOpenFilesLoaded` which the editor handles by calling
/// `set_cache()` and refreshing the prompt.
#[derive(Clone)]
pub struct FileProvider {
    cache: std::sync::Arc<std::sync::Mutex<FileCache>>,
    frecency: std::sync::Arc<std::sync::RwLock<std::collections::HashMap<String, FrecencyData>>>,
    filesystem: std::sync::Arc<dyn crate::model::filesystem::FileSystem + Send + Sync>,
    process_spawner: std::sync::Arc<dyn crate::services::remote::ProcessSpawner>,
    runtime: Option<crate::services::runtime::LiveRuntime>,
    async_sender: Option<std::sync::mpsc::Sender<crate::services::async_bridge::AsyncMessage>>,
    show_hidden: std::sync::Arc<std::sync::atomic::AtomicBool>,
    /// List files `.gitignore` leaves out too (Git repos only).
    include_gitignored: std::sync::Arc<std::sync::atomic::AtomicBool>,
    /// `file_explorer.custom_ignore_patterns`, as `.gitignore` lines.
    custom_ignore_patterns: std::sync::Arc<std::sync::Mutex<Vec<String>>>,
}

/// Whether a reload over this cache is refreshing a list that is already
/// complete on screen — the only case where the walk's partial snapshots must
/// be dropped rather than shown.
///
/// "Has entries" is not enough: a cancelled walk can leave a short list, and a
/// walk still arriving leaves a growing one. Dropping partials over either
/// would strand the finder on that short list for the length of the reload.
fn refreshing_complete_list(cache: &FileCache) -> bool {
    cache.files.is_some() && cache.complete
}

impl FileProvider {
    /// Rows the file finder hands to the palette for one keystroke. The
    /// palette shows ten at a time and the list is re-ranked on every
    /// keystroke, so scoring more than this buys nothing a user can see.
    ///
    /// The cap is a *ranking* cut (fuzzy score + frecency), not a slice of
    /// the path tree, which is why [`QuickOpenProvider::suggestions_capped`]
    /// has to report when it bit.
    const MAX_RESULTS: usize = 100;

    /// Files [`Self::probe_prefix`] reports for one directory. A directory
    /// with more than this is reported as cut short, because the rows that
    /// survive are in `read_dir` order — not a slice of anything a caller
    /// reasoning about the match set could rely on.
    const PROBE_MAX_ENTRIES: usize = 50;

    pub fn new(
        filesystem: std::sync::Arc<dyn crate::model::filesystem::FileSystem + Send + Sync>,
        process_spawner: std::sync::Arc<dyn crate::services::remote::ProcessSpawner>,
        runtime: Option<crate::services::runtime::LiveRuntime>,
        async_sender: Option<std::sync::mpsc::Sender<crate::services::async_bridge::AsyncMessage>>,
    ) -> Self {
        Self {
            cache: std::sync::Arc::new(std::sync::Mutex::new(FileCache {
                files: None,
                loading: false,
                loaded_cwd: None,
                generation: 0,
                cancel: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)),
                stale: false,
                revalidating: false,
                complete: false,
            })),
            frecency: std::sync::Arc::new(std::sync::RwLock::new(std::collections::HashMap::new())),
            filesystem,
            process_spawner,
            runtime,
            async_sender,
            show_hidden: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)),
            include_gitignored: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)),
            custom_ignore_patterns: std::sync::Arc::new(std::sync::Mutex::new(Vec::new())),
        }
    }

    /// Match the project explorer's hidden-file setting for non-Git walks.
    /// A change makes the existing file list stale.
    pub fn set_visibility(&self, show_hidden: bool) {
        use std::sync::atomic::Ordering::Relaxed;
        let hidden_changed = self.show_hidden.swap(show_hidden, Relaxed) != show_hidden;
        if hidden_changed {
            self.clear_cache();
        }
    }

    /// Match the project explorer showing gitignored files (Show Gitignored
    /// Files on, or `respect_gitignore` off) in Git repos. A change makes the
    /// existing file list stale.
    pub fn set_include_gitignored(&self, include_gitignored: bool) {
        use std::sync::atomic::Ordering::Relaxed;
        if self.include_gitignored.swap(include_gitignored, Relaxed) != include_gitignored {
            self.clear_cache();
        }
    }

    /// Leave out what `file_explorer.custom_ignore_patterns` ignores. A change
    /// makes the existing file list stale.
    pub fn set_custom_ignore_patterns(&self, patterns: &[String]) {
        let changed = match self.custom_ignore_patterns.lock() {
            Ok(mut current) if current.as_slice() != patterns => {
                *current = patterns.to_vec();
                true
            }
            _ => false,
        };
        if changed {
            self.clear_cache();
        }
    }

    fn custom_ignore(&self, cwd: &str) -> CustomIgnore {
        let patterns = self
            .custom_ignore_patterns
            .lock()
            .map(|p| p.clone())
            .unwrap_or_default();
        CustomIgnore::new(std::path::Path::new(cwd), &patterns)
    }

    /// Re-point this provider at a new authority's filesystem + process
    /// spawner (e.g. after `setAuthority` / a remote attach swaps the backend).
    ///
    /// The spawner is the important one: quick-open's fast path is
    /// `git ls-files` through `process_spawner`, so a stale *local* spawner
    /// would list host files in a remote session. The cached file list is from
    /// the old backend, so it's cleared (which also cancels any in-flight walk).
    pub fn set_backends(
        &mut self,
        filesystem: std::sync::Arc<dyn crate::model::filesystem::FileSystem + Send + Sync>,
        process_spawner: std::sync::Arc<dyn crate::services::remote::ProcessSpawner>,
    ) {
        self.filesystem = filesystem;
        self.process_spawner = process_spawner;
        self.clear_cache();
    }

    /// Clear the file cache (e.g., after file system changes).
    pub fn clear_cache(&self) {
        if let Ok(mut c) = self.cache.lock() {
            c.cancel.store(true, std::sync::atomic::Ordering::Relaxed);
            c.generation += 1;
            c.files = None;
            c.loading = false;
            c.loaded_cwd = None;
            // Nothing is cached to be stale, and the next load starts cold.
            c.stale = false;
            c.revalidating = false;
            c.complete = false;
        }
    }

    /// Mark the cached file list as possibly out of date without discarding
    /// it, so the next request for it serves the cached entries and starts a
    /// reload in the background.
    ///
    /// Called when the file finder opens. The list is loaded once per cwd and
    /// nothing else invalidates it, so a file created outside the editor —
    /// `git switch`, a scaffolding tool, another editor — stayed invisible to
    /// the finder until the editor was restarted (issue #3765). Only files
    /// under a subdirectory went missing in practice: for a name typed at the
    /// project root [`Self::probe_prefix`] reads the directory directly and
    /// never consults this cache.
    ///
    /// Unlike [`Self::clear_cache`] this keeps the entries, because the
    /// finder is wired to avoid making the user wait on a walk: dropping them
    /// would put "Loading files…" in front of every open on a large project.
    pub fn mark_stale(&self) {
        if let Ok(mut c) = self.cache.lock() {
            c.stale = true;
        }
    }

    /// Cancel any in-progress background file load.
    /// Called when the user closes Quick Open so we don't keep walking.
    pub fn cancel_loading(&self) {
        if let Ok(mut c) = self.cache.lock() {
            c.cancel.store(true, std::sync::atomic::Ordering::Relaxed);
            // Retire the load as well as stopping it: bumping the generation
            // makes `set_cache` / `set_partial_cache` reject anything it still
            // sends. `walk_dir_with_updates` delivers its final `complete`
            // result without re-checking the cancel flag, and that result is
            // whatever prefix the walk had reached — empty, for a walk
            // cancelled early. Without this it would replace a good cached
            // list with that prefix, which is worse than the staleness this
            // whole mechanism exists to fix.
            c.generation += 1;
            c.loading = false;
            c.revalidating = false;
        }
    }

    /// Update the file cache with final results from a completed
    /// background load. Dropped unless they come from the latest load
    /// (`generation`) for the cache's cwd — otherwise the user switched
    /// projects, or a setting changed, mid-load and they are stale.
    pub fn set_cache(&self, cwd: &str, generation: u64, files: std::sync::Arc<Vec<FileEntry>>) {
        if let Ok(mut c) = self.cache.lock() {
            if c.loaded_cwd.as_deref() != Some(cwd) || c.generation != generation {
                return;
            }
            c.files = Some(files);
            c.loading = false;
            c.revalidating = false;
            c.complete = true;
        }
    }

    /// Update the file cache with partial results while the background scan
    /// is still running.  Unlike [`set_cache`], this keeps `loading = true`.
    pub fn set_partial_cache(
        &self,
        cwd: &str,
        generation: u64,
        files: std::sync::Arc<Vec<FileEntry>>,
    ) {
        if let Ok(mut c) = self.cache.lock() {
            if c.loaded_cwd.as_deref() != Some(cwd) || c.generation != generation {
                return;
            }
            // Refreshing a list the user can already see: a growing prefix of
            // the new walk is a *smaller* list than the one on screen, so
            // showing it would drop rows and then bring them back. Partial
            // results exist to fill an empty finder; wait for the complete
            // one instead.
            if c.revalidating {
                return;
            }
            c.files = Some(files);
            c.complete = false;
            // Keep c.loading = true — the walk is still in progress.
        }
    }

    /// Whether the finder should report its list as still being built.
    ///
    /// A reload refreshing a list that is already complete on screen must not:
    /// every row is there, and saying otherwise adds a "Scanning…" row and —
    /// through [`QuickOpenProvider::suggestions_incomplete`] — turns Tab
    /// path-completion off for the length of the walk, on every open. Before
    /// the list was revalidated at all, a second open completed instantly;
    /// keeping this quiet is what preserves that.
    fn load_visible_as_scanning(&self) -> bool {
        self.cache
            .lock()
            .is_ok_and(|c| c.loading && !(c.complete && c.files.is_some()))
    }

    /// Record file access for frecency ranking
    pub fn record_access(&self, path: &str) {
        if let Ok(mut frecency) = self.frecency.write() {
            let entry = frecency.entry(path.to_string()).or_insert(FrecencyData {
                access_count: 0,
                last_access: std::time::Instant::now(),
            });
            entry.access_count += 1;
            entry.last_access = std::time::Instant::now();
        }
    }

    fn get_frecency_score(&self, path: &str) -> f64 {
        self.frecency
            .read()
            .ok()
            .and_then(|m| m.get(path).map(frecency_score))
            .unwrap_or(0.0)
    }

    /// Probe the filesystem directly for files matching `query` as a path
    /// prefix.  This is fast (typically one `read_dir` call) and provides
    /// immediate results even while the full recursive scan is in progress.
    ///
    /// For example, if `cwd` is `/` and `query` is `etc/hosts`, this will
    /// list `/etc/` and return every file whose name starts with `hosts`
    /// (e.g. `etc/hosts`, `etc/hosts.allow`, `etc/hosts.deny`).
    ///
    /// Dot files follow Show Hidden Files, except that a typed name starting
    /// with `.` matches dot files regardless, as shell completion does.
    /// Likewise, what `custom_ignore_patterns` leave out stays out unless the
    /// typed path goes into an ignored directory (`build/`), which is an
    /// explicit request for it. `.gitignore` is not consulted here.
    fn probe_prefix(&self, cwd: &str, query: &str) -> (Vec<FileEntry>, bool) {
        use std::path::Path;

        if query.is_empty() {
            return (vec![], false);
        }

        let show_hidden = self.show_hidden.load(std::sync::atomic::Ordering::Relaxed);
        let custom_ignore = self.custom_ignore(cwd);
        let left_out = |dir: &str, rel: &str| {
            let typed_into_ignored = !dir.is_empty() && custom_ignore.matches(Path::new(dir), true);
            !typed_into_ignored && custom_ignore.matches(Path::new(rel), false)
        };
        let abs_path = self
            .filesystem
            .at(Path::new(cwd).as_host())
            .join_rel(query)
            .into_path_buf();
        let mut results = Vec::new();

        // If the query points to a directory, list its file contents.
        if let Ok(entries) = self.filesystem.read_dir(abs_path.as_host()) {
            let query_trimmed = query.trim_end_matches('/');
            for entry in entries {
                if entry.is_file() && (show_hidden || !entry.name.starts_with('.')) {
                    let rel = format!("{}/{}", query_trimmed, entry.name);
                    if left_out(query_trimmed, &rel) {
                        continue;
                    }
                    results.push(FileEntry {
                        frecency_score: self.get_frecency_score(&rel),
                        relative_path: rel,
                    });
                }
            }
            let truncated = results.len() > Self::PROBE_MAX_ENTRIES;
            results.truncate(Self::PROBE_MAX_ENTRIES);
            return (results, truncated);
        }

        // Otherwise, list the parent directory and filter by the basename
        // prefix (e.g. query "etc/hosts" → parent "/etc", prefix "hosts").
        // Split under the filesystem's rules, not the client's: the last `/`
        // of a remote POSIX path is the split a Windows client would miss.
        let typed = self.filesystem.at(abs_path.as_host());
        let parent = match typed.parent() {
            Some(p) => p,
            None => return (results, false),
        };
        let basename = match typed.file_name().and_then(|n| n.to_str()) {
            Some(b) => b,
            None => return (results, false),
        };

        let Some(rel_parent) = self.filesystem.at(parent).rel_to(Path::new(cwd).as_host()) else {
            return (results, false);
        };

        let include_hidden = show_hidden || basename.starts_with('.');
        if let Ok(entries) = self.filesystem.read_dir(parent) {
            for entry in entries {
                if !include_hidden && entry.name.starts_with('.') {
                    continue;
                }
                if !entry.name.starts_with(basename) {
                    continue;
                }
                if entry.is_file() {
                    let rel = if rel_parent.is_empty() {
                        entry.name.clone()
                    } else {
                        format!("{}/{}", rel_parent, entry.name)
                    };
                    if left_out(&rel_parent, &rel) {
                        continue;
                    }
                    results.push(FileEntry {
                        frecency_score: self.get_frecency_score(&rel),
                        relative_path: rel,
                    });
                }
            }
        }

        (results, false)
    }

    /// Get the cached file list, or `None` if not yet loaded.
    ///
    /// If no cache exists and no load is in progress, spawns a background
    /// task that will populate the cache and notify the UI via
    /// `AsyncMessage::QuickOpenFilesLoaded`.
    fn get_or_start_loading(&self, cwd: &str) -> Option<std::sync::Arc<Vec<FileEntry>>> {
        let mut cache = self.cache.lock().ok()?;

        // A cache hit only counts for the cwd the files were loaded
        // under. When the cwd changed (the user switched windows /
        // projects), drop the stale list and reload — otherwise the
        // picker keeps showing the first project's files.
        let cwd_matches = cache.loaded_cwd.as_deref() == Some(cwd);
        if cwd_matches {
            if cache.loading {
                // A load for this cwd is already running. Closing the prompt
                // retires the load (`cancel_loading`), so one still running
                // here was started after this open's staleness mark — it
                // discharges the mark. Serve what there is (`None` while the
                // first load is still filling the cache, which shows
                // "Loading…").
                cache.stale = false;
                return cache.files.clone();
            }
            if !cache.stale {
                if let Some(files) = &cache.files {
                    return Some(std::sync::Arc::clone(files));
                }
            }
            // Nothing cached yet, or the list is stale and no load is
            // running: fall through to start one. A stale list is returned
            // below so the finder keeps showing results meanwhile.
        } else {
            // Stale cwd: cancel any in-flight load for the old cwd and
            // reset so the load below starts fresh for `cwd`.
            cache
                .cancel
                .store(true, std::sync::atomic::Ordering::Relaxed);
            cache.files = None;
            cache.loading = false;
        }

        // No usable cache for this cwd, not loading — kick off background load
        let serving = cache.files.clone();
        // Only a complete list may be refreshed silently. A partial one (left
        // by a walk that was cancelled, or still arriving) has to keep taking
        // the incremental updates, or the finder would sit on a short list for
        // the length of the walk.
        let refreshing_complete_list = refreshing_complete_list(&cache);
        cache.loaded_cwd = Some(cwd.to_string());
        cache.generation += 1;
        // The load starting here reflects the tree as of now, so it discharges
        // the staleness mark immediately rather than on completion — otherwise
        // every keystroke would start another walk.
        cache.stale = false;
        cache.revalidating = refreshing_complete_list;
        let generation = cache.generation;
        let (sender, runtime) = match (&self.async_sender, &self.runtime) {
            (Some(s), Some(rt)) => (s.clone(), rt.clone()),
            _ => {
                // No async support — fall back to synchronous load
                drop(cache);
                return self.load_files_sync(cwd);
            }
        };

        cache.loading = true;
        let cancel = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        cache.cancel = std::sync::Arc::clone(&cancel);
        let frecency = std::sync::Arc::clone(&self.frecency);
        let filesystem = std::sync::Arc::clone(&self.filesystem);
        let process_spawner = std::sync::Arc::clone(&self.process_spawner);
        let show_hidden = self.show_hidden.load(std::sync::atomic::Ordering::Relaxed);
        let include_gitignored = self
            .include_gitignored
            .load(std::sync::atomic::Ordering::Relaxed);
        let custom_ignore = self.custom_ignore(cwd);
        let cwd = cwd.to_string();

        runtime.spawn_blocking(move || {
            // Fast path: git ls-files returns everything at once.
            let listing = project_files::Listing {
                include_hidden: show_hidden,
                include_gitignored,
                custom_ignore: &custom_ignore,
            };
            if let Some(files) = project_files::git_files_blocking(
                &process_spawner,
                &*filesystem,
                std::path::Path::new(&cwd),
                listing,
                &cancel,
                MAX_FILES,
            ) {
                if cancel.load(std::sync::atomic::Ordering::Relaxed) {
                    return;
                }
                let frecency_map = frecency.read().ok();
                let entries: Vec<FileEntry> = files
                    .into_iter()
                    .map(|path| {
                        let score = frecency_map
                            .as_ref()
                            .and_then(|m| m.get(&path))
                            .map(frecency_score)
                            .unwrap_or(0.0);
                        FileEntry {
                            relative_path: path,
                            frecency_score: score,
                        }
                    })
                    .collect();
                // Send failure means the receiver has been dropped (editor
                // shutting down); nothing more to do since we return below.
                drop(sender.send(
                    crate::services::async_bridge::AsyncMessage::QuickOpenFilesLoaded {
                        cwd: cwd.clone(),
                        generation,
                        files: std::sync::Arc::new(entries),
                        complete: true,
                    },
                ));
                return;
            }

            // Slow path: directory walk with periodic incremental updates so
            // the UI can show partial results while the scan continues.
            walk_dir_with_updates(
                &*filesystem,
                &cwd,
                WalkReport {
                    sender: &sender,
                    generation,
                    // Building a snapshot every 300ms — a full clone of every
                    // path found so far — only to have the receiver drop it
                    // is pure waste, and each one also costs the UI a re-match
                    // over the cached list.
                    send_partials: !refreshing_complete_list,
                },
                &cancel,
                &frecency,
                show_hidden,
                &custom_ignore,
            );
        });

        // Whatever was cached stays on screen until the reload completes.
        serving
    }

    /// Synchronous fallback when no tokio runtime is available (e.g., tests).
    fn load_files_sync(&self, cwd: &str) -> Option<std::sync::Arc<Vec<FileEntry>>> {
        let generation = self.cache.lock().map(|c| c.generation).unwrap_or(0);
        let custom_ignore = self.custom_ignore(cwd);
        let files = self
            .try_git_files(cwd, &custom_ignore)
            .or_else(|| self.try_walk_dir(cwd, &custom_ignore))
            .unwrap_or_default();
        let entries: Vec<FileEntry> = files
            .into_iter()
            .map(|path| FileEntry {
                frecency_score: self.get_frecency_score(&path),
                relative_path: path,
            })
            .collect();

        let files = std::sync::Arc::new(entries);
        self.set_cache(cwd, generation, std::sync::Arc::clone(&files));
        Some(files)
    }

    /// Synchronous `try_git_files` — used by the sync fallback path.
    fn try_git_files(&self, cwd: &str, custom_ignore: &CustomIgnore) -> Option<Vec<String>> {
        let runtime = self.runtime.as_ref()?;
        let listing = project_files::Listing {
            include_hidden: self.show_hidden.load(std::sync::atomic::Ordering::Relaxed),
            include_gitignored: self
                .include_gitignored
                .load(std::sync::atomic::Ordering::Relaxed),
            custom_ignore,
        };
        project_files::git_files_with_handle(
            &self.process_spawner,
            runtime.handle(),
            &*self.filesystem,
            std::path::Path::new(cwd),
            listing,
            &std::sync::atomic::AtomicBool::new(false),
            MAX_FILES,
        )
    }

    /// Synchronous `try_walk_dir` — used by the sync fallback path.
    fn try_walk_dir(&self, cwd: &str, custom_ignore: &CustomIgnore) -> Option<Vec<String>> {
        let cancel = std::sync::atomic::AtomicBool::new(false);
        try_walk_dir_blocking(
            &*self.filesystem,
            cwd,
            &cancel,
            self.show_hidden.load(std::sync::atomic::Ordering::Relaxed),
            custom_ignore,
        )
    }
}

// ---------------------------------------------------------------------------
// Free functions used by both the sync path and the background task
// ---------------------------------------------------------------------------

/// Walk the directory tree via `FileSystem::walk` (blocking).
fn try_walk_dir_blocking(
    fs: &dyn crate::model::filesystem::FileSystem,
    cwd: &str,
    cancel: &std::sync::atomic::AtomicBool,
    show_hidden: bool,
    custom_ignore: &CustomIgnore,
) -> Option<Vec<String>> {
    use std::path::Path;

    let base = Path::new(cwd);
    let mut files = Vec::new();

    // Errors (e.g., root doesn't exist) are treated as "no files found".
    drop(project_files::walk_files(
        fs,
        base,
        show_hidden,
        custom_ignore,
        cancel,
        &mut |_, rel| {
            files.push(rel.to_string());
            files.len() < MAX_FILES
        },
    ));

    if files.is_empty() {
        None
    } else {
        Some(files)
    }
}

/// Minimum interval between incremental partial-result updates sent to the UI
/// during a directory walk.
const WALK_UPDATE_INTERVAL: std::time::Duration = std::time::Duration::from_millis(300);

/// Walk the directory tree, sending periodic partial updates to the UI so
/// fuzzy results can be recalculated as new files are discovered.
/// Where a walk sends its results, and whether the caller wants the
/// incremental ones. Grouped so the walk keeps a readable signature.
struct WalkReport<'a> {
    sender: &'a std::sync::mpsc::Sender<crate::services::async_bridge::AsyncMessage>,
    /// Stamped on every message so a superseded or retired load's results can
    /// be told apart from the current one's.
    generation: u64,
    /// Partial snapshots fill an *empty* finder. When the reload is
    /// refreshing a list that is already complete on screen the receiver
    /// drops them, so the walk does not build them in the first place.
    send_partials: bool,
}

fn walk_dir_with_updates(
    fs: &dyn crate::model::filesystem::FileSystem,
    cwd: &str,
    report: WalkReport<'_>,
    cancel: &std::sync::atomic::AtomicBool,
    frecency: &std::sync::RwLock<std::collections::HashMap<String, FrecencyData>>,
    show_hidden: bool,
    custom_ignore: &CustomIgnore,
) {
    use std::path::Path;
    let WalkReport {
        sender,
        generation,
        send_partials,
    } = report;

    let base = Path::new(cwd);
    let mut paths: Vec<String> = Vec::new();
    let mut last_send = std::time::Instant::now();
    let mut receiver_gone = false;

    // `walk` errors (e.g. root doesn't exist, permission denied at the
    // top level) are treated as "no files found" — any paths already
    // collected in `paths` are still surfaced via the final send below.
    if let Err(e) = project_files::walk_files(
        fs,
        base,
        show_hidden,
        custom_ignore,
        cancel,
        &mut |_, rel| {
            paths.push(rel.to_string());

            // Send a partial snapshot at regular intervals.
            if send_partials && last_send.elapsed() >= WALK_UPDATE_INTERVAL {
                let frecency_map = frecency.read().ok();
                let entries: Vec<FileEntry> = paths
                    .iter()
                    .map(|p| FileEntry {
                        frecency_score: frecency_map
                            .as_ref()
                            .and_then(|m| m.get(p).map(frecency_score))
                            .unwrap_or(0.0),
                        relative_path: p.clone(),
                    })
                    .collect();
                if sender
                    .send(
                        crate::services::async_bridge::AsyncMessage::QuickOpenFilesLoaded {
                            cwd: cwd.to_string(),
                            generation,
                            files: std::sync::Arc::new(entries),
                            complete: false,
                        },
                    )
                    .is_err()
                {
                    // Receiver dropped (editor shutting down) — stop walking
                    // so we don't waste CPU on results nobody will see.
                    receiver_gone = true;
                    return false;
                }
                last_send = std::time::Instant::now();
            }

            paths.len() < MAX_FILES
        },
    ) {
        tracing::debug!("Quick Open walk_files failed: {}", e);
    }

    if receiver_gone {
        return;
    }
    // A cancelled walk's `paths` is a truncated prefix, not the project. The
    // git fast path already declines to report one; so must this.
    if cancel.load(std::sync::atomic::Ordering::Relaxed) {
        return;
    }

    // Send the final complete result.  If this fails the editor is shutting
    // down — nothing we can do about that, so the error is ignored.
    let frecency_map = frecency.read().ok();
    let entries: Vec<FileEntry> = paths
        .into_iter()
        .map(|p| {
            let score = frecency_map
                .as_ref()
                .and_then(|m| m.get(&p).map(frecency_score))
                .unwrap_or(0.0);
            FileEntry {
                relative_path: p,
                frecency_score: score,
            }
        })
        .collect();
    drop(sender.send(
        crate::services::async_bridge::AsyncMessage::QuickOpenFilesLoaded {
            cwd: cwd.to_string(),
            generation,
            files: std::sync::Arc::new(entries),
            complete: true,
        },
    ));
}

/// Compute frecency score for a single entry.
fn frecency_score(data: &FrecencyData) -> f64 {
    let hours_since_access = data.last_access.elapsed().as_secs_f64() / 3600.0;
    let recency_weight = if hours_since_access < 4.0 {
        100.0
    } else if hours_since_access < 24.0 {
        70.0
    } else if hours_since_access < 24.0 * 7.0 {
        50.0
    } else if hours_since_access < 24.0 * 30.0 {
        30.0
    } else if hours_since_access < 24.0 * 90.0 {
        10.0
    } else {
        1.0
    };
    data.access_count as f64 * recency_weight
}

impl QuickOpenProvider for FileProvider {
    fn prefix(&self) -> &str {
        ""
    }

    fn suggestions(&self, query: &str, context: &QuickOpenContext) -> Vec<Suggestion> {
        // Strip :line:col suffix so fuzzy matching works when the user appends a jump target
        let (path_part, _, _) = super::parse_path_line_col(query);
        let search_query = if path_part.is_empty() {
            query
        } else {
            &path_part
        };

        // Show a clear error when the remote connection is lost
        if !self.filesystem.is_remote_connected() {
            return vec![Suggestion::disabled(
                "status:remote-lost",
                "Remote connection lost — cannot list files".to_string(),
            )];
        }

        // Get cached files (may be partial during an in-progress scan) or
        // kick off a background load.
        let files = self.get_or_start_loading(&context.cwd);
        let still_loading = self.load_visible_as_scanning();

        // Fast prefix probe: check the filesystem directly for the query
        // treated as a literal path prefix.  This gives instant results even
        // before the recursive scan reaches the relevant directory, and is
        // also valuable after the scan completes since the walk may have
        // stopped at MAX_FILES before reaching the target file.
        let (prefix_entries, probe_truncated) = if !search_query.is_empty() {
            self.probe_prefix(&context.cwd, search_query)
        } else {
            (vec![], false)
        };

        let has_files = files.as_ref().is_some_and(|f| !f.is_empty());

        if !has_files && prefix_entries.is_empty() {
            if still_loading {
                return vec![Suggestion::disabled(
                    "status:loading",
                    "Loading files…".to_string(),
                )];
            } else {
                return vec![Suggestion::disabled(
                    "status:no-files",
                    t!("quick_open.no_files").to_string(),
                )];
            }
        }

        let max_results = Self::MAX_RESULTS;

        // Collect prefix-probe paths for deduplication.
        let prefix_set: std::collections::HashSet<&str> = prefix_entries
            .iter()
            .map(|e| e.relative_path.as_str())
            .collect();

        // Score bonus applied to files confirmed to exist via the prefix probe.
        const PREFIX_PROBE_BOOST: i32 = 200;

        // Build one matcher and reuse it for every target on this keystroke.
        // The matcher owns the prepared pattern *and* two `Vec<char>` scratch
        // buffers, so neither query preparation nor per-target allocation
        // happens on the hot loop after its first iteration.
        let mut matcher = FuzzyMatcher::new(search_query);

        // We accumulate (path, score) pairs from both sources and merge.
        let mut scored: Vec<(String, i32)> = Vec::new();

        // 1) Prefix-probe results (filesystem-confirmed, high priority).
        for entry in &prefix_entries {
            let m = matcher.match_target(&entry.relative_path);
            let base_score = if m.matched { m.score } else { 0 };
            let frecency_boost = (entry.frecency_score / 100.0).min(20.0) as i32;
            scored.push((
                entry.relative_path.clone(),
                base_score + frecency_boost + PREFIX_PROBE_BOOST,
            ));
        }

        // 2) Cached file list (may be partial if scan is still running).
        if let Some(files) = &files {
            if search_query.is_empty() {
                let mut entries: Vec<_> = files.iter().map(|f| (f, 0i32)).collect();
                entries.sort_by(|a, b| {
                    b.0.frecency_score
                        .partial_cmp(&a.0.frecency_score)
                        .unwrap_or(std::cmp::Ordering::Equal)
                });
                entries.truncate(max_results);
                for (f, s) in entries {
                    scored.push((f.relative_path.clone(), s));
                }
            } else {
                for file in files.iter() {
                    // Skip entries already present from the prefix probe.
                    if prefix_set.contains(file.relative_path.as_str()) {
                        continue;
                    }
                    let m = matcher.match_target(&file.relative_path);
                    if !m.matched {
                        continue;
                    }
                    let frecency_boost = (file.frecency_score / 100.0).min(20.0) as i32;
                    let mut score = m.score + frecency_boost;
                    // Boost files whose relative path starts with the query —
                    // i.e. the query is a literal prefix of the path.
                    if file.relative_path.starts_with(search_query) {
                        score += PREFIX_PROBE_BOOST;
                    }
                    scored.push((file.relative_path.clone(), score));
                }
            }
        }

        scored.sort_by_key(|b| std::cmp::Reverse(b.1));
        scored.truncate(max_results);

        let mut suggestions: Vec<Suggestion> = scored
            .into_iter()
            .map(|(path, _)| Suggestion::new(format!("file:{path}"), path.clone()).with_value(path))
            .collect();

        if still_loading {
            let msg = if suggestions.is_empty() {
                "Loading files…"
            } else {
                "Scanning for more files…"
            };
            suggestions.push(Suggestion::disabled("status:scanning", msg.to_string()));
        } else if probe_truncated
            || files.as_ref().is_some_and(|f| {
                f.len() >= MAX_FILES || (search_query.is_empty() && f.len() > max_results)
            })
        {
            // The walk stops at `MAX_FILES` and reports itself complete, so
            // a full cache is the only sign it gave up early. With no query
            // only the first `max_results` files are listed, and the rest
            // are reached by typing (issue #3854).
            suggestions.push(Suggestion::disabled(
                "status:truncated",
                "More files than shown…".to_string(),
            ));
        }

        suggestions
    }

    /// Four things cut this list short, and a caller reasoning about the
    /// match set has to decline on all of them:
    ///
    /// - `scored.truncate(MAX_RESULTS)` in [`Self::suggestions`], so a full
    ///   house means matches may have been dropped. A query with exactly
    ///   `MAX_RESULTS` matches reports incomplete although nothing was lost:
    ///   the count cannot tell the two apart, and erring this way only costs
    ///   the caller its prefix completion.
    /// - a scan still running, which ships partial snapshots every 300ms.
    /// - [`Self::probe_prefix`] cutting a directory at `PROBE_MAX_ENTRIES`.
    /// - the walk stopping at `MAX_FILES`.
    ///
    /// The last three all leave a disabled `status:` row behind, which is
    /// also what puts them on screen, so one check covers them.
    fn suggestions_incomplete(&self, suggestions: &[Suggestion]) -> bool {
        suggestions.iter().filter(|s| !s.disabled).count() >= Self::MAX_RESULTS
            || suggestions
                .iter()
                .any(|s| s.disabled && s.id.starts_with("status:"))
    }

    fn on_select(
        &self,
        suggestion: Option<&Suggestion>,
        query: &str,
        _context: &QuickOpenContext,
    ) -> QuickOpenResult {
        let (path_part, line, column) = super::parse_path_line_col(query);

        // Use the selected suggestion's path if available
        if let Some(path) = suggestion.and_then(|s| s.value.as_deref()) {
            self.record_access(path);
            return QuickOpenResult::OpenFile {
                path: path.to_string(),
                line,
                column,
            };
        }

        // Fallback: direct path input with :line:col
        if line.is_some() && !path_part.is_empty() {
            self.record_access(&path_part);
            return QuickOpenResult::OpenFile {
                path: path_part,
                line,
                column,
            };
        }

        QuickOpenResult::None
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::input::quick_open::BufferInfo;

    fn make_test_context(cwd: &str) -> QuickOpenContext {
        QuickOpenContext {
            cwd: cwd.to_string(),
            open_buffers: vec![
                BufferInfo {
                    id: 1,
                    path: "/tmp/main.rs".to_string(),
                    name: "main.rs".to_string(),
                    modified: false,
                    is_virtual: false,
                    group_leaf: None,
                },
                BufferInfo {
                    id: 2,
                    path: "/tmp/lib.rs".to_string(),
                    name: "lib.rs".to_string(),
                    modified: true,
                    is_virtual: false,
                    group_leaf: None,
                },
            ],
            active_buffer_id: 1,
            active_buffer_path: Some("/tmp/main.rs".to_string()),
            has_selection: false,
            key_context: crate::input::keybindings::KeyContext::Normal,
            custom_contexts: std::collections::HashSet::new(),
            buffer_mode: None,
            has_lsp_config: true,
            buffer_caps: crate::app::buffer_capabilities::BufferCapabilities {
                has_buffer: true,
                is_text_buffer: true,
                editable: true,
                modified: true,
                has_path: true,
                any_modified: true,
            },
            relative_line_numbers: false,
        }
    }

    #[test]
    fn test_buffer_provider_suggestions() {
        let provider = BufferProvider::new();
        let context = make_test_context("/tmp");

        let suggestions = provider.suggestions("", &context);
        assert_eq!(suggestions.len(), 2);

        // Modified buffer should show [+]
        let lib_suggestion = suggestions
            .iter()
            .find(|s| s.text.contains("lib.rs"))
            .unwrap();
        assert!(lib_suggestion.text.contains("[+]"));
    }

    #[test]
    fn test_buffer_provider_filter() {
        let provider = BufferProvider::new();
        let context = make_test_context("/tmp");

        let suggestions = provider.suggestions("main", &context);
        assert_eq!(suggestions.len(), 1);
        assert!(suggestions[0].text.contains("main.rs"));
    }

    /// Issue #2373: virtual buffers (empty `path`, `is_virtual = true`) must be
    /// listed by the `#` switcher, while pathless non-virtual buffers stay out.
    #[test]
    fn test_buffer_provider_includes_virtual_buffers() {
        let provider = BufferProvider::new();
        let mut context = make_test_context("/tmp");
        context.open_buffers.push(BufferInfo {
            id: 3,
            path: String::new(),
            name: "*blame:lib.rs*".to_string(),
            modified: false,
            is_virtual: true,
            group_leaf: None,
        });
        // A pathless, non-virtual buffer (e.g. unnamed scratch) must NOT appear.
        context.open_buffers.push(BufferInfo {
            id: 4,
            path: String::new(),
            name: "scratch".to_string(),
            modified: false,
            is_virtual: false,
            group_leaf: None,
        });

        // Empty query lists everything that is eligible.
        let all = provider.suggestions("", &context);
        assert!(
            all.iter().any(|s| s.text.contains("*blame:lib.rs*")),
            "virtual buffer should be listed: {:?}",
            all.iter().map(|s| &s.text).collect::<Vec<_>>()
        );
        assert!(
            !all.iter().any(|s| s.text.contains("scratch")),
            "pathless non-virtual buffer should be excluded"
        );

        // The virtual buffer is reachable by a fuzzy query, carrying its id.
        let filtered = provider.suggestions("blame", &context);
        assert_eq!(filtered.len(), 1);
        assert!(filtered[0].text.contains("*blame:lib.rs*"));
        assert_eq!(filtered[0].value.as_deref(), Some("3"));
    }

    /// A buffer-group tab (the review-diff panels, say) is listed by its
    /// group name and selects to `ShowBufferGroup` — its member buffers are
    /// hidden from tabs, so the group is the only route back to it. The two
    /// id spaces must not be confused: a group leaf and a buffer can share a
    /// numeric id and still resolve to different results.
    #[test]
    fn test_buffer_provider_lists_and_selects_group_tabs() {
        let provider = BufferProvider::new();
        let mut context = make_test_context("/tmp");
        context.open_buffers.push(BufferInfo {
            id: 1,
            path: String::new(),
            name: "*Review Diff*".to_string(),
            modified: false,
            is_virtual: true,
            group_leaf: Some(1),
        });

        let filtered = provider.suggestions("Review", &context);
        assert_eq!(filtered.len(), 1);
        assert!(filtered[0].text.contains("*Review Diff*"));

        match provider.on_select(Some(&filtered[0]), "Review", &context) {
            QuickOpenResult::ShowBufferGroup(leaf) => assert_eq!(leaf, 1),
            other => panic!("expected ShowBufferGroup, got {other:?}"),
        }

        // A plain buffer with the same numeric id still resolves to a buffer.
        let main = provider.suggestions("main", &context);
        assert_eq!(main.len(), 1);
        match provider.on_select(Some(&main[0]), "main", &context) {
            QuickOpenResult::ShowBuffer(id) => assert_eq!(id, 1),
            other => panic!("expected ShowBuffer, got {other:?}"),
        }
    }

    #[test]
    fn test_goto_line_provider() {
        let provider = GotoLineProvider::new();
        let context = make_test_context("/tmp");

        // Valid line number
        let suggestions = provider.suggestions("42", &context);
        assert_eq!(suggestions.len(), 1);
        assert!(!suggestions[0].disabled);

        // Empty query shows hint
        let suggestions = provider.suggestions("", &context);
        assert_eq!(suggestions.len(), 1);
        assert!(suggestions[0].disabled);

        // Invalid input
        let suggestions = provider.suggestions("abc", &context);
        assert_eq!(suggestions.len(), 1);
        assert!(suggestions[0].disabled);
    }

    #[test]
    fn test_goto_line_on_select() {
        let provider = GotoLineProvider::new();
        let context = make_test_context("/tmp");

        let suggestions = provider.suggestions("42", &context);
        let result = provider.on_select(suggestions.first(), "42", &context);
        match result {
            QuickOpenResult::GotoLine(GotoLineTarget::Absolute(line)) => assert_eq!(line, 42),
            other => panic!("expected absolute GotoLine result, got {:?}", other),
        }
    }

    /// Signed input is always interpreted as relative — independent of the
    /// `relative_line_numbers` display setting.
    #[test]
    fn test_goto_line_signed_is_relative_regardless_of_setting() {
        let provider = GotoLineProvider::new();

        for relative_setting in [false, true] {
            let mut context = make_test_context("/tmp");
            context.relative_line_numbers = relative_setting;

            for query in ["-5", "+3"] {
                let suggestions = provider.suggestions(query, &context);
                assert_eq!(suggestions.len(), 1, "query {query:?}");
                assert!(!suggestions[0].disabled, "query {query:?}");
            }

            let suggestions = provider.suggestions("+3", &context);
            match provider.on_select(suggestions.first(), "+3", &context) {
                QuickOpenResult::GotoLine(GotoLineTarget::Relative(d)) => assert_eq!(d, 3),
                other => panic!("expected relative GotoLine, got {:?}", other),
            }

            let suggestions = provider.suggestions("-7", &context);
            match provider.on_select(suggestions.first(), "-7", &context) {
                QuickOpenResult::GotoLine(GotoLineTarget::Relative(d)) => assert_eq!(d, -7),
                other => panic!("expected relative GotoLine, got {:?}", other),
            }

            for bare in ["-", "+"] {
                let suggestions = provider.suggestions(bare, &context);
                assert_eq!(suggestions.len(), 1);
                assert!(suggestions[0].disabled);
            }
        }
    }

    /// Unsigned input is always interpreted as absolute — independent of the
    /// `relative_line_numbers` display setting.
    #[test]
    fn test_goto_line_unsigned_is_absolute_regardless_of_setting() {
        let provider = GotoLineProvider::new();

        for relative_setting in [false, true] {
            let mut context = make_test_context("/tmp");
            context.relative_line_numbers = relative_setting;

            let suggestions = provider.suggestions("42", &context);
            assert_eq!(suggestions.len(), 1);
            assert!(!suggestions[0].disabled);
            match provider.on_select(suggestions.first(), "42", &context) {
                QuickOpenResult::GotoLine(GotoLineTarget::Absolute(n)) => assert_eq!(n, 42),
                other => panic!("expected absolute GotoLine, got {:?}", other),
            }
        }
    }

    // ====================================================================
    // FileProvider tests
    // ====================================================================

    /// A ProcessSpawner that always fails — forces FileProvider to use the
    /// FileSystem walk fallback, which is exactly the code path that was
    /// broken on Windows and remote filesystems.
    struct FailingSpawner;

    #[async_trait::async_trait]
    impl crate::services::remote::ProcessSpawner for FailingSpawner {
        async fn spawn_raw(
            &self,
            _command: String,
            _args: Vec<String>,
            _cwd: Option<String>,
        ) -> Result<crate::services::remote::RawSpawnResult, crate::services::remote::SpawnError>
        {
            Err(crate::services::remote::SpawnError::Process(
                "no git in test".to_string(),
            ))
        }
    }

    /// Create a FileProvider backed by StdFileSystem and a FailingSpawner
    /// (no runtime handle, so try_git_files is skipped entirely).
    fn make_file_provider() -> FileProvider {
        FileProvider::new(
            std::sync::Arc::new(crate::model::filesystem::StdFileSystem),
            std::sync::Arc::new(FailingSpawner),
            None, // no runtime → git ls-files path is skipped, sync fallback used
            None, // no async sender → sync fallback used
        )
    }

    /// A second distinguishable spawner so backend-swap tests can assert
    /// *which* spawner the provider now holds by `Arc` identity.
    struct OtherSpawner;

    #[async_trait::async_trait]
    impl crate::services::remote::ProcessSpawner for OtherSpawner {
        async fn spawn_raw(
            &self,
            _command: String,
            _args: Vec<String>,
            _cwd: Option<String>,
        ) -> Result<crate::services::remote::RawSpawnResult, crate::services::remote::SpawnError>
        {
            Err(crate::services::remote::SpawnError::Process(
                "other".to_string(),
            ))
        }
    }

    /// `set_backends` re-points the provider's spawner + filesystem at the new
    /// authority and invalidates the cache built from the old one.
    ///
    /// This is the seam behind the "quick-open lists host files in a remote
    /// session" bug: the file list's fast path is `git ls-files` through
    /// `process_spawner`, so after an in-place authority swap the provider must
    /// adopt the new spawner — otherwise it keeps querying the previous
    /// backend. Before this re-pointing existed the provider was stuck on its
    /// construction-time (local) spawner, which is exactly what surfaced host
    /// files in a remote session.
    /// Seed the cache as a finished load for `cwd` would leave it.
    fn seed_complete(fp: &FileProvider, cwd: &str, names: &[&str]) {
        let mut c = fp.cache.lock().unwrap();
        c.loaded_cwd = Some(cwd.to_string());
        c.files = Some(std::sync::Arc::new(
            names
                .iter()
                .map(|n| FileEntry {
                    relative_path: (*n).to_string(),
                    frecency_score: 0.0,
                })
                .collect(),
        ));
        c.complete = true;
        c.loading = false;
    }

    fn cached_paths(fp: &FileProvider) -> Vec<String> {
        let c = fp.cache.lock().unwrap();
        c.files
            .as_ref()
            .map(|f| f.iter().map(|e| e.relative_path.clone()).collect())
            .unwrap_or_default()
    }

    /// Marking the list stale must cost exactly one reload, not one per
    /// keystroke. The mark is discharged when the load *starts*; with no
    /// runtime every `suggestions()` would otherwise walk the tree again.
    ///
    /// Invisible on screen (the rows look the same either way), so it is
    /// pinned here rather than in an e2e test.
    #[test]
    fn stale_mark_is_discharged_when_the_reload_starts() {
        let dir = tempfile::tempdir().unwrap();
        let cwd = dir.path().to_str().unwrap().to_string();
        let fp = make_file_provider();
        seed_complete(&fp, &cwd, &["seeded.txt"]);

        fp.mark_stale();
        assert!(fp.cache.lock().unwrap().stale, "open marks the list stale");

        // First request after the mark reloads (sync fallback, no runtime).
        let _ = fp.get_or_start_loading(&cwd);
        assert!(
            !fp.cache.lock().unwrap().stale,
            "the reload that just started covers the mark"
        );

        // A second request in the same prompt session must not reload again:
        // the real list is empty here, so a re-walk would be observable as a
        // generation bump.
        let gen_after_first = fp.cache.lock().unwrap().generation;
        let _ = fp.get_or_start_loading(&cwd);
        assert_eq!(
            fp.cache.lock().unwrap().generation,
            gen_after_first,
            "a second keystroke must not start another walk"
        );
    }

    /// A walk that was cancelled must not be able to replace a good list with
    /// the prefix it had reached. `walk_dir_with_updates` sends its final
    /// `complete` result without re-reading the cancel flag, so the guard has
    /// to be the generation that `cancel_loading` bumps.
    #[test]
    fn a_cancelled_load_cannot_clobber_the_cached_list() {
        let fp = make_file_provider();
        seed_complete(&fp, "/proj", &["a.txt", "b.txt"]);

        // A reload starts, then the prompt closes.
        let generation = {
            let mut c = fp.cache.lock().unwrap();
            c.generation += 1;
            c.loading = true;
            c.revalidating = true;
            c.generation
        };
        fp.cancel_loading();

        // The cancelled walk still delivers — empty, as an early cancel is.
        fp.set_cache("/proj", generation, std::sync::Arc::new(vec![]));
        assert_eq!(
            cached_paths(&fp),
            vec!["a.txt".to_string(), "b.txt".to_string()],
            "a retired load's results must be dropped, not served"
        );
        // A late partial from the same walk is equally unwelcome.
        fp.set_partial_cache("/proj", generation, std::sync::Arc::new(vec![]));
        assert_eq!(cached_paths(&fp).len(), 2, "late partial must be dropped");
    }

    /// Which cache states count as "a complete list is on screen". Only
    /// those may have the walk's partial snapshots dropped; anything else
    /// would strand the finder on a short list.
    #[test]
    fn only_a_complete_cached_list_suppresses_partials() {
        let fp = make_file_provider();
        let one = || {
            std::sync::Arc::new(vec![FileEntry {
                relative_path: "a.txt".to_string(),
                frecency_score: 0.0,
            }])
        };
        for (files, complete, expected, what) in [
            (Some(one()), true, true, "a complete list is protected"),
            (
                Some(one()),
                false,
                false,
                "a partial list must keep filling in",
            ),
            (None, true, false, "nothing cached, nothing to protect"),
            (None, false, false, "cold load"),
        ] {
            let mut c = fp.cache.lock().unwrap();
            c.files = files;
            c.complete = complete;
            assert_eq!(refreshing_complete_list(&c), expected, "{what}");
        }
    }

    /// The gate itself: while refreshing a complete list the walk's partial
    /// snapshots are shorter than what is on screen, so taking them would
    /// drop rows the user is reading.
    #[test]
    fn partials_are_dropped_only_while_refreshing_a_complete_list() {
        let fp = make_file_provider();
        seed_complete(&fp, "/proj", &["a.txt", "b.txt", "c.txt"]);

        let generation = {
            let mut c = fp.cache.lock().unwrap();
            c.generation += 1;
            c.loading = true;
            c.revalidating = true; // refreshing a complete list
            c.generation
        };
        fp.set_partial_cache(
            "/proj",
            generation,
            std::sync::Arc::new(vec![FileEntry {
                relative_path: "a.txt".to_string(),
                frecency_score: 0.0,
            }]),
        );
        assert_eq!(
            cached_paths(&fp).len(),
            3,
            "a growing prefix must not replace the complete list on screen"
        );

        // Cold load: partials are the only thing the finder has to show.
        fp.cache.lock().unwrap().revalidating = false;
        fp.set_partial_cache(
            "/proj",
            generation,
            std::sync::Arc::new(vec![FileEntry {
                relative_path: "a.txt".to_string(),
                frecency_score: 0.0,
            }]),
        );
        assert_eq!(
            cached_paths(&fp),
            vec!["a.txt".to_string()],
            "a partial list must still fill an unfinished one"
        );
        assert!(
            !fp.cache.lock().unwrap().complete,
            "a partial snapshot leaves the list incomplete"
        );
    }

    /// Refreshing a complete list must stay silent: the "Scanning…" row marks
    /// the result set incomplete, which switches Tab path-completion off for
    /// the length of the walk — on every open, where before there was no
    /// reload at all.
    #[test]
    fn refreshing_a_complete_list_does_not_report_scanning() {
        let fp = make_file_provider();
        seed_complete(&fp, "/proj", &["a.txt"]);
        fp.cache.lock().unwrap().loading = true;
        assert!(
            !fp.load_visible_as_scanning(),
            "a complete list is still complete while it is refreshed"
        );

        // Nothing complete to stand on: the finder must say it is scanning.
        fp.cache.lock().unwrap().complete = false;
        assert!(fp.load_visible_as_scanning());
    }

    #[test]
    fn set_backends_repoints_spawner_and_invalidates_cache() {
        let mut fp = make_file_provider();

        // Seed a cache entry as if a previous load under the old backend
        // populated it.
        {
            let mut c = fp.cache.lock().unwrap();
            c.loaded_cwd = Some("/old".to_string());
            c.files = Some(std::sync::Arc::new(vec![]));
        }

        let new_fs: std::sync::Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            std::sync::Arc::new(crate::model::filesystem::StdFileSystem);
        let new_spawner: std::sync::Arc<dyn crate::services::remote::ProcessSpawner> =
            std::sync::Arc::new(OtherSpawner);

        fp.set_backends(
            std::sync::Arc::clone(&new_fs),
            std::sync::Arc::clone(&new_spawner),
        );

        // The provider now routes through the *new* spawner (identity check) …
        assert!(
            std::sync::Arc::ptr_eq(&fp.process_spawner, &new_spawner),
            "set_backends must adopt the new authority's spawner"
        );
        // … and the cache built from the old backend is gone.
        let c = fp.cache.lock().unwrap();
        assert!(
            c.files.is_none() && c.loaded_cwd.is_none(),
            "stale cache from the previous backend must be cleared"
        );
    }

    #[test]
    fn test_file_provider_discovers_files_via_walk() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();

        // Create a small project structure
        std::fs::write(base.join("main.rs"), b"fn main() {}").unwrap();
        std::fs::write(base.join("lib.rs"), b"pub mod foo;").unwrap();
        std::fs::create_dir(base.join("src")).unwrap();
        std::fs::write(base.join("src").join("foo.rs"), b"// foo").unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        let suggestions = provider.suggestions("", &context);

        // Should find all 3 files
        assert_eq!(suggestions.len(), 3);
        let paths: Vec<&str> = suggestions
            .iter()
            .filter_map(|s| s.value.as_deref())
            .collect();
        assert!(paths.contains(&"main.rs"));
        assert!(paths.contains(&"lib.rs"));
        assert!(paths.contains(&"src/foo.rs"));
    }

    /// Issue #3854: with no query only the first `MAX_RESULTS` files are
    /// listed. The list says so, rather than looking like the whole project.
    #[test]
    fn test_file_provider_empty_query_reports_truncation() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();
        for i in 0..FileProvider::MAX_RESULTS + 1 {
            std::fs::write(base.join(format!("f{i:03}.txt")), b"").unwrap();
        }

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        let suggestions = provider.suggestions("", &context);

        let files = suggestions.iter().filter(|s| !s.disabled).count();
        assert_eq!(files, FileProvider::MAX_RESULTS);
        assert_eq!(
            suggestions.last().map(|s| s.id.as_str()),
            Some("status:truncated"),
            "a cut unfiltered list must say there are more files"
        );

        // At or under the cap nothing is cut, and nothing is said.
        std::fs::remove_file(base.join("f000.txt")).unwrap();
        provider.clear_cache();
        let suggestions = provider.suggestions("", &context);
        assert!(suggestions.iter().all(|s| !s.disabled), "{suggestions:?}");
    }

    #[test]
    fn test_file_provider_skips_ignored_dirs() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();

        std::fs::write(base.join("app.rs"), b"").unwrap();
        // These directories should be skipped
        std::fs::create_dir(base.join("node_modules")).unwrap();
        std::fs::write(base.join("node_modules").join("pkg.js"), b"").unwrap();
        std::fs::create_dir(base.join("target")).unwrap();
        std::fs::write(base.join("target").join("debug.o"), b"").unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        let suggestions = provider.suggestions("", &context);

        assert_eq!(suggestions.len(), 1);
        assert_eq!(suggestions[0].value.as_deref(), Some("app.rs"));
    }

    #[test]
    fn test_file_provider_skips_hidden_files() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();

        std::fs::write(base.join("visible.txt"), b"").unwrap();
        std::fs::write(base.join(".hidden"), b"").unwrap();
        std::fs::create_dir(base.join(".git")).unwrap();
        std::fs::write(base.join(".git").join("config"), b"").unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        let suggestions = provider.suggestions("", &context);

        assert_eq!(suggestions.len(), 1);
        assert_eq!(suggestions[0].value.as_deref(), Some("visible.txt"));
    }

    fn file_values(provider: &FileProvider, base: &std::path::Path) -> Vec<String> {
        let context = make_test_context(&base.display().to_string());
        provider
            .suggestions("", &context)
            .into_iter()
            .filter_map(|s| s.value)
            .collect()
    }

    /// `custom_ignore_patterns` leave files out of Quick Open whether or not
    /// hidden files are shown, read with `.gitignore` syntax.
    #[test]
    fn test_file_provider_leaves_out_custom_ignore_patterns() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();
        std::fs::create_dir_all(base.join(".cache/pip")).unwrap();
        std::fs::write(base.join(".cache/pip/wheel.bin"), b"").unwrap();
        std::fs::create_dir_all(base.join("src/build")).unwrap();
        std::fs::write(base.join("src/build/out.o"), b"").unwrap();
        std::fs::write(base.join("src/main.rs"), b"").unwrap();
        std::fs::write(base.join("debug.log"), b"").unwrap();
        std::fs::write(base.join("keep.log"), b"").unwrap();
        std::fs::write(base.join(".env"), b"").unwrap();

        let provider = make_file_provider();
        provider.set_custom_ignore_patterns(&[
            ".cache/".to_string(),
            "build/".to_string(),
            "*.log".to_string(),
            "!keep.log".to_string(),
        ]);
        for show_hidden in [false, true] {
            provider.set_visibility(show_hidden);
            let values = file_values(&provider, base);
            assert!(values.contains(&"src/main.rs".to_string()), "{values:?}");
            assert!(values.contains(&"keep.log".to_string()), "{values:?}");
            for ignored in [".cache/pip/wheel.bin", "src/build/out.o", "debug.log"] {
                assert!(
                    !values.contains(&ignored.to_string()),
                    "{ignored}: {values:?}"
                );
            }
            assert_eq!(
                values.contains(&".env".to_string()),
                show_hidden,
                "{values:?}"
            );
        }

        // Dropping the patterns brings the files back.
        provider.set_custom_ignore_patterns(&[]);
        provider.set_visibility(true);
        let values = file_values(&provider, base);
        assert!(
            values.contains(&".cache/pip/wheel.bin".to_string()),
            "{values:?}"
        );
        assert!(values.contains(&"debug.log".to_string()), "{values:?}");
    }

    #[test]
    fn test_file_provider_shows_hidden_files_in_non_git_folder() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();
        std::fs::write(base.join("visible.txt"), b"").unwrap();
        std::fs::write(base.join(".hidden"), b"").unwrap();
        std::fs::create_dir(base.join(".config")).unwrap();
        std::fs::write(base.join(".config/settings.json"), b"").unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        provider.set_visibility(true);
        let suggestions = provider.suggestions("", &context);
        let values: Vec<_> = suggestions
            .iter()
            .filter_map(|s| s.value.as_deref())
            .collect();
        assert!(values.contains(&".hidden"));
        assert!(values.contains(&".config/settings.json"));

        provider.set_visibility(false);
        let suggestions = provider.suggestions("", &context);
        let values: Vec<_> = suggestions
            .iter()
            .filter_map(|s| s.value.as_deref())
            .collect();
        assert!(!values.contains(&".hidden"));
        assert!(!values.contains(&".config/settings.json"));
    }

    #[test]
    fn test_file_provider_fuzzy_filter() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();

        std::fs::write(base.join("main.rs"), b"").unwrap();
        std::fs::write(base.join("lib.rs"), b"").unwrap();
        std::fs::write(base.join("README.md"), b"").unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        let suggestions = provider.suggestions("main", &context);

        assert_eq!(suggestions.len(), 1);
        assert_eq!(suggestions[0].value.as_deref(), Some("main.rs"));
    }

    #[test]
    fn test_file_provider_empty_dir() {
        let dir = tempfile::tempdir().unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&dir.path().display().to_string());
        let suggestions = provider.suggestions("", &context);

        // Should show "no files" disabled suggestion
        assert_eq!(suggestions.len(), 1);
        assert!(suggestions[0].disabled);
    }

    // ====================================================================
    // Prefix probe tests
    // ====================================================================

    /// Covers every probe_prefix behaviour in a single tempdir:
    ///   - basename-prefix match inside a subdirectory
    ///   - directory-listing match when the query *is* a directory
    ///   - empty result for a nonexistent path
    ///   - basename-prefix match at the cwd root (empty rel_parent path)
    #[test]
    fn test_probe_prefix_all_shapes() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();

        // Subdirectory with multiple basename-prefix siblings + one unrelated file
        std::fs::create_dir(base.join("etc")).unwrap();
        std::fs::write(base.join("etc").join("hosts"), b"").unwrap();
        std::fs::write(base.join("etc").join("hosts.allow"), b"").unwrap();
        std::fs::write(base.join("etc").join("hosts.deny"), b"").unwrap();
        std::fs::write(base.join("etc").join("passwd"), b"").unwrap();

        // Subdirectory for the directory-listing query
        std::fs::create_dir(base.join("src")).unwrap();
        std::fs::write(base.join("src").join("main.rs"), b"").unwrap();
        std::fs::write(base.join("src").join("lib.rs"), b"").unwrap();

        // Root-level files with a basename-prefix sibling + one unrelated file
        std::fs::write(base.join("Makefile"), b"").unwrap();
        std::fs::write(base.join("Makefile.bak"), b"").unwrap();
        std::fs::write(base.join("README.md"), b"").unwrap();

        let provider = make_file_provider();
        let cwd = base.display().to_string();

        // 1. Basename prefix inside a subdirectory (rel_parent = "etc")
        let (r, _) = provider.probe_prefix(&cwd, "etc/hosts");
        let paths: Vec<&str> = r.iter().map(|e| e.relative_path.as_str()).collect();
        assert!(
            paths.contains(&"etc/hosts"),
            "missing etc/hosts in {paths:?}"
        );
        assert!(
            paths.contains(&"etc/hosts.allow"),
            "missing etc/hosts.allow in {paths:?}"
        );
        assert!(
            paths.contains(&"etc/hosts.deny"),
            "missing etc/hosts.deny in {paths:?}"
        );
        assert!(
            !paths.contains(&"etc/passwd"),
            "passwd shouldn't match prefix 'hosts': {paths:?}"
        );

        // 2. Directory query — the query is itself a directory, so we list it.
        let (r, _) = provider.probe_prefix(&cwd, "src");
        let paths: Vec<&str> = r.iter().map(|e| e.relative_path.as_str()).collect();
        assert!(
            paths.contains(&"src/main.rs"),
            "missing src/main.rs in {paths:?}"
        );
        assert!(
            paths.contains(&"src/lib.rs"),
            "missing src/lib.rs in {paths:?}"
        );

        // 3. Nonexistent path — neither parent-dir probe nor dir listing finds anything.
        let (r, _) = provider.probe_prefix(&cwd, "nonexistent/path/to/file");
        assert!(
            r.is_empty(),
            "nonexistent query should return empty, got {:?}",
            r.iter().map(|e| &e.relative_path).collect::<Vec<_>>()
        );

        // 4. Basename prefix at the cwd root (rel_parent is empty).
        let (r, _) = provider.probe_prefix(&cwd, "Makefile");
        let paths: Vec<&str> = r.iter().map(|e| e.relative_path.as_str()).collect();
        assert!(paths.contains(&"Makefile"), "missing Makefile in {paths:?}");
        assert!(
            paths.contains(&"Makefile.bak"),
            "missing Makefile.bak in {paths:?}"
        );
        assert!(
            !paths.contains(&"README.md"),
            "README.md shouldn't match prefix 'Makefile': {paths:?}"
        );
    }

    /// Dot files in a typed directory follow Show Hidden Files; a typed name
    /// that itself starts with `.` finds dot files either way.
    #[test]
    fn test_probe_prefix_follows_show_hidden() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();
        std::fs::write(base.join(".env"), b"").unwrap();
        std::fs::write(base.join(".envrc"), b"").unwrap();
        std::fs::write(base.join("env.rs"), b"").unwrap();
        std::fs::create_dir(base.join("conf")).unwrap();
        std::fs::write(base.join("conf").join(".secret"), b"").unwrap();
        std::fs::write(base.join("conf").join("app.toml"), b"").unwrap();

        let provider = make_file_provider();
        let cwd = base.display().to_string();
        let probe = |query: &str| -> Vec<String> {
            let mut paths: Vec<String> = provider
                .probe_prefix(&cwd, query)
                .0
                .into_iter()
                .map(|e| e.relative_path)
                .collect();
            paths.sort();
            paths
        };

        for show_hidden in [false, true] {
            provider.set_visibility(show_hidden);
            // A typed leading `.` asks for dot files, whatever the setting.
            assert_eq!(probe(".env"), vec![".env", ".envrc"], "{show_hidden}");
            assert_eq!(probe("conf/.s"), vec!["conf/.secret"], "{show_hidden}");
        }

        provider.set_visibility(false);
        assert_eq!(probe("conf"), vec!["conf/app.toml"]);
        assert_eq!(probe("e"), vec!["env.rs"]);

        provider.set_visibility(true);
        assert_eq!(probe("conf"), vec!["conf/.secret", "conf/app.toml"]);
        assert_eq!(probe("conf/"), vec!["conf/.secret", "conf/app.toml"]);
        assert_eq!(probe("e"), vec!["env.rs"]);
    }

    /// Typing the start of a name doesn't bring back what
    /// `custom_ignore_patterns` leave out; typing a path into an ignored
    /// directory does.
    #[test]
    fn test_probe_prefix_follows_custom_ignore_patterns() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();
        std::fs::write(base.join("debug.log"), b"").unwrap();
        std::fs::write(base.join("debug.rs"), b"").unwrap();
        std::fs::create_dir(base.join("src")).unwrap();
        std::fs::write(base.join("src").join("trace.log"), b"").unwrap();
        std::fs::write(base.join("src").join("trace.rs"), b"").unwrap();
        std::fs::create_dir(base.join("build")).unwrap();
        std::fs::write(base.join("build").join("out.txt"), b"").unwrap();

        let provider = make_file_provider();
        provider.set_custom_ignore_patterns(&["*.log".to_string(), "build/".to_string()]);
        let cwd = base.display().to_string();
        let probe = |query: &str| -> Vec<String> {
            let mut paths: Vec<String> = provider
                .probe_prefix(&cwd, query)
                .0
                .into_iter()
                .map(|e| e.relative_path)
                .collect();
            paths.sort();
            paths
        };

        assert_eq!(probe("debug"), vec!["debug.rs"]);
        assert_eq!(probe("src/"), vec!["src/trace.rs"]);
        assert_eq!(probe("src/tr"), vec!["src/trace.rs"]);
        assert_eq!(probe("build/"), vec!["build/out.txt"]);
        assert_eq!(probe("build/o"), vec!["build/out.txt"]);
    }

    /// Changing whether gitignored files are listed drops the cached list.
    #[test]
    fn test_set_include_gitignored_clears_cache_on_change() {
        let provider = make_file_provider();
        let seed = |provider: &FileProvider| {
            let mut c = provider.cache.lock().unwrap();
            c.loaded_cwd = Some("/proj".to_string());
            c.files = Some(std::sync::Arc::new(vec![]));
        };
        let cached = |provider: &FileProvider| provider.cache.lock().unwrap().files.is_some();

        seed(&provider);
        provider.set_include_gitignored(false);
        assert!(cached(&provider), "an unchanged setting keeps the cache");

        provider.set_include_gitignored(true);
        assert!(!cached(&provider), "turning it on must reload");

        seed(&provider);
        provider.set_include_gitignored(true);
        assert!(cached(&provider), "an unchanged setting keeps the cache");
        provider.set_include_gitignored(false);
        assert!(!cached(&provider), "turning it off must reload");
    }

    // ====================================================================
    // Prefix scoring boost tests
    // ====================================================================

    #[test]
    fn test_prefix_match_ranks_above_fuzzy_match() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path();

        // Create files where "src/main" is a prefix of one path and
        // fuzzy-matches another.
        std::fs::create_dir(base.join("src")).unwrap();
        std::fs::write(base.join("src").join("main.rs"), b"").unwrap();
        // "some_random_main_file.rs" also fuzzy-matches "src/main" (the
        // characters s, r, c, m, a, i, n exist), but the prefix match
        // should rank higher.
        std::fs::write(base.join("src").join("manager.rs"), b"").unwrap();

        let provider = make_file_provider();
        let context = make_test_context(&base.display().to_string());
        let suggestions = provider.suggestions("src/main", &context);

        // The exact prefix match should be first
        assert!(!suggestions.is_empty());
        assert_eq!(suggestions[0].value.as_deref(), Some("src/main.rs"));
    }

    #[test]
    fn test_set_partial_cache_keeps_loading() {
        let provider = make_file_provider();

        // Simulate background loading start for a specific cwd.
        {
            let mut cache = provider.cache.lock().unwrap();
            cache.loading = true;
            cache.loaded_cwd = Some("/proj".to_string());
        }

        // Partial cache update should keep loading = true
        let partial = std::sync::Arc::new(vec![FileEntry {
            relative_path: "foo.rs".to_string(),
            frecency_score: 0.0,
        }]);
        provider.set_partial_cache("/proj", 0, partial);

        assert!(provider.cache.lock().unwrap().loading);
        assert!(provider.cache.lock().unwrap().files.is_some());

        // Final set_cache should clear loading
        let final_files = std::sync::Arc::new(vec![FileEntry {
            relative_path: "foo.rs".to_string(),
            frecency_score: 0.0,
        }]);
        provider.set_cache("/proj", 0, final_files);

        assert!(!provider.cache.lock().unwrap().loading);

        // A stale-cwd update is ignored.
        let stale = std::sync::Arc::new(vec![FileEntry {
            relative_path: "other.rs".to_string(),
            frecency_score: 0.0,
        }]);
        provider.set_cache("/different", 0, stale);
        assert_eq!(
            provider.cache.lock().unwrap().files.as_ref().unwrap()[0].relative_path,
            "foo.rs",
            "results for a different cwd must not overwrite the current cache"
        );

        // A load started before a setting change (an older generation) is
        // stale too, even for the same cwd.
        provider.clear_cache();
        {
            let mut cache = provider.cache.lock().unwrap();
            cache.loading = true;
            cache.loaded_cwd = Some("/proj".to_string());
        }
        let generation = provider.cache.lock().unwrap().generation;
        let old = std::sync::Arc::new(vec![FileEntry {
            relative_path: ".hidden".to_string(),
            frecency_score: 0.0,
        }]);
        provider.set_cache("/proj", generation - 1, old);
        assert!(
            provider.cache.lock().unwrap().files.is_none(),
            "an older load's results must not land in the cache"
        );
        let current = std::sync::Arc::new(vec![FileEntry {
            relative_path: "foo.rs".to_string(),
            frecency_score: 0.0,
        }]);
        provider.set_cache("/proj", generation, current);
        assert!(provider.cache.lock().unwrap().files.is_some());
    }
}
