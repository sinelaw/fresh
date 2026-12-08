//! Unified language detection for editor buffers.
//!
//! This module provides `DetectedLanguage`, the single source of truth for
//! determining a buffer's language, syntax highlighter, and tree-sitter support.
//! All code paths that set or change a buffer's language should go through this module.

use crate::config::LanguageConfig;
#[cfg(test)]
use crate::model::host_path::{AsHostPath, HostPath, HostPathBuf};
use crate::primitives::grammar::GrammarEntry;
use crate::primitives::highlight_engine::HighlightEngine;
use crate::primitives::highlighter::Language;
use crate::primitives::GrammarRegistry;
use std::collections::HashMap;
use std::path::Path;

/// The result of language detection — groups the things that must stay in sync
/// on an `EditorState`: the language ID, display name, highlighting engine, and
/// tree-sitter `Language` (used for reference highlighting, indentation, etc.).
pub struct DetectedLanguage {
    /// The canonical language ID for LSP and config lookup (e.g., "csharp", "rust", "text").
    pub name: String,
    /// Human-readable display name shown in the status bar and Set Language prompt
    /// (e.g., "C#", "Rust", "Plain Text"). Matches the syntect syntax name where available.
    pub display_name: String,
    /// The highlighting engine to use for this buffer.
    pub highlighter: HighlightEngine,
    /// The tree-sitter Language, if available (used for reference highlighting,
    /// auto-indent, bracket matching, etc.). Only ~18 languages have tree-sitter
    /// support; this is `None` for the remaining 100+ syntect-only languages.
    pub ts_language: Option<Language>,
}

impl DetectedLanguage {
    /// Build a `DetectedLanguage` from a unified catalog entry.
    ///
    /// The single place that glues a `GrammarEntry` to a `HighlightEngine`.
    /// All path-based and name-based constructors funnel through this.
    pub fn from_entry(entry: &GrammarEntry, registry: &GrammarRegistry) -> Self {
        Self {
            name: entry.language_id.clone(),
            display_name: entry.display_name.clone(),
            highlighter: HighlightEngine::from_entry(entry, registry),
            ts_language: entry.engines.tree_sitter,
        }
    }

    /// Like [`Self::from_entry`], with the highlighter chosen for `path`
    /// (see [`HighlightEngine::from_entry_for_path`]).
    pub fn from_entry_for_path(
        entry: &GrammarEntry,
        path: &Path,
        registry: &GrammarRegistry,
    ) -> Self {
        Self {
            highlighter: HighlightEngine::from_entry_for_path(entry, path, registry),
            ..Self::from_entry(entry, registry)
        }
    }

    /// Detect language from a file path using user configuration.
    ///
    /// This is the primary detection path used when opening, reloading, or saving files.
    /// Priority order matches the grammar registry:
    /// 1. Exact filename match in user config
    /// 2. Glob pattern match in user config
    /// 3. Extension match in user config
    /// 4. Built-in detection (catalog lookup)
    /// 5. Shebang / first-line regex against `first_line` (catalog lookup)
    /// 6. Fallback config (if set and no other match found)
    ///
    /// `first_line` is the literal first line of the file (including any
    /// trailing newline). The caller — which has already loaded the buffer
    /// via the `FileSystem` trait — supplies it so the registry never does
    /// its own I/O. Pass `None` when there is no content to inspect (e.g.,
    /// virtual buffers, unsaved files).
    ///
    /// `fs` is the filesystem that owns `path`, normally
    /// `buffer.filesystem()`. Detection is *not* purely a function of the
    /// path: `detect_language` probes the surrounding tree to decide whether
    /// a `.h` is a C or a C++ header (#3009). Passing the process-local
    /// filesystem for a file that lives on an SSH host makes that probe
    /// answer about the wrong machine, so the filesystem is threaded in
    /// rather than assumed.
    pub fn from_path(
        path: &Path,
        first_line: Option<&str>,
        registry: &GrammarRegistry,
        languages: &HashMap<String, LanguageConfig>,
        fs: &dyn crate::model::filesystem::FileSystem,
    ) -> Self {
        Self::from_path_with_fallback(path, first_line, registry, languages, None, fs)
    }

    /// Like `from_path`, but also accepts an optional default language name
    /// that is applied when no language is detected (#1219).
    /// The `default_language` must reference a key in the `languages` map.
    pub fn from_path_with_fallback(
        path: &Path,
        first_line: Option<&str>,
        registry: &GrammarRegistry,
        languages: &HashMap<String, LanguageConfig>,
        default_language: Option<&str>,
        fs: &dyn crate::model::filesystem::FileSystem,
    ) -> Self {
        // Resolve the config/LSP language id *independently* of the grammar
        // catalog. A file matching a `[languages.foo]` rule must end up with
        // `name = "foo"` so comment prefix / tab config / LSP routing all
        // work — even when the grammar registry is empty (common in tests)
        // or has no matching entry.
        let config_lang_id = crate::language_detect::detect_language(path, languages, fs);
        let align = |d: Self| -> Self {
            Self::align_with_config_id(d, &config_lang_id, registry, languages)
        };

        if let Some(entry) = registry.find_by_path(path, first_line) {
            return align(Self::from_entry_for_path(entry, path, registry));
        }

        // No grammar match — try the user-configured default language for
        // highlighting, and fall back to plain text. Either way, keep any
        // config-derived language id.
        if let Some(lang_key) = default_language {
            let grammar = languages
                .get(lang_key)
                .map(|lc| lc.grammar.as_str())
                .filter(|g| !g.is_empty())
                .unwrap_or(lang_key);
            if let Some(entry) = registry.find_by_name(grammar) {
                return align(Self::from_entry(entry, registry));
            }
        }

        align(Self::plain_text())
    }

    /// Make the highlighter, tree-sitter grammar and display name agree with
    /// the language id detection resolved.
    ///
    /// Detection has two halves that historically answered independently:
    /// `detect_language` resolves the config/LSP id from `[languages.*]`
    /// (including content-independent promotions such as `.h` → `cpp` inside
    /// a C++ tree, #3009), while `GrammarRegistry::find_by_path` resolves the
    /// grammar from the extension table. When they disagree the buffer ends
    /// up with a C++ language id and a C grammar: the status bar says `C`,
    /// keywords like `namespace` / `template` render unhighlighted, and `::`
    /// doesn't scope.
    ///
    /// Rather than patching each caller, this is the single fork where the two
    /// halves are reconciled: the config id wins, and the grammar is
    /// re-resolved through that id's `[languages.<id>].grammar`. If the id has
    /// no grammar the registry knows about, the path-resolved grammar is kept
    /// — an unknown config key must never downgrade working highlighting.
    ///
    /// Cost is one hash lookup; no filesystem access and no buffer scan are
    /// added on top of what `detect_language` already does.
    fn align_with_config_id(
        mut detected: Self,
        config_lang_id: &Option<String>,
        registry: &GrammarRegistry,
        languages: &HashMap<String, LanguageConfig>,
    ) -> Self {
        let Some(id) = config_lang_id.as_deref() else {
            return detected;
        };

        // The grammar the config id asks for. An empty `grammar` field means
        // "same name as the key" — matching `apply_language_config`.
        let grammar_name = languages
            .get(id)
            .map(|lc| lc.grammar.as_str())
            .filter(|g| !g.is_empty())
            .unwrap_or(id);

        if let Some(entry) = registry
            .find_by_name(grammar_name)
            .or_else(|| registry.find_by_name(id))
        {
            // `find_by_name` resolves aliases, so an entry with the same
            // `language_id` *is* the grammar we already have — the common
            // case (`[languages.rust] grammar = "Rust"` on a `.rs` file), and
            // nothing but the name needs stamping.
            if entry.language_id != detected.name {
                let mut aligned = Self::from_entry(entry, registry);
                aligned.name = id.to_string();
                return aligned;
            }
        }

        detected.name = id.to_string();
        detected
    }

    /// Set language by syntax name (user selected from the language palette).
    ///
    /// Looks up the entry in the unified catalog. The `languages` config is used
    /// to resolve the canonical language ID (e.g., "Rust" syntax → "rust" config key).
    /// Returns `None` if the name matches no catalog entry.
    pub fn from_syntax_name(
        name: &str,
        registry: &GrammarRegistry,
        languages: &HashMap<String, LanguageConfig>,
    ) -> Option<Self> {
        let entry = registry.find_by_name(name)?;
        let mut detected = Self::from_entry(entry, registry);
        detected.name = entry_language_id(entry, registry, languages);
        Some(detected)
    }

    /// The language of id `id` (a `[languages]` key, else a catalog
    /// language id), for a file at `path` when there is one: highlighted by
    /// the grammar its config names (else the one of that name or id), as
    /// detection aligns a file's grammar with its config id. A language the
    /// catalog has no grammar for keeps its id, unhighlighted.
    pub fn from_language_id(
        id: &str,
        path: Option<&Path>,
        registry: &GrammarRegistry,
        languages: &HashMap<String, LanguageConfig>,
    ) -> Self {
        let grammar = languages
            .get(id)
            .map(|lc| lc.grammar.as_str())
            .filter(|g| !g.is_empty())
            .unwrap_or(id);
        let entry = registry
            .find_by_name(grammar)
            .or_else(|| registry.find_by_name(id))
            .or_else(|| registry.catalog().iter().find(|e| e.language_id == id));
        let mut detected = match (entry, path) {
            (Some(entry), Some(path)) => Self::from_entry_for_path(entry, path, registry),
            (Some(entry), None) => Self::from_entry(entry, registry),
            (None, _) => Self::plain_text(),
        };
        detected.name = id.to_string();
        detected
    }

    /// Plain text — no highlighting.
    pub fn plain_text() -> Self {
        Self {
            name: "text".to_string(),
            display_name: "Text".to_string(),
            highlighter: HighlightEngine::None,
            ts_language: None,
        }
    }

    /// Detect language from a virtual buffer name like `*OLD:test.ts*` or `*OURS*.c`.
    ///
    /// Strips surrounding `*` characters and extracts the filename after any
    /// prefix like "OLD:" or "NEW:".
    pub fn from_virtual_name(name: &str, registry: &GrammarRegistry) -> Self {
        let filename = virtual_name_file(name);
        registry
            .find_by_path(filename, None)
            .map(|entry| Self::from_entry_for_path(entry, filename, registry))
            .unwrap_or_else(Self::plain_text)
    }
}

/// The file a virtual buffer's name stands for, whose language the buffer
/// is detected as (`*OLD:test.ts*`: `test.ts`; `*abc123:src/a.rs*`:
/// `src/a.rs`): the name without its surrounding `*`, after the last `:`.
pub fn virtual_name_file(name: &str) -> &Path {
    let cleaned = name.trim_matches('*');
    Path::new(match cleaned.rfind(':') {
        Some(pos) => &cleaned[pos + 1..],
        None => cleaned,
    })
}

/// The language id a catalog entry stands for: the config language whose
/// grammar it is, else the catalog's own id. Prefers a matching config
/// language ID so LSP lookup works when the user has declared the language
/// under a different key. `display_name` keeps the catalog's canonical value
/// ("Bourne Again Shell (bash)"), not whatever casing a caller typed ("BASH").
fn entry_language_id(
    entry: &GrammarEntry,
    registry: &GrammarRegistry,
    languages: &HashMap<String, LanguageConfig>,
) -> String {
    resolve_language_id(&entry.display_name, registry, languages)
        .unwrap_or_else(|| entry.language_id.clone())
}

/// The language id of the grammar named `syntax_name` — the same id
/// [`DetectedLanguage::from_syntax_name`] gives a buffer set to it, without
/// building a highlighter. `None` when no catalog entry has that name.
pub fn language_id_for_syntax_name(
    syntax_name: &str,
    registry: &GrammarRegistry,
    languages: &HashMap<String, LanguageConfig>,
) -> Option<String> {
    let entry = registry.find_by_name(syntax_name)?;
    Some(entry_language_id(entry, registry, languages))
}

/// Resolve a syntect syntax display name to its canonical config language ID.
///
/// The config `[languages]` section is the single authoritative registry of
/// language IDs. Each entry has a `grammar` field that is resolved to a
/// catalog entry; this function performs the reverse lookup.
pub fn resolve_language_id(
    syntax_name: &str,
    registry: &GrammarRegistry,
    languages: &HashMap<String, LanguageConfig>,
) -> Option<String> {
    for (lang_id, lang_config) in languages {
        if let Some(entry) = registry.find_by_name(&lang_config.grammar) {
            if entry.display_name == syntax_name {
                return Some(lang_id.clone());
            }
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::Config;
    use crate::model::filesystem::{
        DirEntry, EntryType, FileMetadata, FilePermissions, FileReader, FileSearchOptions,
        FileSystem, FileWriter, NoopFileSystem, SearchMatch, StdFileSystem, WalkEntry, WalkOptions,
    };
    use std::io;
    use std::path::PathBuf;
    use std::sync::atomic::{AtomicUsize, Ordering};

    /// The default `[languages]` table — `c` owns `h`, `cpp` does not.
    fn default_languages() -> HashMap<String, LanguageConfig> {
        Config::default().languages
    }

    fn registry_with(languages: &HashMap<String, LanguageConfig>) -> GrammarRegistry {
        let mut registry = GrammarRegistry::default();
        registry.apply_language_config(languages);
        registry
    }

    /// A `FileSystem` whose entire contents live in this struct and exist
    /// nowhere on the process's disk.
    ///
    /// This is the point of the type: the `.h` → C++ probe used to call
    /// `std::fs` directly, so on an SSH session it answered about the local
    /// machine instead of the host owning the file and the promotion became
    /// a silent no-op. A test that writes real files into a tempdir cannot
    /// catch that — `std::fs` and the injected filesystem agree there. These
    /// paths are unopenable by `std::fs`, so any answer other than "wrong"
    /// proves detection went through the trait.
    ///
    /// `ops` counts the calls the probe actually makes, which is how the
    /// remote I/O budget is asserted: each of these is one blocking agent
    /// round trip when the filesystem is a real `RemoteFileSystem`.
    struct FakeTree {
        /// Directory path → names of the entries it contains.
        dirs: HashMap<PathBuf, Vec<String>>,
        /// File path → contents.
        files: HashMap<PathBuf, Vec<u8>>,
        /// `Some(..)` makes this look like an SSH filesystem, and makes it
        /// serve `find_up` in one server-side call the way `RemoteFileSystem`
        /// does — so a test can count what a real remote host would be asked.
        connection: Option<String>,
        ops: AtomicUsize,
        /// How many times `find_up` was called: the round-trip count a
        /// remote host would see for the ancestor search.
        find_up_calls: AtomicUsize,
    }

    impl FakeTree {
        fn new() -> Self {
            Self {
                dirs: HashMap::new(),
                files: HashMap::new(),
                connection: None,
                ops: AtomicUsize::new(0),
                find_up_calls: AtomicUsize::new(0),
            }
        }

        /// Mark this filesystem as remote: it answers `find_up` in a single
        /// call, as `RemoteFileSystem` does with one agent request.
        fn remote(mut self) -> Self {
            self.connection = Some("user@fake-host".to_string());
            self
        }

        /// Add a file, registering it under its parent directory too.
        fn file(mut self, path: &str, contents: &str) -> Self {
            let path = PathBuf::from(path);
            if let (Some(parent), Some(name)) = (
                path.parent().map(Path::to_path_buf),
                path.file_name()
                    .and_then(|n| n.to_str())
                    .map(str::to_string),
            ) {
                self.dirs.entry(parent).or_default().push(name);
            }
            self.files.insert(path, contents.as_bytes().to_vec());
            self
        }

        fn ops(&self) -> usize {
            self.ops.load(Ordering::SeqCst)
        }

        fn find_up_calls(&self) -> usize {
            self.find_up_calls.load(Ordering::SeqCst)
        }

        fn count_op(&self) {
            self.ops.fetch_add(1, Ordering::SeqCst);
        }

        fn missing<T>() -> io::Result<T> {
            Err(io::Error::new(io::ErrorKind::NotFound, "not in fake tree"))
        }
    }

    impl FileSystem for FakeTree {
        fn style(&self) -> crate::model::host_path::PathStyle {
            // Pretending to be an SSH host means pretending to its rules.
            if self.connection.is_some() {
                crate::model::host_path::PathStyle::Posix
            } else {
                crate::model::host_path::PathStyle::host()
            }
        }

        fn read_dir(&self, path: &HostPath) -> io::Result<Vec<DirEntry>> {
            let path = path.as_path();
            self.count_op();
            let Some(names) = self.dirs.get(path) else {
                return Self::missing();
            };
            Ok(names
                .iter()
                .map(|name| {
                    DirEntry::new(
                        HostPathBuf::from_path_buf(path.join(name)),
                        name.clone(),
                        EntryType::File,
                    )
                })
                .collect())
        }

        fn metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
            let path = path.as_path();
            self.count_op();
            match self.files.get(path) {
                Some(bytes) => Ok(FileMetadata::new(bytes.len() as u64)),
                None => Self::missing(),
            }
        }

        fn read_range(&self, path: &HostPath, offset: u64, len: usize) -> io::Result<Vec<u8>> {
            let path = path.as_path();
            self.count_op();
            let Some(bytes) = self.files.get(path) else {
                return Self::missing();
            };
            let start = offset as usize;
            let end = start.saturating_add(len);
            if end > bytes.len() {
                return Err(io::Error::new(
                    io::ErrorKind::UnexpectedEof,
                    "read past end of fake file",
                ));
            }
            Ok(bytes[start..end].to_vec())
        }

        fn remote_connection_info(&self) -> Option<&str> {
            self.connection.as_deref()
        }

        // ---- boilerplate: everything the probe must never touch ----
        fn read_file(&self, path: &HostPath) -> io::Result<Vec<u8>> {
            let path = path.as_path();
            NoopFileSystem.read_file(path.as_host())
        }
        fn write_file(&self, path: &HostPath, data: &[u8]) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.write_file(path.as_host(), data)
        }
        fn create_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            NoopFileSystem.create_file(path.as_host())
        }
        fn create_new_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            NoopFileSystem.create_new_file(path.as_host())
        }
        fn create_new_private_file(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            NoopFileSystem.create_new_private_file(path.as_host())
        }
        fn open_file(&self, path: &HostPath) -> io::Result<Box<dyn FileReader>> {
            let path = path.as_path();
            NoopFileSystem.open_file(path.as_host())
        }
        fn open_file_for_write(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            NoopFileSystem.open_file_for_write(path.as_host())
        }
        fn open_file_for_append(&self, path: &HostPath) -> io::Result<Box<dyn FileWriter>> {
            let path = path.as_path();
            NoopFileSystem.open_file_for_append(path.as_host())
        }
        fn set_file_length(&self, path: &HostPath, len: u64) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.set_file_length(path.as_host(), len)
        }
        fn rename(&self, from: &HostPath, to: &HostPath) -> io::Result<()> {
            let from = from.as_path();
            let to = to.as_path();
            NoopFileSystem.rename(from.as_host(), to.as_host())
        }
        fn copy(&self, from: &HostPath, to: &HostPath) -> io::Result<u64> {
            let from = from.as_path();
            let to = to.as_path();
            NoopFileSystem.copy(from.as_host(), to.as_host())
        }
        fn remove_file(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.remove_file(path.as_host())
        }
        fn remove_dir(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.remove_dir(path.as_host())
        }
        fn symlink_metadata(&self, path: &HostPath) -> io::Result<FileMetadata> {
            let path = path.as_path();
            NoopFileSystem.symlink_metadata(path.as_host())
        }
        fn is_dir(&self, path: &HostPath) -> io::Result<bool> {
            let path = path.as_path();
            NoopFileSystem.is_dir(path.as_host())
        }
        fn is_file(&self, path: &HostPath) -> io::Result<bool> {
            let path = path.as_path();
            NoopFileSystem.is_file(path.as_host())
        }
        fn set_permissions(
            &self,
            path: &HostPath,
            permissions: &FilePermissions,
        ) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.set_permissions(path.as_host(), permissions)
        }
        fn create_dir(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.create_dir(path.as_host())
        }
        fn create_dir_all(&self, path: &HostPath) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.create_dir_all(path.as_host())
        }
        fn canonicalize(&self, path: &HostPath) -> io::Result<HostPathBuf> {
            let path = path.as_path();
            NoopFileSystem.canonicalize(path.as_host())
        }
        fn current_uid(&self) -> u32 {
            0
        }
        fn search_file(
            &self,
            path: &HostPath,
            pattern: &str,
            opts: &FileSearchOptions,
        ) -> io::Result<Vec<SearchMatch>> {
            let path = path.as_path();
            NoopFileSystem.search_file(path.as_host(), pattern, opts)
        }
        fn sudo_write(
            &self,
            path: &HostPath,
            data: &[u8],
            mode: Option<u32>,
            owner: Option<(u32, u32)>,
        ) -> io::Result<()> {
            let path = path.as_path();
            NoopFileSystem.sudo_write(path.as_host(), data, mode, owner)
        }
        fn walk(
            &self,
            root: &HostPath,
            opts: &WalkOptions<'_>,
            cancel: &std::sync::atomic::AtomicBool,
            on_entry: &mut dyn FnMut(WalkEntry<'_>) -> bool,
        ) -> io::Result<()> {
            let root = root.as_path();
            NoopFileSystem.walk(root.as_host(), opts, cancel, on_entry)
        }
        /// A remote fake answers the whole climb in one call, like the SSH
        /// filesystem's single `find_up` request; a local fake falls through
        /// to the trait's per-directory default. Either way the result is the
        /// same set of directories — that parity is the point of the
        /// primitive, and `find_up_calls` lets a test hold the remote side to
        /// exactly one round trip.
        fn find_up(
            &self,
            start: &HostPath,
            markers: &[&str],
            max_dirs: Option<usize>,
        ) -> io::Result<Vec<HostPathBuf>> {
            let start = start.as_path();
            self.find_up_calls.fetch_add(1, Ordering::SeqCst);
            // Remote: the host does the climbing, so no per-directory op is
            // charged. Local: charge one op per directory, as the trait's
            // default does by calling `exists`.
            let remote = self.connection.is_some();
            let mut found = Vec::new();
            let mut current = Some(start);
            let mut visited = 0usize;
            while let Some(dir) = current {
                if max_dirs.is_some_and(|max| visited >= max) {
                    break;
                }
                let hit = markers.iter().any(|m| {
                    if !remote {
                        self.count_op();
                    }
                    self.files.contains_key(&dir.join(m))
                });
                if hit {
                    found.push(dir.as_host().to_host_path_buf());
                }
                visited += 1;
                current = dir.parent();
            }
            Ok(found)
        }
    }

    /// #3009: a `.h` header sitting next to C++ sources must highlight with
    /// the C++ grammar, not just route to clangd in C++ mode. Before the
    /// alignment step the id said `cpp` while the grammar and the status-bar
    /// label said `C`.
    #[test]
    fn test_h_header_beside_cpp_sibling_detects_cpp_grammar() {
        let tmp = tempfile::tempdir().unwrap();
        let header = tmp.path().join("widget.h");
        std::fs::write(&header, "namespace ui { class Widget {}; }\n").unwrap();
        std::fs::write(tmp.path().join("widget.cpp"), "").unwrap();

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected =
            DetectedLanguage::from_path(&header, None, &registry, &languages, &StdFileSystem);

        assert_eq!(detected.name, "cpp");
        assert_eq!(detected.display_name, "C++");
        assert_eq!(detected.ts_language, Some(Language::Cpp));
    }

    /// The mirror case: the same bytes in a plain C project stay C, so the
    /// promotion can't turn every header into C++.
    #[test]
    fn test_h_header_in_pure_c_project_stays_c_grammar() {
        let tmp = tempfile::tempdir().unwrap();
        let header = tmp.path().join("widget.h");
        std::fs::write(&header, "namespace ui { class Widget {}; }\n").unwrap();
        std::fs::write(tmp.path().join("widget.c"), "").unwrap();

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected =
            DetectedLanguage::from_path(&header, None, &registry, &languages, &StdFileSystem);

        assert_eq!(detected.name, "c");
        assert_eq!(detected.display_name, "C");
        assert_eq!(detected.ts_language, Some(Language::C));
    }

    /// The pre-existing user workaround — moving `h` into
    /// `languages.cpp.extensions` — must still force C++ unconditionally,
    /// with no C++ sibling anywhere in the tree.
    #[test]
    fn test_user_config_can_force_h_to_cpp_without_siblings() {
        let tmp = tempfile::tempdir().unwrap();
        let header = tmp.path().join("lonely.h");
        std::fs::write(&header, "").unwrap();

        let mut languages = default_languages();
        languages.get_mut("c").unwrap().extensions = vec!["c".to_string()];
        languages
            .get_mut("cpp")
            .unwrap()
            .extensions
            .push("h".to_string());
        let registry = registry_with(&languages);
        let detected =
            DetectedLanguage::from_path(&header, None, &registry, &languages, &StdFileSystem);

        assert_eq!(detected.name, "cpp");
        assert_eq!(detected.ts_language, Some(Language::Cpp));
    }

    /// And the other direction: a user with no `cpp` language configured
    /// keeps the C grammar even in a tree full of C++ sources.
    #[test]
    fn test_user_config_without_cpp_language_keeps_h_as_c() {
        let tmp = tempfile::tempdir().unwrap();
        let header = tmp.path().join("widget.h");
        std::fs::write(&header, "").unwrap();
        std::fs::write(tmp.path().join("widget.cpp"), "").unwrap();

        let mut languages = default_languages();
        languages.remove("cpp");
        let registry = registry_with(&languages);
        let detected =
            DetectedLanguage::from_path(&header, None, &registry, &languages, &StdFileSystem);

        assert_eq!(detected.name, "c");
        assert_eq!(detected.ts_language, Some(Language::C));
    }

    /// Aliasing a built-in grammar under a custom config key must keep that
    /// grammar — the alignment step resolves `[languages.mylang].grammar` and
    /// lands on the very entry the path lookup already produced.
    #[test]
    fn test_config_alias_keeps_aliased_grammar() {
        let mut languages = default_languages();
        let mut alias = languages.get("rust").cloned().unwrap();
        alias.extensions = vec!["ml2".to_string()];
        alias.grammar = "Rust".to_string();
        languages.insert("mylang".to_string(), alias);
        let registry = registry_with(&languages);

        let detected = DetectedLanguage::from_path(
            Path::new("a.ml2"),
            None,
            &registry,
            &languages,
            &StdFileSystem,
        );
        assert_eq!(detected.name, "mylang");
        assert_eq!(detected.ts_language, Some(Language::Rust));
    }

    /// A config key whose grammar the registry knows nothing about must not
    /// downgrade the highlighting the path lookup already resolved.
    #[test]
    fn test_unknown_config_grammar_keeps_path_resolved_highlighter() {
        let mut languages = default_languages();
        let mut odd = languages.get("rust").cloned().unwrap();
        odd.extensions = vec!["rs".to_string()];
        odd.grammar = "no-such-grammar".to_string();
        languages.remove("rust");
        languages.insert("weird".to_string(), odd);
        // Deliberately *not* applying the config: the registry still resolves
        // `.rs` to Rust, and the unknown grammar name must leave it alone.
        let registry = GrammarRegistry::default();

        let detected = DetectedLanguage::from_path(
            Path::new("a.rs"),
            None,
            &registry,
            &languages,
            &StdFileSystem,
        );
        assert_eq!(detected.name, "weird");
        assert_eq!(detected.ts_language, Some(Language::Rust));
    }

    /// The remote fix, stated positively: the C++ sibling exists only in the
    /// injected filesystem, at a path `std::fs` cannot open. Before the
    /// filesystem was threaded through, the probe called `std::fs::read_dir`
    /// on `/remote-project/src`, got `NotFound`, and left the header as C —
    /// which is exactly what an SSH user saw for every header in a remote
    /// C++ tree.
    #[test]
    fn test_h_header_promotion_reads_injected_filesystem_not_local_disk() {
        let fs = FakeTree::new()
            .remote()
            .file("/remote-project/src/widget.h", "")
            .file("/remote-project/src/widget.cpp", "");
        assert!(
            !Path::new("/remote-project/src/widget.cpp").exists(),
            "the fixture must not exist on the real disk, or it proves nothing"
        );

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected = DetectedLanguage::from_path(
            Path::new("/remote-project/src/widget.h"),
            None,
            &registry,
            &languages,
            &fs,
        );

        assert_eq!(detected.name, "cpp");
        assert_eq!(detected.display_name, "C++");
        assert_eq!(detected.ts_language, Some(Language::Cpp));
    }

    /// The same fix stated negatively, and the sharper half: the process's
    /// own disk *does* hold a C++ sibling next to the header path, while the
    /// injected filesystem holds only C. A probe that still reached for
    /// `std::fs` would promote to C++ here; the correct answer is C, because
    /// the injected filesystem is the one that owns the file.
    #[test]
    fn test_h_header_promotion_ignores_local_disk_when_injected_fs_says_c() {
        let tmp = tempfile::tempdir().unwrap();
        let header = tmp.path().join("widget.h");
        std::fs::write(&header, "").unwrap();
        std::fs::write(tmp.path().join("widget.cpp"), "").unwrap();

        // The fake reports the same directory containing only C sources.
        let dir = tmp.path().to_string_lossy().to_string();
        let fs = FakeTree::new()
            .remote()
            .file(&format!("{dir}/widget.h"), "")
            .file(&format!("{dir}/widget.c"), "");

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected = DetectedLanguage::from_path(&header, None, &registry, &languages, &fs);

        assert_eq!(
            detected.name, "c",
            "promotion must follow the injected filesystem, not the local disk"
        );
        assert_eq!(detected.ts_language, Some(Language::C));
    }

    /// A header under `include/` whose build DB sits at the project root is
    /// detected the same over SSH as locally — and the ancestor climb costs
    /// the remote host a single request, not one per level. A remote
    /// filesystem's sync calls are blocking round trips on the
    /// single-threaded editor loop, and this runs on the file-open path, so
    /// the round-trip count is the property worth pinning.
    #[test]
    fn test_remote_ancestor_search_is_one_round_trip() {
        let fs = FakeTree::new()
            .remote()
            .file("/proj/include/widget.h", "")
            .file(
                "/proj/compile_commands.json",
                r#"[{"command":"clang++ -std=c++17 -c widget.cpp"}]"#,
            );

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected = DetectedLanguage::from_path(
            Path::new("/proj/include/widget.h"),
            None,
            &registry,
            &languages,
            &fs,
        );

        assert_eq!(
            detected.name, "cpp",
            "a remote header in a C++ tree resolves exactly as a local one does"
        );
        assert_eq!(
            fs.find_up_calls(),
            1,
            "the whole ancestor climb must be one server-side call"
        );
        // The listing, plus the metadata + read of the one build DB found.
        assert_eq!(
            fs.ops(),
            3,
            "no per-directory op may reach a remote host during the climb"
        );
    }

    /// The mirror: the identical tree on a *local* filesystem reaches the
    /// same answer through the trait's per-directory default, so the remote
    /// override is an optimisation rather than a second behaviour.
    #[test]
    fn test_local_probe_still_walks_ancestors_for_compile_commands() {
        let fs = FakeTree::new().file("/proj/include/widget.h", "").file(
            "/proj/compile_commands.json",
            r#"[{"command":"clang++ -std=c++17 -c widget.cpp"}]"#,
        );

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected = DetectedLanguage::from_path(
            Path::new("/proj/include/widget.h"),
            None,
            &registry,
            &languages,
            &fs,
        );

        assert_eq!(detected.name, "cpp");
        assert_eq!(detected.ts_language, Some(Language::Cpp));
    }

    /// `FileSystem::read_range` is `read_exact`-shaped: asking for more bytes
    /// than the file holds fails outright. The marker read therefore clamps
    /// to the file's real size, and a small `compile_commands.json` — the
    /// normal case — must still be read rather than erroring into "not C++".
    #[test]
    fn test_small_compile_commands_is_read_despite_the_one_mib_cap() {
        let fs = FakeTree::new().file("/proj/include/widget.h", "").file(
            "/proj/compile_commands.json",
            r#"[{"command":"g++ -c a.cpp"}]"#,
        );

        let languages = default_languages();
        let registry = registry_with(&languages);
        let detected = DetectedLanguage::from_path(
            Path::new("/proj/include/widget.h"),
            None,
            &registry,
            &languages,
            &fs,
        );

        assert_eq!(detected.name, "cpp");
    }

    /// Detection must not probe the filesystem at all for the overwhelming
    /// majority of files — only a `.h` resolving to `c` in a config that
    /// knows `cpp` can trigger it. Guards the ordering in `detect_language`
    /// that keeps file open off the I/O path for everything else.
    #[test]
    fn test_non_header_paths_touch_no_filesystem() {
        let fs = FakeTree::new().remote();
        let languages = default_languages();
        let registry = registry_with(&languages);

        for name in ["/proj/main.rs", "/proj/main.c", "/proj/widget.hpp"] {
            let _ = DetectedLanguage::from_path(Path::new(name), None, &registry, &languages, &fs);
        }

        assert_eq!(fs.ops(), 0, "no filesystem access for non-`.h` paths");
    }
}
