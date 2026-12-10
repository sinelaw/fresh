//! A document's language, found in the editor's grammar catalog: the key
//! its language server is configured by, the grammar the client highlights
//! it with, and its line-comment prefix.

use fresh_editor_core::config::{Config, LanguageConfig};
use fresh_editor_core::model::filesystem::FileSystem;
use fresh_editor_core::primitives::detected_language::DetectedLanguage;
use fresh_editor_core::primitives::grammar::{GrammarEntry, GrammarRegistry};
use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, OnceLock};

/// The languages as the user's configuration has them: the editor's
/// grammars with the user's language settings applied (their file globs
/// and names, the grammar files they point at), as the editor builds its
/// registry before its first lookup, and their per-language settings.
struct Table {
    registry: Arc<GrammarRegistry>,
    config: HashMap<String, LanguageConfig>,
    /// The language a file detection finds none for is given.
    default_language: Option<String>,
}

impl Table {
    fn new(config: &Config) -> Self {
        let mut registry = GrammarRegistry::defaults_only();
        GrammarRegistry::apply_languages(&mut registry, &config.languages);
        Table {
            registry,
            config: config.languages.clone(),
            default_language: config.default_language.clone(),
        }
    }
}

static TABLE: OnceLock<Table> = OnceLock::new();

/// The table, from the configuration given to [`configure`], else the
/// user's (as the editor loads it), else the defaults.
fn table() -> &'static Table {
    TABLE.get_or_init(|| {
        let config = crate::config_io::DirectoryContext::from_system()
            .map(|dirs| {
                Config::load_with_layers(&dirs, &std::env::current_dir().unwrap_or_default())
            })
            .unwrap_or_default();
        Table::new(&config)
    })
}

/// The grammar catalog the languages are found in: the editor's grammars
/// with the user's language settings applied.
pub fn grammars() -> Arc<GrammarRegistry> {
    table().registry.clone()
}

/// The languages from `config` (the editor's, when it hosts the server):
/// once, before the first document; later calls change nothing.
pub fn configure(config: &Config) {
    // Set once per process: a second server keeps the first's languages,
    // and builds no table only to drop it.
    TABLE.get_or_init(|| Table::new(config));
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Language {
    /// The catalog's language id ("rust", "typescript", "bash"): the key
    /// language servers are configured by.
    pub id: String,
    /// The syntect syntax the client highlights it with (`hl_open`); none
    /// for a language only tree-sitter knows.
    pub syntax: Option<String>,
    /// Its line-comment prefix, when it has one.
    pub comment: Option<String>,
}

impl Language {
    /// `entry`'s language for a file at `path` (an untitled document has
    /// none): a dialect grammar registered for the file's extension, such as
    /// TypeScriptReact for `.tsx`, is the one it is highlighted with.
    fn of_entry(entry: &GrammarEntry, path: Option<&Path>) -> Self {
        let syntax = path
            .map_or(entry.engines.syntect, |p| entry.syntect_for_path(p))
            .map(|index| table().registry.syntax_set().syntaxes()[index].name.clone());
        Language {
            id: entry.language_id.clone(),
            syntax,
            comment: table()
                .config
                .get(&entry.language_id)
                .and_then(|config| config.comment_prefix.clone()),
        }
    }
}

/// The language the editor's detection gives: its id (a `[languages]` key
/// when the user's configuration has one for it), its grammar's syntax
/// and comment prefix; none for plain text.
fn of_detected(d: &DetectedLanguage, path: Option<&Path>) -> Option<Language> {
    if d.name == DetectedLanguage::plain_text().name {
        return None;
    }
    let t = table();
    let syntax = t
        .registry
        .catalog()
        .iter()
        .find(|e| e.display_name == d.display_name)
        .and_then(|e| Language::of_entry(e, path).syntax);
    Some(Language {
        id: d.name.clone(),
        syntax,
        comment: t
            .config
            .get(&d.name)
            .and_then(|config| config.comment_prefix.clone()),
    })
}

/// The language of the file at `path` (on `fs`), whose first line is
/// `first_line`, detected as the editor detects a file's it opens
/// ([`DetectedLanguage::from_path_with_fallback`]).
pub fn of_file(path: &Path, first_line: Option<&str>, fs: &dyn FileSystem) -> Option<Language> {
    let t = table();
    let d = DetectedLanguage::from_path_with_fallback(
        path,
        first_line,
        &t.registry,
        &t.config,
        t.default_language.as_deref(),
        fs,
    );
    of_detected(&d, Some(path))
}

/// The language of the file at `path`, whose first line is `first_line`
/// (for a shebang, when the name says nothing), by its name alone.
pub fn of_path(path: &Path, first_line: Option<&str>) -> Option<Language> {
    table()
        .registry
        .find_by_path(path, first_line)
        .map(|entry| Language::of_entry(entry, Some(path)))
}

/// The language of a virtual buffer named `name`, as the editor detects
/// it when it makes one (`DetectedLanguage::from_virtual_name`): the
/// language of the file the name stands for (`*abc123:src/a.rs*`).
pub fn of_virtual_name(name: &str) -> Option<Language> {
    let path = fresh_editor_core::primitives::detected_language::virtual_name_file(name);
    of_path(path, None)
}

/// The language of id `id` (a `[languages]` key or a catalog id), for a
/// document of the file at `path` (if any), as the editor resolves one
/// ([`DetectedLanguage::from_language_id`]).
pub fn by_id(id: &str, path: Option<&Path>) -> Option<Language> {
    let t = table();
    let d = DetectedLanguage::from_language_id(id, path, &t.registry, &t.config);
    of_detected(&d, path)
}

/// Every language a document can be set to (`doc.formats`), by display
/// name: `{language, syntax, name}`.
pub fn catalog() -> Vec<crate::workspace_server::protocol::msg::LanguageName> {
    let mut entries: Vec<&GrammarEntry> = table().registry.catalog().iter().collect();
    entries.sort_by_key(|entry| entry.display_name.to_lowercase());
    entries
        .into_iter()
        .map(
            |entry| crate::workspace_server::protocol::msg::LanguageName {
                language: entry.language_id.clone(),
                syntax: Language::of_entry(entry, None).syntax,
                name: entry.display_name.clone(),
            },
        )
        .collect()
}
