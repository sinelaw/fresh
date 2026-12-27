//! A document's language, found in the editor's grammar catalog: the key
//! its language server is configured by, the grammar the client highlights
//! it with, and its line-comment prefix.

use fresh_editor_core::config::{Config, LanguageConfig};
use fresh_editor_core::model::filesystem::FileSystem;
use fresh_editor_core::primitives::detected_language::DetectedLanguage;
use fresh_editor_core::primitives::grammar::{GrammarEntry, GrammarRegistry};
use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, RwLock};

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

static TABLE: RwLock<Option<Arc<Table>>> = RwLock::new(None);

/// The table's lock, poison and all. A panic under it (building a table, or
/// a test's own failure while the pin holds it) says nothing about the
/// table, which is rebuilt from a configuration either way — and `forget`
/// runs from a guard's `Drop`, where panicking a second time would abort
/// the process and take a test binary's other results with it.
fn held<T>(lock: std::sync::LockResult<T>) -> T {
    lock.unwrap_or_else(|e| e.into_inner())
}

/// The table, from the configuration given to [`configure`], else the
/// user's for the folder the server runs in ([`config_at`]), else the
/// defaults.
fn table() -> Arc<Table> {
    if let Some(table) = held(TABLE.read()).as_ref() {
        return table.clone();
    }
    held(TABLE.write())
        .get_or_insert_with(|| {
            let config = crate::config_io::DirectoryContext::from_system()
                .map(|dirs| config_at(&dirs, &std::env::current_dir().unwrap_or_default()))
                .unwrap_or_default();
            Arc::new(Table::new(&config))
        })
        .clone()
}

/// Forget the languages, and the packages they were scanned from, so the
/// next [`configure`] builds them again.
///
/// For a test that installs languages of its own (a language pack under a
/// config folder of its own): the table is one per process and the
/// integration tests share a process, so a test whose languages must be
/// the server's would otherwise keep a neighbour's — and leave its own,
/// built from a directory it then deletes, to every test after it. The pin
/// that owns the other config globals calls this at both ends, so no test
/// has to remember (`tests/common/global_state.rs`).
#[doc(hidden)]
pub fn forget() {
    *held(TABLE.write()) = None;
    crate::app::SessionLanguages::forget_installed();
}

/// Lay the languages and language servers of the packages installed under
/// `dirs` beneath `config`, as the editor lays them under its own at
/// startup ([`crate::app::SessionLanguages`]).
///
/// A language pack declares its file extensions and its language server in
/// its own manifest, and no configuration file holds either. So a
/// configuration the workspace server reads from the files knew nothing of
/// the pack: its files resolved to no language, which left their documents'
/// edits and saves going to no server at all, and a workspace opened
/// without an editor window of its own had no command to start one with
/// (#4002).
///
/// Laid *under*: a language the user's own configuration names at all is
/// left as it is, whole, and so is a server already configured for one, so
/// a configuration that carries the packs already (an editor's) comes back
/// unchanged. A `languages.<id>` block of the user's therefore replaces the
/// pack's entry rather than merging with it, which is how the editor has
/// always laid its own packs ([`crate::app::SessionLanguages::reapply`]).
pub(crate) fn with_installed_packages(
    dirs: &crate::config_io::DirectoryContext,
    config: &mut Config,
) {
    crate::app::SessionLanguages::installed(&dirs.config_dir).reapply(config);
}

/// The editor's configuration for a workspace at `root`, as the workspace
/// server reads it: the editor's layers (system, user, the project's) as the
/// editor loads them for that folder, with the installed packages'
/// languages and language servers under them.
pub(crate) fn config_at(dirs: &crate::config_io::DirectoryContext, root: &Path) -> Config {
    let mut config = Config::load_with_layers(dirs, root);
    with_installed_packages(dirs, &mut config);
    config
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
    held(TABLE.write()).get_or_insert_with(|| Arc::new(Table::new(config)));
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

impl Table {
    /// `entry`'s language for a file at `path` (an untitled document has
    /// none): a dialect grammar registered for the file's extension, such as
    /// TypeScriptReact for `.tsx`, is the one it is highlighted with.
    fn of_entry(&self, entry: &GrammarEntry, path: Option<&Path>) -> Language {
        let syntax = path
            .map_or(entry.engines.syntect, |p| entry.syntect_for_path(p))
            .map(|index| self.registry.syntax_set().syntaxes()[index].name.clone());
        Language {
            id: entry.language_id.clone(),
            syntax,
            comment: self
                .config
                .get(&entry.language_id)
                .and_then(|config| config.comment_prefix.clone()),
        }
    }

    /// The language the editor's detection gives: its id (a `[languages]`
    /// key when the user's configuration has one for it), its grammar's
    /// syntax and comment prefix; none for plain text.
    fn of_detected(&self, d: &DetectedLanguage, path: Option<&Path>) -> Option<Language> {
        if d.name == DetectedLanguage::plain_text().name {
            return None;
        }
        let syntax = self
            .registry
            .catalog()
            .iter()
            .find(|e| e.display_name == d.display_name)
            .and_then(|e| self.of_entry(e, path).syntax);
        Some(Language {
            id: d.name.clone(),
            syntax,
            comment: self
                .config
                .get(&d.name)
                .and_then(|config| config.comment_prefix.clone()),
        })
    }

    /// See [`of_file`].
    fn of_file(
        &self,
        path: &Path,
        first_line: Option<&str>,
        fs: &dyn FileSystem,
    ) -> Option<Language> {
        let d = DetectedLanguage::from_path_with_fallback(
            path,
            first_line,
            &self.registry,
            &self.config,
            self.default_language.as_deref(),
            fs,
        );
        self.of_detected(&d, Some(path))
    }

    /// See [`of_path`].
    fn of_path(&self, path: &Path, first_line: Option<&str>) -> Option<Language> {
        self.registry
            .find_by_path(path, first_line)
            .map(|entry| self.of_entry(entry, Some(path)))
    }

    /// See [`by_id`].
    fn by_id(&self, id: &str, path: Option<&Path>) -> Option<Language> {
        let d = DetectedLanguage::from_language_id(id, path, &self.registry, &self.config);
        self.of_detected(&d, path)
    }

    /// See [`catalog`].
    fn catalog(&self) -> Vec<crate::workspace_server::protocol::msg::LanguageName> {
        let mut entries: Vec<&GrammarEntry> = self.registry.catalog().iter().collect();
        entries.sort_by_key(|entry| entry.display_name.to_lowercase());
        entries
            .into_iter()
            .map(
                |entry| crate::workspace_server::protocol::msg::LanguageName {
                    language: entry.language_id.clone(),
                    syntax: self.of_entry(entry, None).syntax,
                    name: entry.display_name.clone(),
                },
            )
            .collect()
    }
}

/// The language of the file at `path` (on `fs`), whose first line is
/// `first_line`, detected as the editor detects a file's it opens
/// ([`DetectedLanguage::from_path_with_fallback`]).
pub fn of_file(path: &Path, first_line: Option<&str>, fs: &dyn FileSystem) -> Option<Language> {
    table().of_file(path, first_line, fs)
}

/// The language of the file at `path`, whose first line is `first_line`
/// (for a shebang, when the name says nothing), by its name alone.
pub fn of_path(path: &Path, first_line: Option<&str>) -> Option<Language> {
    table().of_path(path, first_line)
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
    table().by_id(id, path)
}

/// Every language a document can be set to (`doc.formats`), by display
/// name: `{language, syntax, name}`.
pub fn catalog() -> Vec<crate::workspace_server::protocol::msg::LanguageName> {
    table().catalog()
}

#[cfg(test)]
mod tests {
    use super::*;
    use fresh_editor_core::model::filesystem::StdFileSystem;

    /// A config folder with the language pack `stublang` installed, as the
    /// package manager leaves one: a grammar claiming `.stub` files and a
    /// language server, both declared in the pack's own manifest and
    /// nowhere else.
    fn with_a_language_pack(dir: &Path) -> crate::config_io::DirectoryContext {
        let dirs = crate::config_io::DirectoryContext::for_testing(dir);
        let pack = dirs
            .config_dir
            .join("languages")
            .join("packages")
            .join("stublang");
        std::fs::create_dir_all(pack.join("grammars")).unwrap();
        std::fs::write(
            pack.join("grammars").join("Stub.sublime-syntax"),
            "%YAML 1.2\n---\nname: StubLang\nscope: source.stublang\n\
             file_extensions: [stub]\n\ncontexts:\n  main: []\n",
        )
        .unwrap();
        std::fs::write(
            pack.join("package.json"),
            r#"{
              "name": "stublang",
              "version": "1.0.0",
              "fresh": {
                "grammar": {
                  "file": "grammars/Stub.sublime-syntax",
                  "extensions": ["stub"]
                },
                "lsp": { "command": "stub-language-server" }
              }
            }"#,
        )
        .unwrap();
        dirs
    }

    /// A file of a language pack's own extension resolves to that pack's
    /// language, so its documents are the language server's.
    ///
    /// The pack's extensions live in its manifest and in no configuration
    /// file, so the configuration read here used to know nothing of them:
    /// the file resolved to plain text, and a document with no language is
    /// one no server is told of — no `didChange`, no `didSave` (#4002).
    #[test]
    fn a_language_packs_files_resolve_to_its_language() {
        let dir = tempfile::tempdir().unwrap();
        let dirs = with_a_language_pack(dir.path());
        let root = dir.path().join("project");
        std::fs::create_dir_all(&root).unwrap();
        let file = root.join("main.stub");
        std::fs::write(&file, "x\n").unwrap();

        let table = Table::new(&config_at(&dirs, &root));
        let language = table.of_file(&file, None, &StdFileSystem);
        assert_eq!(
            language.map(|l| l.id),
            Some("stublang".to_string()),
            "a file of the pack's extension is the pack's language"
        );
    }

    /// And the pack's language server is in that configuration, so a
    /// workspace opened without an editor window of its own has a command
    /// to start one with.
    #[test]
    fn a_language_packs_server_is_in_the_configuration() {
        let dir = tempfile::tempdir().unwrap();
        let dirs = with_a_language_pack(dir.path());
        let root = dir.path().join("project");
        std::fs::create_dir_all(&root).unwrap();

        let config = config_at(&dirs, &root);
        let servers = config.lsp.get("stublang").expect("the pack's servers");
        assert_eq!(
            servers
                .as_slice()
                .iter()
                .map(|s| s.command.clone())
                .collect::<Vec<_>>(),
            vec!["stub-language-server".to_string()]
        );
    }
}
