//! Package manifest types and startup package scanning.
//!
//! This module handles loading installed packages (language packs, bundles) at
//! startup from Rust, replacing the JS-based `loadInstalledPackages()` in the
//! pkg plugin. This eliminates async grammar rebuilds from plugin callbacks.

use std::path::{Path, PathBuf};

use schemars::JsonSchema;
use serde::Deserialize;

use crate::config::LanguageConfig;
use crate::primitives::grammar::GrammarSpec;
use crate::types::{LspServerConfig, ProcessLimits};
pub use fresh_core::plugin_source::PluginSource;

// ── Manifest types ──────────────────────────────────────────────────────

/// Top-level package.json manifest for Fresh packages.
///
/// Matches the schema in `plugins/schemas/package.schema.json`.
/// All optional fields use `#[serde(default)]` so that unknown or missing
/// fields are silently ignored — ensuring forward compatibility.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[schemars(
    title = "Fresh Package Manifest",
    description = "Schema for Fresh plugin and theme package.json files"
)]
pub struct PackageManifest {
    /// Package name (lowercase, hyphens allowed)
    #[schemars(regex(pattern = r"^[a-z0-9-]+$"))]
    pub name: String,

    /// Semantic version (e.g., 1.0.0)
    #[serde(default)]
    #[schemars(regex(pattern = r"^\d+\.\d+\.\d+"))]
    pub version: Option<String>,

    /// Short package description
    #[serde(default)]
    pub description: Option<String>,

    /// Package type
    #[serde(rename = "type", default)]
    pub package_type: Option<PackageType>,

    /// Fresh-specific configuration
    #[serde(default)]
    pub fresh: Option<FreshManifestConfig>,

    /// Author name
    #[serde(default)]
    pub author: Option<String>,

    /// SPDX license identifier
    #[serde(default)]
    pub license: Option<String>,

    /// Git repository URL
    #[serde(default)]
    pub repository: Option<String>,

    /// Search keywords
    #[serde(default)]
    pub keywords: Vec<String>,

    /// Package dependencies (reserved for future use)
    #[serde(default)]
    pub dependencies: std::collections::HashMap<String, String>,
}

/// Package type discriminator.
#[derive(Debug, Clone, Deserialize, JsonSchema, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum PackageType {
    Plugin,
    Theme,
    ThemePack,
    Language,
    Bundle,
}

/// The `fresh` configuration block inside a package manifest.
#[derive(Debug, Clone, Default, Deserialize, JsonSchema)]
pub struct FreshManifestConfig {
    /// Minimum required Fresh version
    #[serde(default)]
    pub min_version: Option<String>,

    /// Minimum required plugin API version
    #[serde(default)]
    pub min_api_version: Option<u32>,

    /// Plugin entry point file
    #[serde(default)]
    pub entry: Option<String>,

    /// Plugin entry point file (alias for entry)
    #[serde(default)]
    pub main: Option<String>,

    /// Single theme JSON file path (for theme packages)
    #[serde(default)]
    pub theme: Option<String>,

    /// Theme definitions (for theme packs and bundles)
    #[serde(default)]
    pub themes: Vec<BundleTheme>,

    /// JSON Schema for plugin configuration options
    #[serde(default)]
    pub config_schema: Option<serde_json::Value>,

    /// Grammar configuration (for language packs)
    #[serde(default)]
    pub grammar: Option<GrammarManifestConfig>,

    /// Language configuration (for language packs)
    #[serde(default)]
    pub language: Option<LanguageManifestConfig>,

    /// LSP server configuration (for language packs)
    #[serde(default)]
    pub lsp: Option<LspManifestConfig>,

    /// Language definitions (for bundles)
    #[serde(default)]
    pub languages: Vec<BundleLanguage>,

    /// Plugin definitions (for bundles)
    #[serde(default)]
    pub plugins: Vec<BundlePlugin>,
}

/// Grammar file configuration within a package manifest.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct GrammarManifestConfig {
    /// Path to grammar file (.sublime-syntax or .tmLanguage), relative to package
    pub file: String,

    /// File extensions this grammar handles (e.g., ["rs", "rust"])
    #[serde(default)]
    pub extensions: Vec<String>,

    /// Exact file names or path globs this grammar handles, for files an
    /// extension can't single out (e.g. ["nginx.conf"])
    #[serde(default)]
    pub filenames: Vec<String>,

    /// Regex pattern for shebang/first-line detection
    #[serde(rename = "firstLine", default)]
    pub first_line: Option<String>,

    /// Optional short name alias for this grammar (e.g., "hare").
    /// Must be unique across all grammars; collisions are rejected with a warning.
    #[serde(rename = "shortName", default)]
    pub short_name: Option<String>,
}

/// Language configuration within a package manifest (camelCase to match JSON schema).
#[derive(Debug, Clone, Default, Deserialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct LanguageManifestConfig {
    /// Line comment prefix (e.g., "//" or "#")
    #[serde(default)]
    pub comment_prefix: Option<String>,

    /// Block comment start marker (e.g., "/*")
    #[serde(default)]
    pub block_comment_start: Option<String>,

    /// Block comment end marker (e.g., "*/")
    #[serde(default)]
    pub block_comment_end: Option<String>,

    /// Default tab size for this language
    #[serde(default)]
    pub tab_size: Option<usize>,

    /// Use tabs instead of spaces
    #[serde(default)]
    pub use_tabs: Option<bool>,

    /// Enable automatic indentation
    #[serde(default)]
    pub auto_indent: Option<bool>,

    /// Whether to show whitespace tab indicators
    #[serde(default)]
    pub show_whitespace_tabs: Option<bool>,

    /// Formatter configuration
    #[serde(default)]
    pub formatter: Option<FormatterManifestConfig>,

    /// Edit rules for Enter / Tab / Shift+Tab: the language's `edit_rules`
    /// setting, in the same format. A rule that doesn't compile is skipped
    /// with a warning.
    #[serde(default)]
    pub edit_rules: Vec<fresh_core::api::EditRule>,
}

/// Formatter configuration within a package manifest.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct FormatterManifestConfig {
    /// Formatter command (e.g., "rustfmt", "prettier")
    pub command: String,

    /// Arguments to pass to the formatter
    #[serde(default)]
    pub args: Vec<String>,
}

/// LSP server configuration within a package manifest (camelCase to match JSON schema).
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct LspManifestConfig {
    /// LSP server command
    pub command: String,

    /// Arguments to pass to the server
    #[serde(default)]
    pub args: Vec<String>,

    /// Auto-start the server when a matching file is opened
    #[serde(default)]
    pub auto_start: Option<bool>,

    /// LSP initialization options
    #[serde(default)]
    pub initialization_options: Option<serde_json::Value>,

    /// Process resource limits
    #[serde(default)]
    pub process_limits: Option<ProcessLimitsManifestConfig>,
}

/// Process limits within a package manifest (camelCase to match JSON schema).
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct ProcessLimitsManifestConfig {
    #[serde(default)]
    pub max_memory_percent: Option<u32>,
    #[serde(default)]
    pub max_cpu_percent: Option<u32>,
    #[serde(default)]
    pub enabled: Option<bool>,
}

/// A language entry within a bundle manifest.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct BundleLanguage {
    /// Language identifier (e.g., "elixir", "heex")
    pub id: String,

    /// Grammar configuration for this language
    #[serde(default)]
    pub grammar: Option<GrammarManifestConfig>,

    /// Language configuration for this language
    #[serde(default)]
    pub language: Option<LanguageManifestConfig>,

    /// LSP server configuration for this language
    #[serde(default)]
    pub lsp: Option<LspManifestConfig>,
}

/// A plugin entry within a bundle manifest.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct BundlePlugin {
    /// Plugin entry point file relative to package
    pub entry: String,
}

/// A theme entry within a package manifest.
#[derive(Debug, Clone, Deserialize, JsonSchema)]
pub struct BundleTheme {
    /// Theme JSON file path relative to package
    pub file: String,

    /// Display name for the theme
    pub name: String,

    /// Theme variant (dark or light)
    #[serde(default)]
    pub variant: Option<ThemeVariant>,
}

/// Theme variant (dark or light).
#[derive(Debug, Clone, Deserialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum ThemeVariant {
    Dark,
    Light,
}

// ── Conversion helpers ──────────────────────────────────────────────────

impl LanguageManifestConfig {
    /// The same settings in the form a plugin registers them
    /// (`registerLanguageConfig`).
    pub fn to_pack_config(&self) -> fresh_core::api::LanguagePackConfig {
        fresh_core::api::LanguagePackConfig {
            comment_prefix: self.comment_prefix.clone(),
            block_comment_start: self.block_comment_start.clone(),
            block_comment_end: self.block_comment_end.clone(),
            use_tabs: self.use_tabs,
            tab_size: self.tab_size,
            auto_indent: self.auto_indent,
            show_whitespace_tabs: self.show_whitespace_tabs,
            formatter: self
                .formatter
                .as_ref()
                .map(|f| fresh_core::api::FormatterPackConfig {
                    command: f.command.clone(),
                    args: f.args.clone(),
                }),
            edit_rules: Some(self.edit_rules.clone()),
            // A pack's extensions and file names live on its grammar;
            // `pack_language_config` adds them.
            extensions: None,
            filenames: None,
        }
    }

    /// Convert to the internal `LanguageConfig`, as a plugin-registered
    /// config is ([`LanguageConfig::from_pack`]).
    pub fn to_language_config(&self, language: &str) -> LanguageConfig {
        LanguageConfig::from_pack(language, self.to_pack_config())
    }
}

impl LspManifestConfig {
    /// Convert to the internal `LspServerConfig` used by the editor.
    pub fn to_lsp_config(&self) -> LspServerConfig {
        let process_limits = self
            .process_limits
            .as_ref()
            .map(|pl| ProcessLimits {
                max_memory_percent: pl.max_memory_percent,
                max_cpu_percent: pl.max_cpu_percent,
                enabled: pl
                    .enabled
                    .unwrap_or(pl.max_memory_percent.is_some() || pl.max_cpu_percent.is_some()),
            })
            .unwrap_or_default();

        LspServerConfig {
            command: self.command.clone(),
            args: Some(self.args.clone()),
            enabled: true,
            auto_start: self.auto_start.unwrap_or(true),
            initialization_options: self.initialization_options.clone(),
            process_limits,
            ..Default::default()
        }
    }
}

// ── Package scanner ─────────────────────────────────────────────────────

/// Results of scanning installed packages at startup.
#[derive(Debug, Default)]
pub struct PackageScanResult {
    /// Language configs to insert into Config.languages (package defaults)
    pub language_configs: Vec<(String, LanguageConfig)>,
    /// LSP configs to apply (package defaults)
    pub lsp_configs: Vec<(String, LspServerConfig)>,
    /// Additional grammar files for the background build
    pub additional_grammars: Vec<GrammarSpec>,
    /// The installed packages' plugins, in load order: each plugin
    /// package (`plugins/packages/*`), then each bundle's plugins. A
    /// package's plugins are the entry files its manifest names.
    pub plugin_packages: Vec<PluginSource>,
    /// Bundle theme directories (for theme loader to scan)
    pub bundle_theme_dirs: Vec<PathBuf>,
}

/// Scan all installed packages and collect configs, grammars, plugins, and theme dirs.
///
/// This replaces the JS `loadInstalledPackages()` function, running synchronously
/// during editor startup before plugin loading. The scan covers:
/// - `plugins/packages/` — plugin packages
/// - `languages/packages/` — language packs with grammar, language config, LSP config
/// - `bundles/packages/` — bundles with multiple languages, plugins, and themes
pub fn scan_installed_packages(config_dir: &Path) -> PackageScanResult {
    let mut result = PackageScanResult::default();

    let plugins_dir = config_dir.join("plugins").join("packages");
    if plugins_dir.is_dir() {
        scan_plugin_packages(&plugins_dir, &mut result);
    }

    // Scan language packs
    let languages_dir = config_dir.join("languages").join("packages");
    if languages_dir.is_dir() {
        scan_language_packs(&languages_dir, &mut result);
    }

    // Scan bundles
    let bundles_dir = config_dir.join("bundles").join("packages");
    if bundles_dir.is_dir() {
        scan_bundles(&bundles_dir, &mut result);
    }

    tracing::info!(
        "[package-scan] Found {} language configs, {} LSP configs, {} grammars, {} plugin packages, {} bundle theme dirs",
        result.language_configs.len(),
        result.lsp_configs.len(),
        result.additional_grammars.len(),
        result.plugin_packages.len(),
        result.bundle_theme_dirs.len(),
    );

    result
}

/// Scan language packs from `languages/packages/`.
fn scan_language_packs(dir: &Path, result: &mut PackageScanResult) {
    let entries = match std::fs::read_dir(dir) {
        Ok(e) => e,
        Err(e) => {
            tracing::debug!("[package-scan] Failed to read {:?}: {}", dir, e);
            return;
        }
    };

    for entry in entries.flatten() {
        let pkg_dir = entry.path();
        if !pkg_dir.is_dir() {
            continue;
        }
        let manifest_path = pkg_dir.join("package.json");
        if let Some(manifest) = read_manifest(&manifest_path) {
            process_language_pack(&pkg_dir, &manifest, result);
        }
    }
}

/// Process a single language pack manifest.
fn process_language_pack(
    _pkg_dir: &Path,
    manifest: &PackageManifest,
    result: &mut PackageScanResult,
) {
    let fresh = match &manifest.fresh {
        Some(f) => f,
        None => return,
    };

    let lang_id = manifest.name.clone();

    // Grammar (note: the grammar loader already handles languages/packages/ grammars
    // via load_language_pack_grammars, so we don't add them to additional_grammars here)

    // Language config. The grammar's extensions go into it too: language
    // detection maps a file to a `[languages]` key by those extensions, and
    // without them a pack's files were detected by the grammar's display
    // name instead (`name:` in the .sublime-syntax, "My Language" in the
    // scaffold) — so the pack's own LSP server and language settings, which
    // are keyed by the package name, never applied.
    if let Some(lang_config) = pack_language_config(
        &lang_id,
        fresh.language.as_ref(),
        fresh.grammar.as_ref(),
        fresh.lsp.is_some(),
    ) {
        result.language_configs.push((lang_id.clone(), lang_config));
    }

    // LSP config
    if let Some(lsp_config) = &fresh.lsp {
        result
            .lsp_configs
            .push((lang_id.clone(), lsp_config.to_lsp_config()));
    }
}

/// The package folders in `dir`, by name; hidden ones (the registry
/// index, `.index`) left out.
fn package_folders(dir: &Path) -> Vec<PathBuf> {
    let Ok(entries) = std::fs::read_dir(dir) else {
        tracing::debug!("[package-scan] Failed to read {:?}", dir);
        return Vec::new();
    };
    let mut folders: Vec<PathBuf> = entries
        .flatten()
        .map(|e| e.path())
        .filter(|p| {
            p.is_dir()
                && p.file_name()
                    .and_then(|n| n.to_str())
                    .is_some_and(|n| !n.starts_with('.'))
        })
        .collect();
    folders.sort();
    folders
}

/// Scan plugin packages from `plugins/packages/`. A package's plugin is
/// the entry file its manifest names; a folder with no `package.json`
/// (put there by hand) is a folder of loose plugins, as `<config>/plugins`
/// is.
fn scan_plugin_packages(dir: &Path, result: &mut PackageScanResult) {
    for pkg_dir in package_folders(dir) {
        let manifest_path = pkg_dir.join("package.json");
        if !manifest_path.is_file() {
            result.plugin_packages.push(PluginSource::Folder(pkg_dir));
            continue;
        }
        // An unreadable manifest names no entry; loading every script in
        // the folder instead could run one that is not a plugin.
        let Some(manifest) = read_manifest(&manifest_path) else {
            tracing::warn!(
                "[package-scan] Not loading the plugin package {:?}: its package.json could not be read",
                pkg_dir
            );
            continue;
        };
        let fresh = manifest.fresh.as_ref();
        let entry = fresh
            .and_then(|f| f.entry.clone().or_else(|| f.main.clone()))
            .unwrap_or_else(|| format!("{}.ts", manifest.name));
        let entries = vec![entry_file(&pkg_dir, &entry)];
        result.plugin_packages.push(PluginSource::Package {
            dir: pkg_dir,
            entries,
        });
    }
}

/// A manifest's plugin entry, as a path: `entry` in the package, or the
/// `.js` file of that name when a `.ts` entry is absent (a package that
/// ships its plugin compiled), as the package manager resolves it.
fn entry_file(pkg_dir: &Path, entry: &str) -> PathBuf {
    let path = pkg_dir.join(entry);
    if !path.exists() && path.extension().is_some_and(|e| e == "ts") {
        let js = path.with_extension("js");
        if js.exists() {
            return js;
        }
    }
    path
}

/// Scan bundles from `bundles/packages/`.
fn scan_bundles(dir: &Path, result: &mut PackageScanResult) {
    for pkg_dir in package_folders(dir) {
        let manifest_path = pkg_dir.join("package.json");
        if let Some(manifest) = read_manifest(&manifest_path) {
            process_bundle(&pkg_dir, &manifest, result);
        }
    }
}

/// Process a single bundle manifest.
fn process_bundle(pkg_dir: &Path, manifest: &PackageManifest, result: &mut PackageScanResult) {
    let fresh = match &manifest.fresh {
        Some(f) => f,
        None => return,
    };

    // Process each language in the bundle
    for lang in &fresh.languages {
        // Grammar
        if let Some(grammar) = &lang.grammar {
            let grammar_path = pkg_dir.join(&grammar.file);
            if grammar_path.exists() {
                result.additional_grammars.push(GrammarSpec {
                    language: lang.id.clone(),
                    path: grammar_path,
                    extensions: grammar.extensions.clone(),
                });
            } else {
                tracing::warn!(
                    "[package-scan] Grammar file not found for '{}' in bundle '{}': {:?}",
                    lang.id,
                    manifest.name,
                    grammar_path
                );
            }
        }

        // Language config (with the grammar's extensions; see
        // `pack_language_config`)
        if let Some(lang_config) = pack_language_config(
            &lang.id,
            lang.language.as_ref(),
            lang.grammar.as_ref(),
            lang.lsp.is_some(),
        ) {
            result.language_configs.push((lang.id.clone(), lang_config));
        }

        // LSP config
        if let Some(lsp_config) = &lang.lsp {
            result
                .lsp_configs
                .push((lang.id.clone(), lsp_config.to_lsp_config()));
        }
    }

    // Bundle plugins: the entry files the manifest lists, and no other
    // script in their folders.
    if !fresh.plugins.is_empty() {
        result.plugin_packages.push(PluginSource::Package {
            dir: pkg_dir.to_path_buf(),
            entries: fresh
                .plugins
                .iter()
                .map(|p| entry_file(pkg_dir, &p.entry))
                .collect(),
        });
    }

    // Bundle themes — record the bundle directory for the theme loader to scan
    if !fresh.themes.is_empty() {
        result.bundle_theme_dirs.push(pkg_dir.to_path_buf());
    }
}

/// The `[languages.<id>]` entry a language pack (or a bundle's language)
/// contributes, or `None` when it contributes nothing a language entry holds.
///
/// It carries the pack's `language` settings and the extensions its grammar
/// claims, so that detection resolves the pack's files to `id` — the key the
/// pack's LSP server and settings are registered under — whatever the
/// grammar file happens to call itself. A pack with an LSP server but no
/// `language` block still gets an entry, so the server has a language to
/// attach to.
fn pack_language_config(
    id: &str,
    language: Option<&LanguageManifestConfig>,
    grammar: Option<&GrammarManifestConfig>,
    has_lsp: bool,
) -> Option<LanguageConfig> {
    let extensions: Vec<String> = grammar
        .map(|g| {
            g.extensions
                .iter()
                .map(|e| e.trim_start_matches('.').to_string())
                .filter(|e| !e.is_empty())
                .collect()
        })
        .unwrap_or_default();
    let filenames: Vec<String> = grammar.map(|g| g.filenames.clone()).unwrap_or_default();
    if language.is_none() && extensions.is_empty() && filenames.is_empty() && !has_lsp {
        return None;
    }
    let mut config = language
        .map(|l| l.to_language_config(id))
        .unwrap_or_default();
    for ext in extensions {
        if !config.extensions.contains(&ext) {
            config.extensions.push(ext);
        }
    }
    for name in filenames {
        if !config.filenames.contains(&name) {
            config.filenames.push(name);
        }
    }
    Some(config)
}

/// Read and parse a package.json manifest, returning None on any error.
fn read_manifest(path: &Path) -> Option<PackageManifest> {
    let content = match std::fs::read_to_string(path) {
        Ok(c) => c,
        Err(e) => {
            tracing::debug!("[package-scan] Failed to read {:?}: {}", path, e);
            return None;
        }
    };

    match serde_json::from_str(&content) {
        Ok(m) => Some(m),
        Err(e) => {
            tracing::warn!("[package-scan] Failed to parse {:?}: {}", path, e);
            None
        }
    }
}

// ── Tests ───────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;

    /// A pack's files must detect as the pack's name, not as whatever the
    /// grammar file calls itself, or the LSP server registered under the
    /// pack's name never starts.
    #[test]
    fn language_pack_config_claims_grammar_extensions() {
        let dir = tempfile::tempdir().unwrap();
        let pkg = dir.path().join("languages/packages/toylang");
        std::fs::create_dir_all(pkg.join("grammars")).unwrap();
        std::fs::write(
            pkg.join("package.json"),
            r#"{
                "name": "toylang",
                "type": "language",
                "fresh": {
                    "grammar": { "file": "grammars/syntax.sublime-syntax", "extensions": ["toy", ".tl"], "filenames": ["Toyfile"] },
                    "lsp": { "command": "toylang-lsp" }
                }
            }"#,
        )
        .unwrap();

        let result = scan_installed_packages(dir.path());
        let (id, config) = result
            .language_configs
            .iter()
            .find(|(id, _)| id == "toylang")
            .expect("a grammar + LSP pack contributes a language entry");
        assert_eq!(id, "toylang");
        assert_eq!(config.extensions, vec!["toy".to_string(), "tl".to_string()]);
        assert!(result.lsp_configs.iter().any(|(id, _)| id == "toylang"));

        let languages: std::collections::HashMap<_, _> =
            result.language_configs.into_iter().collect();
        assert_eq!(
            crate::language_detect::detect_language(
                Path::new("/tmp/demo.toy"),
                &languages,
                &crate::model::filesystem::NoopFileSystem,
            )
            .as_deref(),
            Some("toylang")
        );
        assert_eq!(
            crate::language_detect::detect_language(
                Path::new("/tmp/Toyfile"),
                &languages,
                &crate::model::filesystem::NoopFileSystem,
            )
            .as_deref(),
            Some("toylang")
        );
    }

    #[test]
    fn test_parse_language_pack_manifest() {
        let json = r#"{
            "name": "hare",
            "version": "1.0.0",
            "description": "Hare language support",
            "type": "language",
            "fresh": {
                "grammar": {
                    "file": "grammars/Hare.sublime-syntax",
                    "extensions": ["ha"]
                },
                "language": {
                    "commentPrefix": "//",
                    "useTabs": true,
                    "tabSize": 8,
                    "showWhitespaceTabs": false,
                    "autoIndent": true
                },
                "lsp": {
                    "command": "hare-lsp",
                    "args": ["--stdio"],
                    "autoStart": true
                }
            }
        }"#;

        let manifest: PackageManifest = serde_json::from_str(json).unwrap();
        assert_eq!(manifest.name, "hare");
        assert_eq!(manifest.package_type, Some(PackageType::Language));

        let fresh = manifest.fresh.unwrap();
        let grammar = fresh.grammar.unwrap();
        assert_eq!(grammar.file, "grammars/Hare.sublime-syntax");
        assert_eq!(grammar.extensions, vec!["ha"]);

        let lang = fresh.language.unwrap();
        assert_eq!(lang.comment_prefix, Some("//".to_string()));
        assert_eq!(lang.use_tabs, Some(true));
        assert_eq!(lang.tab_size, Some(8));
        assert_eq!(lang.show_whitespace_tabs, Some(false));

        // Verify conversion to LanguageConfig
        let lang_config = lang.to_language_config("hare");
        assert_eq!(lang_config.comment_prefix, Some("//".to_string()));
        assert_eq!(lang_config.use_tabs, Some(true));
        assert_eq!(lang_config.tab_size, Some(8));
        assert!(!lang_config.show_whitespace_tabs);

        let lsp = fresh.lsp.unwrap();
        assert_eq!(lsp.command, "hare-lsp");
        assert_eq!(lsp.args, vec!["--stdio".to_string()]);
        assert_eq!(lsp.auto_start, Some(true));

        // Verify conversion to LspServerConfig
        let lsp_config = lsp.to_lsp_config();
        assert_eq!(lsp_config.command, "hare-lsp");
        assert!(lsp_config.auto_start);
        assert!(lsp_config.enabled);
    }

    #[test]
    fn test_parse_bundle_manifest() {
        let json = r##"{
            "name": "elixir-bundle",
            "version": "1.0.0",
            "description": "Elixir language bundle",
            "type": "bundle",
            "fresh": {
                "languages": [
                    {
                        "id": "elixir",
                        "grammar": {
                            "file": "grammars/Elixir.sublime-syntax",
                            "extensions": ["ex", "exs"]
                        },
                        "language": {
                            "commentPrefix": "#",
                            "tabSize": 2
                        },
                        "lsp": {
                            "command": "elixir-ls",
                            "autoStart": true
                        }
                    },
                    {
                        "id": "heex",
                        "grammar": {
                            "file": "grammars/HEEx.sublime-syntax",
                            "extensions": ["heex"]
                        }
                    }
                ],
                "plugins": [
                    { "entry": "plugins/elixir-plugin.ts" }
                ],
                "themes": [
                    { "file": "themes/elixir-dark.json", "name": "Elixir Dark", "variant": "dark" }
                ]
            }
        }"##;

        let manifest: PackageManifest = serde_json::from_str(json).unwrap();
        assert_eq!(manifest.name, "elixir-bundle");
        assert_eq!(manifest.package_type, Some(PackageType::Bundle));

        let fresh = manifest.fresh.unwrap();
        assert_eq!(fresh.languages.len(), 2);
        assert_eq!(fresh.plugins.len(), 1);
        assert_eq!(fresh.themes.len(), 1);

        let elixir = &fresh.languages[0];
        assert_eq!(elixir.id, "elixir");
        assert_eq!(
            elixir.grammar.as_ref().unwrap().extensions,
            vec!["ex", "exs"]
        );

        let heex = &fresh.languages[1];
        assert_eq!(heex.id, "heex");
        assert!(heex.language.is_none());
        assert!(heex.lsp.is_none());
    }

    #[test]
    fn test_parse_minimal_manifest() {
        // Only required field is `name` — everything else should have defaults
        let json = r#"{ "name": "minimal" }"#;
        let manifest: PackageManifest = serde_json::from_str(json).unwrap();
        assert_eq!(manifest.name, "minimal");
        assert!(manifest.package_type.is_none());
        assert!(manifest.fresh.is_none());
    }

    #[test]
    fn test_parse_manifest_with_unknown_fields() {
        // Forward compatibility: unknown fields should be silently ignored
        let json = r#"{
            "name": "future-pkg",
            "version": "2.0.0",
            "description": "From the future",
            "type": "language",
            "future_field": true,
            "fresh": {
                "grammar": { "file": "grammar.sublime-syntax" },
                "future_nested": { "key": "value" }
            }
        }"#;
        let manifest: PackageManifest = serde_json::from_str(json).unwrap();
        assert_eq!(manifest.name, "future-pkg");
        assert!(manifest.fresh.unwrap().grammar.is_some());
    }

    #[test]
    fn test_scan_empty_directories() {
        let temp_dir = tempfile::tempdir().unwrap();
        let config_dir = temp_dir.path();

        let result = scan_installed_packages(config_dir);
        assert!(result.language_configs.is_empty());
        assert!(result.lsp_configs.is_empty());
        assert!(result.additional_grammars.is_empty());
        assert!(result.plugin_packages.is_empty());
        assert!(result.bundle_theme_dirs.is_empty());
    }

    #[test]
    fn test_scan_language_pack() {
        let temp_dir = tempfile::tempdir().unwrap();
        let config_dir = temp_dir.path();

        // Create a language pack
        let lang_dir = config_dir.join("languages/packages/hare");
        std::fs::create_dir_all(&lang_dir).unwrap();
        std::fs::write(
            lang_dir.join("package.json"),
            r#"{
                "name": "hare",
                "version": "1.0.0",
                "description": "Hare language",
                "type": "language",
                "fresh": {
                    "grammar": {
                        "file": "grammars/Hare.sublime-syntax",
                        "extensions": ["ha"]
                    },
                    "language": {
                        "commentPrefix": "//",
                        "useTabs": true
                    },
                    "lsp": {
                        "command": "hare-lsp",
                        "args": ["--stdio"]
                    }
                }
            }"#,
        )
        .unwrap();

        let result = scan_installed_packages(config_dir);

        // Language config should be extracted
        assert_eq!(result.language_configs.len(), 1);
        assert_eq!(result.language_configs[0].0, "hare");
        assert_eq!(
            result.language_configs[0].1.comment_prefix,
            Some("//".to_string())
        );
        assert_eq!(result.language_configs[0].1.use_tabs, Some(true));

        // LSP config should be extracted
        assert_eq!(result.lsp_configs.len(), 1);
        assert_eq!(result.lsp_configs[0].0, "hare");
        assert_eq!(result.lsp_configs[0].1.command, "hare-lsp");

        // Grammar NOT in additional_grammars (handled by grammar loader)
        assert!(result.additional_grammars.is_empty());
    }

    /// A plugin package's plugin is the entry its manifest names (`.js`
    /// when the `.ts` named is absent), not every script in its folder; a
    /// folder without a manifest is loose plugins; the registry index is
    /// not a package.
    #[test]
    fn test_scan_plugin_packages() {
        let temp_dir = tempfile::tempdir().unwrap();
        let packages = temp_dir.path().join("plugins/packages");

        let named = packages.join("named");
        std::fs::create_dir_all(&named).unwrap();
        std::fs::write(
            named.join("package.json"),
            r#"{"name": "named", "type": "plugin", "fresh": {"entry": "src/main.ts"}}"#,
        )
        .unwrap();
        std::fs::create_dir_all(named.join("src")).unwrap();
        std::fs::write(named.join("src/main.ts"), "").unwrap();
        std::fs::write(named.join("build.js"), "").unwrap();

        let compiled = packages.join("compiled");
        std::fs::create_dir_all(&compiled).unwrap();
        std::fs::write(
            compiled.join("package.json"),
            r#"{"name": "compiled", "type": "plugin"}"#,
        )
        .unwrap();
        std::fs::write(compiled.join("compiled.js"), "").unwrap();

        let loose = packages.join("loose");
        std::fs::create_dir_all(&loose).unwrap();
        std::fs::write(loose.join("loose.ts"), "").unwrap();

        std::fs::create_dir_all(packages.join(".index")).unwrap();

        let result = scan_installed_packages(temp_dir.path());
        assert_eq!(
            result.plugin_packages,
            vec![
                PluginSource::Package {
                    dir: compiled.clone(),
                    entries: vec![compiled.join("compiled.js")],
                },
                PluginSource::Folder(loose.clone()),
                PluginSource::Package {
                    dir: named.clone(),
                    entries: vec![named.join("src/main.ts")],
                },
            ]
        );
    }

    #[test]
    fn test_scan_bundle() {
        let temp_dir = tempfile::tempdir().unwrap();
        let config_dir = temp_dir.path();

        // Create a bundle
        let bundle_dir = config_dir.join("bundles/packages/elixir-bundle");
        let grammars_dir = bundle_dir.join("grammars");
        let plugins_dir = bundle_dir.join("plugins");
        std::fs::create_dir_all(&grammars_dir).unwrap();
        std::fs::create_dir_all(&plugins_dir).unwrap();

        // Create a dummy grammar file
        std::fs::write(
            grammars_dir.join("Elixir.sublime-syntax"),
            "# dummy grammar",
        )
        .unwrap();

        // Create a dummy plugin entry, and a script beside it that is not
        // one (a helper the plugin runs)
        std::fs::write(plugins_dir.join("elixir-plugin.ts"), "// dummy plugin").unwrap();
        std::fs::write(plugins_dir.join("helper.js"), "// run by node").unwrap();

        std::fs::write(
            bundle_dir.join("package.json"),
            r##"{
                "name": "elixir-bundle",
                "version": "1.0.0",
                "description": "Elixir bundle",
                "type": "bundle",
                "fresh": {
                    "languages": [
                        {
                            "id": "elixir",
                            "grammar": {
                                "file": "grammars/Elixir.sublime-syntax",
                                "extensions": ["ex", "exs"]
                            },
                            "language": {
                                "commentPrefix": "#",
                                "tabSize": 2
                            },
                            "lsp": {
                                "command": "elixir-ls",
                                "autoStart": true
                            }
                        }
                    ],
                    "plugins": [
                        { "entry": "plugins/elixir-plugin.ts" }
                    ],
                    "themes": [
                        { "file": "themes/dark.json", "name": "Elixir Dark", "variant": "dark" }
                    ]
                }
            }"##,
        )
        .unwrap();

        let result = scan_installed_packages(config_dir);

        // Bundle grammars should be in additional_grammars
        assert_eq!(result.additional_grammars.len(), 1);
        assert_eq!(result.additional_grammars[0].language, "elixir");
        assert_eq!(result.additional_grammars[0].extensions, vec!["ex", "exs"]);

        // Language config
        assert_eq!(result.language_configs.len(), 1);
        assert_eq!(result.language_configs[0].0, "elixir");

        // LSP config
        assert_eq!(result.lsp_configs.len(), 1);
        assert_eq!(result.lsp_configs[0].1.command, "elixir-ls");

        // Bundle plugins: the listed entry alone, with the bundle's folder
        assert_eq!(
            result.plugin_packages,
            vec![PluginSource::Package {
                dir: bundle_dir.clone(),
                entries: vec![plugins_dir.join("elixir-plugin.ts")],
            }]
        );

        // Bundle theme directory
        assert_eq!(result.bundle_theme_dirs.len(), 1);
        assert_eq!(result.bundle_theme_dirs[0], bundle_dir);
    }

    #[test]
    fn test_scan_skips_malformed_manifest() {
        let temp_dir = tempfile::tempdir().unwrap();
        let config_dir = temp_dir.path();

        // Create a language pack with bad JSON
        let lang_dir = config_dir.join("languages/packages/broken");
        std::fs::create_dir_all(&lang_dir).unwrap();
        std::fs::write(lang_dir.join("package.json"), "{ invalid json }").unwrap();

        // Should not panic
        let result = scan_installed_packages(config_dir);
        assert!(result.language_configs.is_empty());
    }

    #[test]
    fn test_formatter_conversion() {
        let lang = LanguageManifestConfig {
            formatter: Some(FormatterManifestConfig {
                command: "prettier".to_string(),
                args: vec!["--stdin-filepath".to_string(), "$FILE".to_string()],
            }),
            ..Default::default()
        };

        let config = lang.to_language_config("x");
        let fmt = config.formatter.unwrap();
        assert_eq!(fmt.command, "prettier");
        assert_eq!(fmt.args, vec!["--stdin-filepath", "$FILE"]);
        assert!(fmt.stdin);
        assert_eq!(fmt.timeout_ms, 10000);
    }

    /// A pack ships edit rules with no code: they become the language's
    /// `edit_rules`, and one that doesn't compile is dropped on its own.
    #[test]
    fn test_edit_rules_conversion() {
        let lang: LanguageManifestConfig = serde_json::from_value(serde_json::json!({
            "editRules": [
                { "on": "newline", "before": "(", "insert": "" },
                { "on": "newline", "before": "^(\\s*;+ ?)\\S", "insert": "\n$1" }
            ]
        }))
        .unwrap();
        let config = lang.to_language_config("lisp");
        assert_eq!(config.edit_rules.len(), 1, "the bad rule is dropped");
        assert_eq!(
            config.edit_rules[0].rule().before.as_deref(),
            Some("^(\\s*;+ ?)\\S")
        );
    }

    /// A manifest's `language` section and a plugin's `registerLanguageConfig`
    /// with the same fields make the same `LanguageConfig`: the manifest
    /// maps onto the plugin's form field for field, and both convert through
    /// `LanguageConfig::from_pack`.
    #[test]
    fn test_manifest_converts_like_a_registered_language_config() {
        let json = serde_json::json!({
            "commentPrefix": "#",
            "blockCommentStart": "/*",
            "blockCommentEnd": "*/",
            "tabSize": 3,
            "useTabs": true,
            "autoIndent": false,
            "showWhitespaceTabs": false,
            "formatter": { "command": "fmt", "args": ["-"] },
            "editRules": [{ "on": "newline", "before": "^#", "insert": "\n# " }]
        });
        let manifest: LanguageManifestConfig = serde_json::from_value(json.clone()).unwrap();
        let pack: fresh_core::api::LanguagePackConfig = serde_json::from_value(json).unwrap();
        assert_eq!(
            serde_json::to_value(manifest.to_pack_config()).unwrap(),
            serde_json::to_value(&pack).unwrap()
        );
        let from_manifest = manifest.to_language_config("x");
        assert_eq!(
            serde_json::to_value(&from_manifest).unwrap(),
            serde_json::to_value(LanguageConfig::from_pack("x", pack)).unwrap()
        );
        assert_eq!(from_manifest.tab_size, Some(3));
        assert_eq!(from_manifest.edit_rules.len(), 1);
    }

    #[test]
    fn test_process_limits_conversion() {
        let lsp = LspManifestConfig {
            command: "test-lsp".to_string(),
            args: vec![],
            auto_start: None,
            initialization_options: None,
            process_limits: Some(ProcessLimitsManifestConfig {
                max_memory_percent: Some(30),
                max_cpu_percent: Some(50),
                enabled: Some(true),
            }),
        };

        let config = lsp.to_lsp_config();
        assert_eq!(config.process_limits.max_memory_percent, Some(30));
        assert_eq!(config.process_limits.max_cpu_percent, Some(50));
        assert!(config.process_limits.enabled);
    }
}
