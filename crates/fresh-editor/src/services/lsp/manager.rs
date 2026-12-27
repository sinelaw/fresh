//! LSP Manager - manages multiple language servers using async I/O
//!
//! This module provides a manager for multiple LSP servers that:
//! - Spawns one server per language
//! - Uses async LspHandle for non-blocking I/O
//! - Routes requests to appropriate servers
//! - Configured via config.json

use crate::services::async_bridge::AsyncBridge;
use crate::services::lsp::async_handler::{LspHandle, ServerRequestHook};
use crate::types::{FeatureFilter, LspFeature, LspServerConfig};
use fresh_editor_core::model::host_path::{AsHostPath, PathStyle};
use lsp_types::{SemanticTokensLegend, Uri};
use std::collections::HashMap;
use std::collections::HashSet;
use std::path::Path;
use std::time::{Duration, Instant};

/// Consume and discard a `Result` from a fire-and-forget operation.
///
/// Use for best-effort cleanup where failure is expected and non-actionable,
/// e.g. shutting down an LSP server that may have already exited.
fn fire_and_forget<E: std::fmt::Debug>(result: Result<(), E>) {
    if let Err(e) = result {
        tracing::trace!(error = ?e, "fire-and-forget operation failed");
    }
}

/// The label a universal server's status, logs and progress are reported
/// under: it serves every language, so it has no language of its own to be
/// named by (see [`LanguageScope::label`]).
pub const UNIVERSAL_LABEL: &str = "universal";

/// Which languages an LSP server handles.
#[derive(Debug, Clone)]
pub enum LanguageScope {
    /// Serves documents of every language: a server configured under
    /// `universal_lsp`. It has no language of its own, so it is not any
    /// language's server and an operation on one language leaves it alone
    /// (see [`ServerHandle::is_server_for`]), and it is reported under
    /// [`UNIVERSAL_LABEL`] rather than under a language.
    Universal,
    /// Serves documents of this one language, the key it is configured
    /// under in `config.lsp`.
    Language(String),
}

impl LanguageScope {
    /// Whether this scope accepts documents of the given language.
    ///
    /// True for a universal server, which is the right answer for routing a
    /// document to it and the wrong one for asking whether it is one of a
    /// language's own servers (#3970).
    pub fn accepts(&self, language: &str) -> bool {
        match self {
            Self::Universal => true,
            Self::Language(l) => l == language,
        }
    }

    /// Whether this scope accepts documents of every language.
    pub fn is_universal(&self) -> bool {
        matches!(self, Self::Universal)
    }

    /// The language this serves, or `None` for a universal server.
    pub fn language(&self) -> Option<&str> {
        match self {
            Self::Universal => None,
            Self::Language(l) => Some(l),
        }
    }

    /// A display label for logging and status messages.
    pub fn label(&self) -> &str {
        self.language().unwrap_or(UNIVERSAL_LABEL)
    }
}

/// Which server: the language it runs for ([`LanguageScope::label`]) and its
/// display name. The name alone may be several servers'.
pub type ServerKey = (String, String);

/// Result of attempting to spawn an LSP server
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LspSpawnResult {
    /// Server was spawned or already running
    Spawned,
    /// Server is not configured for auto-start
    /// The server can still be started manually via command palette
    NotAutoStart,
    /// No LSP server is configured for this language
    NotConfigured,
    /// Every configured server for this language has `enabled: false`.
    /// This is a deliberate user opt-out, not a failure — callers
    /// should stay silent (or log at debug level) rather than warning.
    Disabled,
    /// Server spawn failed (missing runtime, cooldown, or spawn error).
    Failed,
}

/// Constants for restart behavior
const MAX_RESTARTS_IN_WINDOW: usize = 5;
const RESTART_WINDOW_SECS: u64 = 180; // 3 minutes
const RESTART_BACKOFF_BASE_MS: u64 = 1000; // 1s, 2s, 4s, 8s...

/// Outcome of consulting the spawn gate for a language.
///
/// The gate is the single throttle point for process spawns — every
/// path that ultimately forks an LSP child (user activity via
/// `try_spawn` → `force_spawn`, scheduled restarts via
/// `process_pending_restarts`, crash recovery, manual restarts) goes
/// through it. Previously, only `handle_server_crash` tracked restart
/// attempts, which meant a fast-crashing server respawned on every
/// edit via `force_spawn` and flooded the log (see #1612).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SpawnDecision {
    /// A handle already exists — return the existing one, don't spawn.
    Existing,
    /// Spawn is permitted; the attempt has been recorded.
    Allow,
    /// A restart is already scheduled via exponential backoff — do
    /// not double-spawn. The scheduled restart will fire later.
    PendingBackoff,
    /// The language hit the crash cap and is in cooldown until the
    /// user manually re-enables it.
    CooledDown,
}

/// Convert a directory path to an LSP `file://` URI.
///
/// This routes through the shared, platform-aware converter in
/// `fresh_core::file_uri`, the same one that builds the per-document
/// `didOpen` URIs, so the workspace `root_uri` is encoded the same way.
/// The old hand-rolled encoder here only handled `RootDir` and `Normal`
/// components and dropped `Component::Prefix`, so it stripped the Windows
/// drive letter (producing `file:///Users/...` instead of
/// `file:///C:/Users/...`) and broke root-dependent LSP operations with
/// "os error 3" (issue #3067).
pub fn path_to_uri(style: PathStyle, path: &Path) -> Option<Uri> {
    // The shared converter returns `None` for a path with no root, so keep the
    // long-standing behavior of resolving those against the working directory
    // before encoding. Rooted-ness is asked of the path itself, not of
    // `Path::is_absolute`: on Windows that wants a drive letter, so a remote
    // host's `/home/user/proj` took the `current_dir` branch and came back as
    // `C:/home/user/proj` — a root the host does not have.
    if path.as_host().under(style).is_absolute() {
        return fresh_core::file_uri::path_to_lsp_uri(path);
    }
    let abs = std::env::current_dir().ok()?.join(path);
    fresh_core::file_uri::path_to_lsp_uri(&abs)
}

/// Detect workspace root by walking upward from a file looking for marker files/directories.
///
/// Returns the first directory containing any of the markers, or the file's parent
/// directory if no marker is found.
///
/// The markers are looked for through `fs`, the filesystem the file is on.
/// `Path::exists` would ask the *client's* filesystem, which for a remote
/// workspace answers no to everything, so the root silently collapsed to the
/// file's own directory and the language server was handed the wrong project.
pub fn detect_workspace_root(
    fs: &dyn crate::model::filesystem::FileSystem,
    file_path: &Path,
    root_markers: &[String],
) -> std::path::PathBuf {
    // The whole climb splits under the path's own rules; using
    // `Path::parent` for the first step and `HostPath::parent` for the rest
    // would mix the client's rules into a host path.
    let file_dir = fs
        .at(file_path.as_host())
        .parent()
        .unwrap_or(file_path.as_host())
        .to_host_path_buf();

    if root_markers.is_empty() {
        return file_dir.into_path_buf();
    }

    let mut dir = Some(file_dir.as_host_path());
    while let Some(d) = dir {
        for marker in root_markers {
            if fs.exists(
                fs.at(d)
                    .join_name(std::ffi::OsStr::new(marker))
                    .as_host_path(),
            ) {
                return d.as_path().to_path_buf();
            }
        }
        dir = fs.at(d).parent();
    }

    file_dir.into_path_buf()
}

/// Summary of capabilities reported by an LSP server during initialization.
///
/// This is extracted from `ServerCapabilities` in the `initialize` response
/// and stored per-server so that requests are only sent to servers that
/// actually support them. Follows the LSP 3.17 specification.
///
#[derive(Debug, Clone, Default)]
pub struct ServerCapabilitySummary {
    /// Whether capabilities have been received from the server.
    /// When false, `has_capability()` defers to the handle's readiness state.
    pub initialized: bool,
    pub hover: bool,
    pub completion: bool,
    pub completion_resolve: bool,
    pub completion_trigger_characters: Vec<String>,
    pub definition: bool,
    pub implementation: bool,
    pub references: bool,
    pub document_formatting: bool,
    pub document_range_formatting: bool,
    pub rename: bool,
    /// `renameProvider.prepareProvider`: the server answers
    /// `textDocument/prepareRename`. A bare `renameProvider: true` (e.g.
    /// pylsp) supports rename but not prepareRename.
    pub rename_prepare: bool,
    pub signature_help: bool,
    pub inlay_hints: bool,
    pub folding_ranges: bool,
    pub semantic_tokens_full: bool,
    pub semantic_tokens_full_delta: bool,
    pub semantic_tokens_range: bool,
    pub semantic_tokens_legend: Option<SemanticTokensLegend>,
    pub document_highlight: bool,
    pub code_action: bool,
    pub code_action_resolve: bool,
    pub document_symbols: bool,
    pub workspace_symbols: bool,
    pub diagnostics: bool,
    /// How the server asked to be told about edits (`textDocumentSync`):
    /// range edits, the whole document, or nothing (#3436).
    pub text_document_sync: crate::services::lsp::sync_policy::ServerSync,
    /// The `capabilities` of the server's `initialize` answer as it sent
    /// them (null before it answered), for a host that reads more of them
    /// than the flags above: the workspace server's adapter
    /// (`workspace_server::host::lsp`) reads what a server offers from it.
    pub raw: serde_json::Value,
}

impl ServerCapabilitySummary {
    /// Apply a single dynamic capability registration
    /// (`client/registerCapability`) or unregistration
    /// (`client/unregisterCapability`) by toggling the matching capability
    /// flag. `register == false` clears the flag (and any derived state such
    /// as completion trigger characters or the semantic-tokens legend).
    ///
    /// Many servers advertise little or nothing in their `initialize` result
    /// and register providers dynamically afterwards; without this the feature
    /// stays gated off (`has_capability` → false) for the whole session.
    ///
    /// Returns `true` if `method` is one we recognize and gate a feature on,
    /// so the caller knows whether to re-issue requests for already-open
    /// buffers. Unknown methods (e.g. `workspace/didChangeWatchedFiles`, which
    /// is handled separately) return `false`.
    pub fn apply_dynamic_registration(
        &mut self,
        method: &str,
        register_options: Option<&serde_json::Value>,
        register: bool,
    ) -> bool {
        use lsp_types::SemanticTokensFullOptions;

        match method {
            "textDocument/hover" => self.hover = register,
            "textDocument/completion" => {
                self.completion = register;
                if register {
                    if let Some(opts) = register_options {
                        if let Some(chars) =
                            opts.get("triggerCharacters").and_then(|v| v.as_array())
                        {
                            self.completion_trigger_characters = chars
                                .iter()
                                .filter_map(|v| v.as_str().map(str::to_string))
                                .collect();
                        }
                        if let Some(resolve) = opts
                            .get("resolveProvider")
                            .and_then(serde_json::Value::as_bool)
                        {
                            self.completion_resolve = resolve;
                        }
                    }
                } else {
                    self.completion_trigger_characters.clear();
                    self.completion_resolve = false;
                }
            }
            "textDocument/definition" => self.definition = register,
            "textDocument/implementation" => self.implementation = register,
            "textDocument/references" => self.references = register,
            "textDocument/formatting" => self.document_formatting = register,
            "textDocument/rangeFormatting" => self.document_range_formatting = register,
            "textDocument/rename" => {
                self.rename = register;
                self.rename_prepare = register
                    && register_options
                        .and_then(|opts| opts.get("prepareProvider"))
                        .and_then(serde_json::Value::as_bool)
                        .unwrap_or(false);
            }
            "textDocument/signatureHelp" => self.signature_help = register,
            "textDocument/inlayHint" => self.inlay_hints = register,
            "textDocument/foldingRange" => self.folding_ranges = register,
            "textDocument/documentHighlight" => self.document_highlight = register,
            "textDocument/codeAction" => {
                self.code_action = register;
                if register {
                    if let Some(resolve) = register_options
                        .and_then(|opts| opts.get("resolveProvider"))
                        .and_then(serde_json::Value::as_bool)
                    {
                        self.code_action_resolve = resolve;
                    }
                } else {
                    self.code_action_resolve = false;
                }
            }
            "textDocument/documentSymbol" => self.document_symbols = register,
            "workspace/symbol" => self.workspace_symbols = register,
            "textDocument/diagnostic" => self.diagnostics = register,
            "textDocument/didChange" => {
                use crate::services::lsp::sync_policy::ServerSync;
                // Unregistering leaves the server without a didChange
                // registration at all; registering without a kind keeps
                // what it declared statically.
                self.text_document_sync = if register {
                    ServerSync::from_registration(register_options)
                        .unwrap_or(self.text_document_sync)
                } else {
                    ServerSync::None
                };
                // Not a feature gate: nothing to re-request.
                return false;
            }
            "textDocument/semanticTokens" => {
                if register {
                    // Registration options carry the legend and full/range
                    // flags. They are `SemanticTokensRegistrationOptions`, but
                    // its extra fields (documentSelector, id) are ignored by
                    // serde, so parsing the embedded `SemanticTokensOptions`
                    // succeeds.
                    match register_options.and_then(|opts| {
                        serde_json::from_value::<lsp_types::SemanticTokensOptions>(opts.clone())
                            .ok()
                    }) {
                        Some(opts) => {
                            self.semantic_tokens_legend = Some(opts.legend);
                            match opts.full {
                                Some(SemanticTokensFullOptions::Bool(v)) => {
                                    self.semantic_tokens_full = v;
                                    self.semantic_tokens_full_delta = false;
                                }
                                Some(SemanticTokensFullOptions::Delta { delta }) => {
                                    self.semantic_tokens_full = true;
                                    self.semantic_tokens_full_delta = delta.unwrap_or(false);
                                }
                                None => {
                                    self.semantic_tokens_full = false;
                                    self.semantic_tokens_full_delta = false;
                                }
                            }
                            self.semantic_tokens_range = opts.range.unwrap_or(false);
                        }
                        // No parseable options: assume full support so the
                        // feature isn't silently dropped, but a legend is
                        // required to decode tokens, so leave it as-is.
                        None => self.semantic_tokens_full = true,
                    }
                } else {
                    self.semantic_tokens_full = false;
                    self.semantic_tokens_full_delta = false;
                    self.semantic_tokens_range = false;
                    self.semantic_tokens_legend = None;
                }
            }
            _ => return false,
        }
        true
    }
}

/// The language servers of a workspace server, for a manager attached to it
/// ([`LspManager::attach`]): one set per workspace, the editor's and the
/// server's other clients' alike.
pub trait SharedServers: Send + Sync {
    /// The servers of `language`, started there if they are not running yet
    /// (by its configuration; `manual`: as the user started them, whatever
    /// their auto-start).
    fn servers_for(
        &self,
        language: &str,
        file_path: Option<&Path>,
        manual: bool,
    ) -> Vec<ServerHandle>;
    /// Start `language`'s servers again (for the file at `file_path`, whose
    /// workspace root they are started in).
    fn restart(&self, language: &str, file_path: Option<&Path>);
    /// Stop `language`'s servers.
    fn shutdown(&self, language: &str);
    /// `language`'s servers are configured as `configs` from now on.
    fn configure(&self, language: &str, configs: Vec<LspServerConfig>);
    /// `language`'s server `server_name` crashed: handled there as this
    /// manager would (restarted with backoff, or given up on); what to
    /// tell the user.
    fn crashed(&self, language: &str, server_name: &str) -> String;
    /// The restarts due there, started: as [`LspManager::process_pending_restarts`].
    fn process_pending_restarts(&self) -> Vec<(String, bool, String)>;
}

/// A named LSP handle with feature filter metadata and per-server capabilities.
/// Wraps an LspHandle with the server's display name, feature routing filter,
/// and the capabilities reported by this specific server during initialization.
#[derive(Clone)]
pub struct ServerHandle {
    /// Display name for this server (e.g., "rust-analyzer", "eslint")
    pub name: String,
    /// The underlying LSP handle
    pub handle: LspHandle,
    /// Feature filter controlling which LSP features this server handles
    pub feature_filter: FeatureFilter,
    /// Capabilities reported by this server during initialization.
    pub capabilities: ServerCapabilitySummary,
    /// Whether this is the workspace server's server rather than this
    /// manager's own: it was taken from the workspace's set
    /// ([`SharedServers::servers_for`]). See
    /// [`ServerHandle::told_from_here`], which is the one question this
    /// answers.
    pub workspace_owned: bool,
}

impl ServerHandle {
    /// Which server this is, as what it reports is kept under.
    pub fn key(&self) -> ServerKey {
        (self.handle.scope().label().to_string(), self.name.clone())
    }

    /// Whether this handle is one of `language`'s own servers.
    ///
    /// A universal server serves every language and is nobody's per-language
    /// server, so an operation on one language — stop it, restart it, it
    /// crashed — has to leave it alone. [`LanguageScope::accepts`] says yes
    /// for a universal server, which is the right answer for routing a
    /// document to it and the wrong one for taking a language's servers
    /// away (#3970).
    pub(crate) fn is_server_for(&self, language: &str) -> bool {
        self.handle.scope().language() == Some(language)
    }

    /// Whether this editor is the one to send this server a document's
    /// notifications (`didOpen`, `didChange`, `didSave`, `didClose`).
    ///
    /// `workspace_synced` is whether a workspace server keeps the document
    /// in step — [`Window::lsp_synced_by_server`]. Its own servers are told
    /// by it, and telling them from here as well sends every edit twice; the
    /// servers started here rather than taken from its set — the universal
    /// ones, which that set has none of — are this editor's to tell, and
    /// leaving them out leaves them holding the text they were opened with.
    /// Both halves are silent, so the question is asked here once (#3970).
    pub fn told_from_here(&self, workspace_synced: bool) -> bool {
        !(workspace_synced && self.workspace_owned)
    }

    /// What this server asked to be sent for an edit.
    ///
    /// The summary this manager keeps wins once it has been filed, because a
    /// `textDocument/didChange` the server registers dynamically lands only
    /// there. Until then the answer the client holds is what says it, rather
    /// than the kind assumed for a server that has not answered — a
    /// full-sync server sent range edits cannot read them, and is left
    /// holding the text it was opened with (#3970).
    pub fn sync_kind(&self) -> crate::services::lsp::sync_policy::ServerSync {
        if self.capabilities.initialized {
            self.capabilities.text_document_sync
        } else {
            self.handle.declared_sync().unwrap_or_default()
        }
    }

    /// What this server is to be sent for an edit of the document at `path`
    /// (the path it is named by on the way to the server).
    ///
    /// The decision itself is
    /// [`sync_policy::decide_change_to_send`](crate::services::lsp::sync_policy::decide_change_to_send);
    /// this is the one place its inputs are read off a handle, so that a
    /// document shared through a workspace server and one the editor holds
    /// alone are kept in step by the same rules (#3970).
    ///
    /// `text_available`: the document's whole text is in hand to be sent.
    /// `resync_only`: this pass exists only to repair servers whose copy has
    /// diverged, so one that is in step has nothing to receive.
    pub(crate) fn change_to_send(
        &self,
        path: &Path,
        text_available: bool,
        resync_only: bool,
    ) -> crate::services::lsp::sync_policy::ChangeToSend {
        crate::services::lsp::sync_policy::decide_change_to_send(
            crate::services::lsp::sync_policy::SyncState {
                server_sync: self.sync_kind(),
                desynced: self.handle.needs_full_resync(path),
                has_capacity: self.handle.has_command_capacity(),
                text_available,
                resync_only,
            },
        )
    }

    /// Check if this server has the actual capability for a feature.
    ///
    /// Checks the server's reported capabilities (from the `initialize` response).
    /// Before initialization completes (capabilities not yet received), returns
    /// `false` — the main loop must not route feature requests to servers whose
    /// capabilities are unknown. Callers handle `None` from `handle_for_feature_mut`
    /// by relying on existing retry mechanisms (render-cycle polling, timer retries,
    /// or explicit re-requests from the `LspInitialized` handler).
    pub fn has_capability(&self, feature: LspFeature) -> bool {
        if !self.capabilities.initialized {
            return false;
        }
        match feature {
            LspFeature::Hover => self.capabilities.hover,
            LspFeature::Completion => self.capabilities.completion,
            LspFeature::Definition => self.capabilities.definition,
            LspFeature::Implementation => self.capabilities.implementation,
            LspFeature::References => self.capabilities.references,
            LspFeature::Format => {
                self.capabilities.document_formatting || self.capabilities.document_range_formatting
            }
            LspFeature::Rename => self.capabilities.rename,
            LspFeature::SignatureHelp => self.capabilities.signature_help,
            LspFeature::InlayHints => self.capabilities.inlay_hints,
            LspFeature::FoldingRange => self.capabilities.folding_ranges,
            LspFeature::SemanticTokens => {
                self.capabilities.semantic_tokens_full || self.capabilities.semantic_tokens_range
            }
            LspFeature::DocumentHighlight => self.capabilities.document_highlight,
            LspFeature::CodeAction => self.capabilities.code_action,
            LspFeature::DocumentSymbols => self.capabilities.document_symbols,
            LspFeature::WorkspaceSymbols => self.capabilities.workspace_symbols,
            LspFeature::Diagnostics => self.capabilities.diagnostics,
        }
    }
}

/// Manager for multiple language servers (async version)
pub struct LspManager {
    /// Window that owns this manager. Set at construction time (one
    /// `LspManager` per `Window`). Threaded into every async response
    /// the manager's tasks emit so the editor's dispatcher can route
    /// LSP responses back to the right window's pending-request maps
    /// without a global registry.
    window_id: fresh_core::WindowId,

    /// All running LSP server handles. Each handle's `LanguageScope` determines
    /// which languages it serves. Universal servers have `LanguageScope::Universal`.
    handles: Vec<ServerHandle>,

    /// Configuration for each language (supports multiple servers per language)
    config: HashMap<String, Vec<LspServerConfig>>,

    /// Universal (global) LSP server configs — spawned once per project.
    universal_configs: Vec<LspServerConfig>,

    /// Default root URI for workspace (used if no per-language root is set)
    root_uri: Option<Uri>,

    /// Per-language root URIs (allows plugins to specify project roots)
    per_language_root_uris: HashMap<String, Uri>,

    /// Tokio runtime reference
    runtime: Option<crate::services::runtime::LiveRuntime>,

    /// Async bridge for communication
    async_bridge: Option<AsyncBridge>,

    /// Long-running stdio spawner from the active authority. Used by
    /// `force_spawn` and friends to route LSP child processes through
    /// the right backend (local Command, `docker exec -i`, SSH). Set
    /// by `set_long_running_spawner` as the window is made
    /// before any LSP spawn can happen.
    long_running_spawner: Option<std::sync::Arc<dyn crate::services::remote::LongRunningSpawner>>,
    /// The active authority's filesystem; see [`Self::set_filesystem`].
    filesystem: Option<std::sync::Arc<dyn crate::model::filesystem::FileSystem>>,

    /// Active authority's Workspace Trust handle. LSP servers load and execute
    /// project-controlled code at startup (analyzers/source-generators for C#,
    /// `build.rs`/proc-macros for Rust, `compile_commands` for clangd, …), so
    /// auto-start is gated on this: an untrusted workspace doesn't auto-start
    /// servers. `None` (tests / not yet wired) means "allow".
    workspace_trust: Option<std::sync::Arc<crate::services::workspace_trust::WorkspaceTrust>>,

    /// Programs of servers held back for want of trust that aren't installed:
    /// not asked about, nor looked for again.
    not_installed: HashSet<String>,

    /// Active authority's host↔remote workspace mapping. When set
    /// (devcontainer attach), [`Self::resolve_root_uri`] applies it to
    /// the marker-walked workspace root so an in-container LSP sees
    /// `file:///workspaces/proj` rather than the on-host temp path.
    path_translation: Option<crate::services::authority::PathTranslation>,

    /// Restart attempt timestamps per language (for tracking restart frequency)
    restart_attempts: HashMap<String, Vec<Instant>>,

    /// Languages currently in restart cooldown (gave up after too many restarts)
    restart_cooldown: HashSet<String>,

    /// Scheduled restart times (language -> when to restart)
    pending_restarts: HashMap<String, Instant>,

    /// Languages that have been manually started by the user
    /// If a language is in this set, it will spawn even if auto_start=false in config
    allowed_languages: HashSet<String>,

    /// Languages that have been explicitly disabled/stopped by the user
    /// These will not auto-restart until user manually restarts them
    disabled_languages: HashSet<String>,

    /// Master switch mirroring the top-level `lsp_enabled` config field.
    /// When false, `try_spawn` refuses to auto-start any server (per-language
    /// and universal alike). Manual starts (`allow_language` + `force_spawn`)
    /// still work — an explicit user action overrides the global opt-out,
    /// matching how manual start already overrides per-server `enabled=false`.
    globally_enabled: bool,

    /// What the servers spawned from now on consult first for each request
    /// they make of the client; see [`Self::set_server_request_hook`].
    server_request_hook: Option<ServerRequestHook>,
    /// The workspace server whose language servers this manager uses
    /// instead of starting its own ([`Self::attach`]).
    shared: Option<std::sync::Arc<dyn SharedServers>>,
}

impl LspManager {
    /// Window that owns this manager.
    pub fn window_id(&self) -> &fresh_core::WindowId {
        &self.window_id
    }

    /// Create a new LSP manager owned by the given window.
    pub fn new(window_id: fresh_core::WindowId, root_uri: Option<Uri>) -> Self {
        Self {
            window_id,
            handles: Vec::new(),
            config: HashMap::new(),
            universal_configs: Vec::new(),
            root_uri,
            per_language_root_uris: HashMap::new(),
            runtime: None,
            async_bridge: None,
            long_running_spawner: None,
            filesystem: None,
            workspace_trust: None,
            not_installed: HashSet::new(),
            path_translation: None,
            restart_attempts: HashMap::new(),
            restart_cooldown: HashSet::new(),
            pending_restarts: HashMap::new(),
            allowed_languages: HashSet::new(),
            disabled_languages: HashSet::new(),
            globally_enabled: true,
            server_request_hook: None,
            shared: None,
        }
    }

    /// Mirror the top-level `lsp_enabled` config field. When false, no
    /// server auto-starts for any language (see `try_spawn`).
    pub fn set_globally_enabled(&mut self, enabled: bool) {
        self.globally_enabled = enabled;
    }

    /// Let `hook` see the requests servers spawned from now on make of the
    /// client, ahead of the client's own handling, and answer those it
    /// takes (see [`ServerRequestHook`]). The editor sets none; the
    /// workspace server, which hosts this client for its documents, answers
    /// the edits a server asks it to apply.
    pub fn set_server_request_hook(&mut self, hook: ServerRequestHook) {
        self.server_request_hook = Some(hook);
    }

    /// Wire the long-running spawner from the active `Authority`.
    ///
    /// Called as the window is made, and when its programs run elsewhere, so
    /// every LSP server spawned after this point runs under the right backend
    /// — local host, `docker exec -i` for containers, or SSH-tunneled.
    pub fn set_long_running_spawner(
        &mut self,
        spawner: std::sync::Arc<dyn crate::services::remote::LongRunningSpawner>,
    ) {
        self.long_running_spawner = Some(spawner);
    }

    /// Install the active authority's Workspace Trust handle. Called from
    /// `build_window_lsp` alongside the spawner setter so trust gating is in
    /// place before any LSP auto-start.
    pub fn set_workspace_trust(
        &mut self,
        trust: std::sync::Arc<crate::services::workspace_trust::WorkspaceTrust>,
    ) {
        self.workspace_trust = Some(trust);
    }

    /// The trust that decides whether `language`'s server may start by itself
    /// for `file_path`: that of the project it would load, which is the file's
    /// and not always the workspace's. A server loads and runs project code as
    /// it starts, so only a Trusted project's does. `None`: not gated (tests).
    fn trust_for(
        &mut self,
        language: &str,
        file_path: Option<&Path>,
    ) -> Option<crate::services::workspace_trust::FilesTrust> {
        use crate::services::workspace_trust::TrustLevel;
        let trust = self.workspace_trust.clone()?;
        let fs = self.filesystem();
        // A root a plugin set is loaded whichever file is opened.
        let plugin_root = self.per_language_root_uris.get(language).and_then(|uri| {
            crate::app::types::LspUri::from_wire(uri.clone())
                .to_host_path(self.path_translation.as_ref())
        });
        let file_dir = file_path.and_then(|p| {
            let dir = fs.at(p.as_host()).parent()?;
            Some(dir.as_path().to_path_buf())
        });
        let mut found = trust.own_trust();
        for dir in [file_dir, plugin_root].into_iter().flatten() {
            found = trust.of(&*fs, &dir);
            if found.level != TrustLevel::Trusted {
                break;
            }
        }
        Some(found)
    }

    /// Whether `file_path` is kept from `language`'s servers, one running for
    /// another project included: the user said not to trust its project. In a
    /// project they weren't asked about it is not: following a definition into
    /// a dependency must go on working.
    pub fn refuses(&mut self, language: &str, file_path: Option<&Path>) -> bool {
        use crate::services::workspace_trust::TrustLevel;
        !self.allowed_languages.contains(language)
            && self.trust_for(language, file_path).is_some_and(|t| {
                t.other.is_some() && !t.undecided && t.level != TrustLevel::Trusted
            })
    }

    /// Whether trust lets `language`'s server have the file at `file_path`:
    /// one already `running`, or one to start for it.
    pub fn trusts(&mut self, language: &str, file_path: Option<&Path>, running: bool) -> bool {
        use crate::services::workspace_trust::TrustLevel;
        self.allowed_languages.contains(language)
            || self.trust_for(language, file_path).is_none_or(|t| {
                t.level == TrustLevel::Trusted || (running && t.undecided && t.other.is_some())
            })
    }

    /// Whether trust lets `language`'s servers start by themselves for
    /// `file_path`. One set to that is noted when only the user's decision is
    /// missing, for them to be asked.
    fn may_start(&mut self, language: &str, file_path: Option<&Path>) -> bool {
        use crate::services::workspace_trust::TrustLevel;
        if self.allowed_languages.contains(language) {
            return true;
        }
        let Some(trust) = self.trust_for(language, file_path) else {
            return true;
        };
        if trust.level == TrustLevel::Trusted {
            return true;
        }
        tracing::info!(
            "LSP for '{language}' not auto-started: its project is not trusted \
             (trust it to enable language servers)"
        );
        let server = self
            .config
            .get(language)
            .and_then(|cs| cs.iter().find(|c| c.enabled && c.auto_start));
        let Some(server) = server.filter(|_| trust.undecided) else {
            return false;
        };
        let (name, command) = (server.display_name(), server.command.clone());
        // One that isn't installed is not worth asking about.
        if self.not_installed.contains(&command) {
            return false;
        }
        if !self.command_exists_via_authority(&command) {
            self.not_installed.insert(command);
            return false;
        }
        if let Some(own) = &self.workspace_trust {
            own.request_in(trust.other.as_deref(), &name);
        }
        false
    }

    /// Install the active authority's host↔remote path mapping. The
    /// editor calls this as it makes the window, alongside the
    /// spawner setter so URI translation is in place before any LSP
    /// spawns under the new authority.
    pub fn set_path_translation(
        &mut self,
        translation: Option<crate::services::authority::PathTranslation>,
    ) {
        self.path_translation = translation;
    }

    /// Install the active authority's filesystem, so root detection looks for
    /// marker files where the workspace actually is. Set from
    /// `build_window_lsp` alongside the spawner and the translation.
    pub fn set_filesystem(&mut self, fs: std::sync::Arc<dyn crate::model::filesystem::FileSystem>) {
        self.filesystem = Some(fs);
    }

    /// The authority's filesystem, or the local one before any is wired.
    fn filesystem(&self) -> std::sync::Arc<dyn crate::model::filesystem::FileSystem> {
        self.filesystem
            .clone()
            .unwrap_or_else(|| std::sync::Arc::new(crate::model::filesystem::StdFileSystem))
    }

    /// Blocking variant of the authority-routed command probe used by
    /// the LSP status popup (which runs on the main thread and needs a
    /// synchronous answer). Blocks on the tokio runtime to drive the
    /// async trait method; the local spawner resolves immediately via
    /// `which::which`, the docker spawner runs a short
    /// `docker exec <id> sh -c 'command -v <cmd>'`.
    ///
    /// Falls back to the module-level host probe when the spawner or
    /// runtime hasn't been wired yet (e.g. during early editor boot
    /// before the window is made). The fallback is only
    /// reachable in test harnesses and a vanishingly small window
    /// around startup, so routing through the authority is the
    /// effective behavior in production.
    pub fn command_exists_via_authority(&self, command: &str) -> bool {
        if command.is_empty() {
            return false;
        }
        let (Some(runtime), Some(spawner)) =
            (self.runtime.as_ref(), self.long_running_spawner.as_ref())
        else {
            return crate::services::lsp::command_exists(command);
        };
        runtime.block_on(spawner.command_exists(command))
    }

    /// [`command_exists_via_authority`](Self::command_exists_via_authority)
    /// off the editor loop: `done` gets the answer from the runtime, where
    /// a container's or a remote host's `command -v` takes as long as it
    /// takes. Without a runtime the local `PATH` is read, and `done` runs
    /// at once.
    pub fn probe_command_in_background(
        &self,
        command: String,
        done: impl FnOnce(bool) + Send + 'static,
    ) {
        match (self.runtime.as_ref(), self.long_running_spawner.clone()) {
            (Some(runtime), Some(spawner)) => {
                runtime.spawn(async move { done(spawner.command_exists(&command).await) });
            }
            _ => done(crate::services::lsp::command_exists(&command)),
        }
    }

    /// Allow a language to spawn LSP server (used by manual start command)
    pub fn allow_language(&mut self, language: &str) {
        self.allowed_languages.insert(language.to_string());
        tracing::info!("LSP language '{}' manually enabled", language);
    }

    /// Get the set of manually enabled languages
    pub fn allowed_languages(&self) -> &HashSet<String> {
        &self.allowed_languages
    }

    /// Get the configurations for a specific language (one or more servers).
    pub fn get_configs(&self, language: &str) -> Option<&[LspServerConfig]> {
        self.config.get(language).map(|v| v.as_slice())
    }

    /// Every language with servers configured (enabled or not).
    pub fn configured_languages(&self) -> Vec<String> {
        self.config.keys().cloned().collect()
    }

    /// Get the primary (first) configuration for a specific language.
    pub fn get_config(&self, language: &str) -> Option<&LspServerConfig> {
        self.config.get(language).and_then(|v| v.first())
    }

    /// Store capabilities on the handle that reported them.
    ///
    /// By handle id, not by display name: a server's display name is its
    /// command's basename unless the configuration gives it one, so two
    /// servers started from one command — `codebook-lsp` under two
    /// languages, an `efm-langserver` per language — are both called the
    /// same thing. Resolving by name gave the first of them both summaries
    /// and left the second with none at all, which reads as a server with no
    /// capabilities: it is sent no request it would have answered, and
    /// (until the editor's own record says otherwise) range edits it may not
    /// be able to read (#3970). `server_name` is kept for logging.
    pub fn set_server_capabilities(
        &mut self,
        handle_id: u64,
        server_name: &str,
        mut capabilities: ServerCapabilitySummary,
    ) {
        capabilities.initialized = true;

        match self
            .handles
            .iter_mut()
            .find(|sh| sh.handle.id() == handle_id)
        {
            Some(sh) => sh.capabilities = capabilities,
            // A handle this manager does not hold: a server started for
            // another window, or one taken from a workspace server after it
            // answered. Nothing to record here.
            None => tracing::debug!(
                "LSP capabilities for '{}' (handle {}) arrived for a server this manager does not hold",
                server_name,
                handle_id
            ),
        }
    }

    /// The handle of `language`'s server called `server_name`.
    ///
    /// A server is known by the pair, never by its name alone: one program
    /// may serve several languages under one name (Check Spelling's Harper
    /// is a server of Markdown, of plain text and of Typst), and each is a
    /// process of its own. A universal server answers for every language,
    /// and for the label it is reported under; a language's own server of
    /// the same name comes before it.
    fn position_of(&self, language: &str, server_name: &str) -> Option<usize> {
        let named = |sh: &ServerHandle| sh.name == server_name;
        self.handles
            .iter()
            .position(|sh| named(sh) && sh.is_server_for(language))
            .or_else(|| {
                self.handles
                    .iter()
                    .position(|sh| named(sh) && sh.handle.scope().is_universal())
            })
    }

    /// Apply dynamic capability (un)registrations to the named server's stored
    /// capabilities. Each entry is `(method, register_options)`. Returns `true`
    /// if any recognized feature flag changed, so the caller can re-issue
    /// requests for buffers that opened before the registration arrived.
    ///
    /// Per the LSP spec a server only sends `client/registerCapability` after
    /// it has received our `initialized` notification — i.e. after the
    /// `initialize` result was processed and `set_server_capabilities` ran — so
    /// these merge on top of the static summary rather than racing it.
    pub fn apply_dynamic_capabilities(
        &mut self,
        language: &str,
        server_name: &str,
        register: bool,
        registrations: &[(String, Option<serde_json::Value>)],
    ) -> bool {
        let Some(idx) = self.position_of(language, server_name) else {
            return false;
        };
        let sh = &mut self.handles[idx];
        let mut changed = false;
        for (method, options) in registrations {
            if sh
                .capabilities
                .apply_dynamic_registration(method, options.as_ref(), register)
            {
                changed = true;
            }
        }
        changed
    }

    /// Get the semantic token legend for a language from the first eligible server.
    pub fn semantic_tokens_legend(&self, language: &str) -> Option<&SemanticTokensLegend> {
        self.get_handles(language).into_iter().find_map(|sh| {
            if sh.feature_filter.allows(LspFeature::SemanticTokens)
                && sh.has_capability(LspFeature::SemanticTokens)
            {
                sh.capabilities.semantic_tokens_legend.as_ref()
            } else {
                None
            }
        })
    }

    /// Check if any eligible server for the language supports full semantic tokens.
    pub fn semantic_tokens_full_supported(&self, language: &str) -> bool {
        self.get_handles(language).iter().any(|sh| {
            sh.feature_filter.allows(LspFeature::SemanticTokens)
                && sh.capabilities.semantic_tokens_full
        })
    }

    /// Check if any eligible server for the language supports range semantic tokens.
    pub fn semantic_tokens_range_supported(&self, language: &str) -> bool {
        self.get_handles(language).iter().any(|sh| {
            sh.feature_filter.allows(LspFeature::SemanticTokens)
                && sh.capabilities.semantic_tokens_range
        })
    }

    /// Check if any eligible server for the language supports folding ranges.
    pub fn folding_ranges_supported(&self, language: &str) -> bool {
        self.get_handles(language).iter().any(|sh| {
            sh.feature_filter.allows(LspFeature::FoldingRange) && sh.capabilities.folding_ranges
        })
    }

    /// Check if a character is a completion trigger for any running language server.
    pub fn is_completion_trigger_char(&self, ch: char, language: &str) -> bool {
        let ch_str = ch.to_string();
        self.get_handles(language).iter().any(|sh| {
            sh.feature_filter.allows(LspFeature::Completion)
                && sh
                    .capabilities
                    .completion_trigger_characters
                    .contains(&ch_str)
        })
    }

    /// Try to spawn an LSP server, checking auto_start configuration
    ///
    /// This is the main entry point for spawning LSP servers on file open.
    /// It returns:
    /// - `LspSpawnResult::Spawned` if the server was spawned or already running
    /// - `LspSpawnResult::NotAutoStart` if auto_start is false and not manually allowed
    /// - `LspSpawnResult::NotConfigured` if no LSP server is configured for the language
    /// - `LspSpawnResult::Disabled` if every configured server has `enabled: false`
    /// - `LspSpawnResult::Failed` if spawn failed (missing runtime, cooldown, etc.)
    ///
    /// The `file_path` is used for workspace root detection via `root_markers`.
    ///
    /// IMPORTANT: Callers should only call this when there is at least one buffer
    /// with a matching language. Do not call for languages with no open files.
    pub fn try_spawn(&mut self, language: &str, file_path: Option<&Path>) -> LspSpawnResult {
        // If handles already exist for this language, just ensure universals are running too
        if self
            .handles
            .iter()
            .any(|sh| sh.handle.scope().accepts(language))
        {
            if self.refuses(language, file_path) {
                return LspSpawnResult::NotAutoStart;
            }
            if self.trusts(language, file_path, false) {
                self.ensure_universal_servers_running(file_path);
            }
            return LspSpawnResult::Spawned;
        }

        // Global master switch (top-level `lsp_enabled` config field): a
        // deliberate user opt-out for every language, including universal
        // servers. Checked before anything can spawn; manual starts go
        // through `force_spawn` directly and are intentionally unaffected.
        if !self.globally_enabled {
            tracing::debug!(
                "LSP for '{}' not auto-started: LSP is globally disabled (lsp_enabled=false)",
                language
            );
            return LspSpawnResult::Disabled;
        }

        // Check if we have runtime and bridge
        if self.runtime.is_none() || self.async_bridge.is_none() {
            return LspSpawnResult::Failed;
        }

        // Workspace Trust gate: starting an LSP server loads/executes
        // project-controlled code (C# analyzers, Rust build scripts/proc-macros,
        // clangd's compile_commands, …). In an untrusted project, don't
        // auto-start — unless the user has explicitly enabled this language
        // (manual start is an explicit, informed action).
        if !self.may_start(language, file_path) {
            return LspSpawnResult::NotAutoStart;
        }

        // Always try to start universal servers (they manage their own auto_start check)
        self.ensure_universal_servers_running(file_path);

        // Check if language is configured
        let configs = match self.config.get(language) {
            Some(configs) if !configs.is_empty() => configs,
            _ => {
                // No per-language config, but universal servers may be running
                if self
                    .handles
                    .iter()
                    .any(|sh| sh.handle.scope().is_universal())
                {
                    return LspSpawnResult::Spawned;
                }
                return LspSpawnResult::NotConfigured;
            }
        };

        // Check if any per-language config is enabled
        if !configs.iter().any(|c| c.enabled) {
            if self
                .handles
                .iter()
                .any(|sh| sh.handle.scope().is_universal())
            {
                return LspSpawnResult::Spawned;
            }
            return LspSpawnResult::Disabled;
        }

        // Check if auto_start is enabled (on any per-language config) or language was manually allowed
        let any_auto_start = configs.iter().any(|c| c.auto_start && c.enabled);
        if !any_auto_start && !self.allowed_languages.contains(language) {
            if self
                .handles
                .iter()
                .any(|sh| sh.handle.scope().is_universal())
            {
                return LspSpawnResult::Spawned;
            }
            return LspSpawnResult::NotAutoStart;
        }

        // Spawn per-language servers
        let spawned = self.force_spawn(language, file_path).is_some();

        if spawned
            || self
                .handles
                .iter()
                .any(|sh| sh.handle.scope().is_universal())
        {
            LspSpawnResult::Spawned
        } else {
            LspSpawnResult::Failed
        }
    }

    /// Use `shared`'s language servers instead of starting any here: the
    /// editor on a workspace server in its process shares the workspace's
    /// one set with the server's other clients.
    pub fn attach(&mut self, shared: Option<std::sync::Arc<dyn SharedServers>>) {
        self.shared = shared;
    }

    /// Whether this manager uses a workspace server's language servers.
    pub fn is_attached(&self) -> bool {
        self.shared.is_some()
    }

    /// Set the Tokio runtime and async bridge
    ///
    /// Must be called before spawning any servers
    pub fn set_runtime(
        &mut self,
        runtime: crate::services::runtime::LiveRuntime,
        async_bridge: AsyncBridge,
    ) {
        self.runtime = Some(runtime);
        self.async_bridge = Some(async_bridge);
    }

    /// Set configuration for a language (single server).
    pub fn set_language_config(&mut self, language: String, config: LspServerConfig) {
        self.set_language_configs(language, vec![config]);
    }

    /// Set configurations for a language (one or more servers).
    ///
    /// A language whose last server was stopped starts none by itself until
    /// one is started by hand. A server the settings now start, and didn't
    /// before, was asked for since, so it lifts that: Check Spelling turned
    /// off and on again starts its checker for the files opened later too.
    pub fn set_language_configs(&mut self, language: String, configs: Vec<LspServerConfig>) {
        // Attached: the servers are started there, by its configuration.
        if let Some(shared) = &self.shared {
            shared.configure(&language, configs.clone());
        }
        let starts = |c: &LspServerConfig| c.enabled && c.auto_start;
        let before = self.config.get(&language).map_or(&[][..], Vec::as_slice);
        let asked_for = configs.iter().filter(|c| starts(c)).any(|new| {
            !before
                .iter()
                .any(|old| starts(old) && old.display_name() == new.display_name())
        });
        if asked_for {
            self.disabled_languages.remove(&language);
        }
        self.config.insert(language, configs);
    }

    /// Set universal (global) LSP server configs.
    ///
    /// Universal servers are spawned once per project and shared across all
    /// languages, rather than being duplicated into each language's config list.
    pub fn set_universal_configs(&mut self, configs: Vec<LspServerConfig>) {
        self.universal_configs = configs;
    }

    /// Set a language-specific root URI
    ///
    /// This allows plugins to specify project roots for specific languages.
    /// For example, a C# plugin can set the root to the directory containing .csproj.
    /// Returns true if an existing server was restarted with the new root.
    pub fn set_language_root_uri(&mut self, language: &str, uri: Uri) -> bool {
        tracing::info!("Setting root URI for {}: {}", language, uri.as_str());
        self.per_language_root_uris
            .insert(language.to_string(), uri.clone());

        // If there's an existing server for this language, restart it with the new root
        if self
            .handles
            .iter()
            .any(|sh| sh.handle.scope().accepts(language))
        {
            tracing::info!(
                "Restarting {} LSP server with new root: {}",
                language,
                uri.as_str()
            );
            self.shutdown_server(language);
            // The server will be respawned on next request with the new root
            return true;
        }
        false
    }

    /// Resolve the root URI for a language, using root_markers for detection.
    ///
    /// Priority:
    /// 1. Plugin-set per-language root (per_language_root_uris)
    /// 2. Walk upward from file_path using config's root_markers
    /// 3. File's parent directory
    pub fn resolve_root_uri(&self, language: &str, file_path: Option<&Path>) -> Option<Uri> {
        // 1. Plugin-set root takes priority
        if let Some(uri) = self.per_language_root_uris.get(language) {
            return Some(uri.clone());
        }

        // 2. Use root_markers to detect workspace root from file path.
        //    Walks the host filesystem; on a container authority that
        //    yields a host path, which would confuse an in-container
        //    LSP. Translate before encoding to a URI.
        if let Some(path) = file_path {
            let markers = self
                .config
                .get(language)
                .and_then(|configs| configs.first())
                .map(|c| c.root_markers.as_slice())
                .unwrap_or(&[]);
            let root = detect_workspace_root(&*self.filesystem(), path, markers);
            let mapped = self
                .path_translation
                .as_ref()
                .and_then(|t| t.host_to_remote(&root))
                .unwrap_or(root);
            if let Some(uri) = path_to_uri(self.filesystem().style(), &mapped) {
                return Some(uri);
            }
        }

        // 3. No file path available — use the global root_uri
        self.root_uri.clone()
    }

    /// Get the primary (first) existing LSP handle for a language (no spawning).
    /// Checks language-specific handles first, then universal handles.
    pub fn get_handle(&self, language: &str) -> Option<&LspHandle> {
        self.handles
            .iter()
            .find(|sh| sh.handle.scope().accepts(language))
            .map(|sh| &sh.handle)
    }

    /// Get the primary (first) mutable existing LSP handle for a language (no spawning).
    /// Checks language-specific handles first, then universal handles.
    pub fn get_handle_mut(&mut self, language: &str) -> Option<&mut LspHandle> {
        self.handles
            .iter_mut()
            .find(|sh| sh.handle.scope().accepts(language))
            .map(|sh| &mut sh.handle)
    }

    /// Get all handles that accept a language (both language-specific and universal).
    pub fn get_handles(&self, language: &str) -> Vec<&ServerHandle> {
        self.handles
            .iter()
            .filter(|sh| sh.handle.scope().accepts(language))
            .collect()
    }

    /// Every running server handle, regardless of the language it serves.
    pub fn all_handles(&self) -> &[ServerHandle] {
        &self.handles
    }

    /// Every running server handle, mutably.
    pub fn all_handles_mut(&mut self) -> Vec<&mut ServerHandle> {
        self.handles.iter_mut().collect()
    }

    /// Get all mutable handles that accept a language (both language-specific and universal).
    pub fn get_handles_mut(&mut self, language: &str) -> Vec<&mut ServerHandle> {
        self.handles
            .iter_mut()
            .filter(|sh| sh.handle.scope().accepts(language))
            .collect()
    }

    /// `language`'s running server called `server_name`, its own or a
    /// universal one.
    pub fn server(&self, language: &str, server_name: &str) -> Option<&ServerHandle> {
        self.position_of(language, server_name)
            .map(|idx| &self.handles[idx])
    }

    /// Get the scope of the server called `server_name` that `language` (or
    /// the universal label) is reported under.
    ///
    /// Returns `None` if the server is not found.
    pub fn server_scope(&self, language: &str, server_name: &str) -> Option<&LanguageScope> {
        self.server(language, server_name)
            .map(|sh| sh.handle.scope())
    }

    /// Check if any handles (language-specific or universal) exist for a language.
    pub fn has_handles(&self, language: &str) -> bool {
        self.handles
            .iter()
            .any(|sh| sh.handle.scope().accepts(language))
    }

    /// Whether any of `language`'s servers is one this editor started rather
    /// than took from a workspace server's set — one it has to tell a
    /// document's notifications itself ([`ServerHandle::told_from_here`]).
    pub fn has_own_handles(&self, language: &str) -> bool {
        self.get_handles(language)
            .iter()
            .any(|sh| !sh.workspace_owned)
    }

    /// Count all handles that accept a language.
    pub fn handle_count(&self, language: &str) -> usize {
        self.handles
            .iter()
            .filter(|sh| sh.handle.scope().accepts(language))
            .count()
    }

    /// Get the first handle for a language that allows a given feature (for exclusive features).
    /// For capability-gated features (semantic tokens, folding ranges), this also checks
    /// that the server actually reported the capability during initialization.
    /// Checks per-language handles first, then universal handles.
    /// Returns `None` if no handle matches.
    pub fn handle_for_feature(&self, language: &str, feature: LspFeature) -> Option<&ServerHandle> {
        self.handles
            .iter()
            .filter(|sh| sh.handle.scope().accepts(language))
            .find(|sh| sh.feature_filter.allows(feature) && sh.has_capability(feature))
    }

    /// Get the first mutable handle for a language that allows a given feature.
    /// For capability-gated features, this also checks the server's actual capabilities.
    /// Checks per-language handles first, then universal handles.
    pub fn handle_for_feature_mut(
        &mut self,
        language: &str,
        feature: LspFeature,
    ) -> Option<&mut ServerHandle> {
        self.handles
            .iter_mut()
            .filter(|sh| sh.handle.scope().accepts(language))
            .find(|sh| sh.feature_filter.allows(feature) && sh.has_capability(feature))
    }

    /// Get all handles for a language that allow a given feature (for merged features).
    /// Like `handle_for_feature`, also checks per-server capabilities.
    /// Includes both per-language and universal handles.
    pub fn handles_for_feature(&self, language: &str, feature: LspFeature) -> Vec<&ServerHandle> {
        self.handles
            .iter()
            .filter(|sh| sh.handle.scope().accepts(language))
            .filter(|sh| sh.feature_filter.allows(feature) && sh.has_capability(feature))
            .collect()
    }

    /// Get all mutable handles for a language that allow a given feature.
    /// Like `handle_for_feature_mut`, also checks per-server capabilities.
    /// Includes both per-language and universal handles.
    pub fn handles_for_feature_mut(
        &mut self,
        language: &str,
        feature: LspFeature,
    ) -> Vec<&mut ServerHandle> {
        self.handles
            .iter_mut()
            .filter(|sh| sh.handle.scope().accepts(language))
            .filter(|sh| sh.feature_filter.allows(feature) && sh.has_capability(feature))
            .collect()
    }

    /// Whether a server that would take `feature` for `language` is still
    /// starting: spawned, but its `initialize` answer not yet handled, so
    /// [`Self::handles_for_feature_mut`] leaves it out for now. A request
    /// that found no server because of this can be re-issued once
    /// `LspInitialized` arrives.
    pub fn has_initializing_handle(&self, language: &str, feature: LspFeature) -> bool {
        self.handles.iter().any(|sh| {
            sh.handle.scope().accepts(language)
                && sh.feature_filter.allows(feature)
                && !sh.capabilities.initialized
        })
    }

    /// Consult the spawn throttle for `language` and, on `Allow`, record
    /// the attempt.
    ///
    /// This is the single source of truth for "are we allowed to spawn
    /// another LSP child right now?" — every path that actually spawns
    /// must call it.  The caller should propagate the decision (return
    /// None / refuse to spawn) on anything other than `Allow`.
    fn spawn_decision(&mut self, language: &str) -> SpawnDecision {
        if self
            .handles
            .iter()
            .any(|sh| sh.handle.scope().accepts(language))
        {
            return SpawnDecision::Existing;
        }
        if self.restart_cooldown.contains(language) {
            return SpawnDecision::CooledDown;
        }
        if self.pending_restarts.contains_key(language) {
            return SpawnDecision::PendingBackoff;
        }

        let now = Instant::now();
        let window = Duration::from_secs(RESTART_WINDOW_SECS);
        let attempts = self
            .restart_attempts
            .entry(language.to_string())
            .or_default();
        attempts.retain(|t| now.duration_since(*t) < window);

        if attempts.len() >= MAX_RESTARTS_IN_WINDOW {
            self.restart_cooldown.insert(language.to_string());
            tracing::warn!(
                "LSP server for {} has spawned {} times in {} minutes, entering cooldown",
                language,
                MAX_RESTARTS_IN_WINDOW,
                RESTART_WINDOW_SECS / 60
            );
            return SpawnDecision::CooledDown;
        }

        attempts.push(now);
        SpawnDecision::Allow
    }

    /// Force spawn LSP server(s) for a language.
    ///
    /// Spawns servers configured for the language, filtered as follows:
    /// - If the language is in `allowed_languages` (the user explicitly
    ///   started or approved this language via a manual command), spawns
    ///   every configured server regardless of its `enabled` / `auto_start`
    ///   flags. This is the "manual" path used by the command palette's
    ///   Start / Restart LSP commands and the LSP confirmation popup.
    /// - Otherwise (the auto-start path, reached via `try_spawn` on buffer
    ///   load or by crash recovery), spawns only servers that have both
    ///   `enabled=true` AND `auto_start=true`. Each config's own
    ///   `auto_start` flag is honoured individually, so configuring one
    ///   auto-start server alongside an opt-in manual server no longer
    ///   drags the manual one along for the ride.
    ///
    /// Returns a mutable reference to the primary (first) handle if any
    /// were spawned. The `file_path` is used for workspace root detection
    /// via `root_markers`.
    pub fn force_spawn(
        &mut self,
        language: &str,
        file_path: Option<&Path>,
    ) -> Option<&mut LspHandle> {
        tracing::debug!("force_spawn called for language: {}", language);

        // Return existing handle if available
        if self
            .handles
            .iter()
            .any(|sh| sh.handle.scope().accepts(language))
        {
            tracing::debug!("force_spawn: returning existing handle for {}", language);
            return self
                .handles
                .iter_mut()
                .find(|sh| sh.handle.scope().accepts(language))
                .map(|sh| &mut sh.handle);
        }

        // Check if language was explicitly disabled by user (via stop command)
        if self.disabled_languages.contains(language) {
            tracing::debug!(
                "LSP for {} is disabled, not spawning (use manual restart to re-enable)",
                language
            );
            return None;
        }

        // Attached: the workspace server's servers, started there.
        if let Some(shared) = self.shared.clone() {
            let manual = self.allowed_languages.contains(language);
            let got = shared.servers_for(language, file_path, manual);
            if got.is_empty() {
                return None;
            }
            // Its documents' edits and saves are that server's to send; the
            // ones started here are still this manager's (#3970).
            self.handles.extend(got.into_iter().map(|mut sh| {
                sh.workspace_owned = true;
                sh
            }));
            return self
                .handles
                .iter_mut()
                .find(|sh| sh.handle.scope().accepts(language))
                .map(|sh| &mut sh.handle);
        }

        // Get configs for this language
        let configs = match self.config.get(language) {
            Some(configs) if !configs.is_empty() => configs.clone(),
            _ => {
                tracing::warn!(
                    "force_spawn: no config found for language '{}', available configs: {:?}",
                    language,
                    self.config.keys().collect::<Vec<_>>()
                );
                return None;
            }
        };

        // Consult the spawn gate. This is the single point that enforces
        // the restart throttle across *all* spawn entry points — user
        // activity (try_spawn), scheduled backoff, manual restart. See
        // #1612: previously only handle_server_crash tracked attempts,
        // so a fast-crashing server got respawned on every edit.
        match self.spawn_decision(language) {
            SpawnDecision::Existing => {
                // Existing-handle case is already short-circuited above,
                // but handle it defensively.
                return self
                    .handles
                    .iter_mut()
                    .find(|sh| sh.handle.scope().accepts(language))
                    .map(|sh| &mut sh.handle);
            }
            SpawnDecision::CooledDown => {
                tracing::debug!(
                    "force_spawn: {} is in cooldown, refusing spawn (use Restart LSP command)",
                    language
                );
                return None;
            }
            SpawnDecision::PendingBackoff => {
                tracing::debug!(
                    "force_spawn: {} has a pending restart scheduled, not double-spawning",
                    language
                );
                return None;
            }
            SpawnDecision::Allow => {}
        }

        // Check we have runtime, bridge, and the authority's spawner.
        // All three are wired at editor construction; a missing one is
        // a configuration error worth surfacing rather than silently
        // degrading to a host-only spawn.
        let runtime = match self.runtime.as_ref() {
            Some(r) => r.clone(),
            None => {
                tracing::error!("force_spawn: no tokio runtime available for {}", language);
                return None;
            }
        };
        let async_bridge = match self.async_bridge.as_ref() {
            Some(b) => b.clone(),
            None => {
                tracing::error!("force_spawn: no async bridge available for {}", language);
                return None;
            }
        };
        // Default to the local spawner when nothing's been wired.
        // `build_window_lsp` wires this as part of normal
        // construction; tests and other call sites that construct an
        // LspManager directly without going through Editor get the
        // pre-Phase-L behavior (host-only spawn) automatically. Passing
        // through the warning keeps the failure loud enough to catch
        // regressions in Editor-side wiring.
        let long_running_spawner = match self.long_running_spawner.as_ref() {
            Some(s) => s.clone(),
            None => {
                tracing::warn!(
                    "force_spawn: long-running spawner not wired for {} — \
                     falling back to host-local spawn (normal for tests \
                     that make no window)",
                    language
                );
                std::sync::Arc::new(crate::services::remote::LocalLongRunningSpawner::new(
                    std::sync::Arc::new(crate::services::env_provider::EnvProvider::inactive()),
                    std::sync::Arc::new(
                        crate::services::workspace_trust::WorkspaceTrust::permissive(),
                    ),
                ))
            }
        };

        let mut spawned_handles = Vec::new();
        let manually_allowed = self.allowed_languages.contains(language);

        for config in &configs {
            if manually_allowed {
                // User explicitly started this language via command palette:
                // spawn every configured server, even if individually
                // disabled or marked not-auto-start.
            } else {
                // Auto-start path: only spawn servers that the user has
                // opted into both via `enabled=true` AND `auto_start=true`.
                // This honours each config's flags independently so that
                // e.g. configuring rust-auto (auto_start=true) alongside
                // rust-manual (auto_start=false) does not spawn both.
                if !config.enabled || !config.auto_start {
                    continue;
                }
            }

            if config.command.is_empty() {
                tracing::warn!(
                    "force_spawn: LSP command is empty for {} server '{}'",
                    language,
                    config.display_name()
                );
                continue;
            }

            let server_name = config.display_name();
            tracing::info!(
                "Spawning LSP server '{}' for language: {}",
                server_name,
                language
            );

            match LspHandle::spawn_hooked(
                &runtime,
                &config.command,
                config.args(),
                config.env.clone(),
                LanguageScope::Language(language.into()),
                server_name.clone(),
                &async_bridge,
                config.process_limits.clone(),
                config.language_id_overrides.clone(),
                long_running_spawner.clone(),
                self.server_request_hook.clone(),
            ) {
                Ok(handle) => {
                    let effective_root = self.resolve_root_uri(language, file_path);
                    if let Err(e) =
                        handle.initialize(effective_root, config.initialization_options.clone())
                    {
                        tracing::error!(
                            "Failed to send initialize command for {} ({}): {}",
                            language,
                            server_name,
                            e
                        );
                        continue;
                    }

                    tracing::info!(
                        "LSP initialization started for {} ({}), will be ready asynchronously",
                        language,
                        server_name
                    );

                    spawned_handles.push(ServerHandle {
                        name: server_name,
                        handle,
                        feature_filter: config.feature_filter(),
                        capabilities: ServerCapabilitySummary::default(),
                        workspace_owned: false,
                    });
                }
                Err(e) => {
                    tracing::error!(
                        "Failed to spawn LSP handle for {} ({}): {}",
                        language,
                        server_name,
                        e
                    );
                }
            }
        }

        if spawned_handles.is_empty() {
            return None;
        }

        self.handles.extend(spawned_handles);
        self.handles
            .iter_mut()
            .rev()
            .find(|sh| sh.handle.scope().accepts(language))
            .map(|sh| &mut sh.handle)
    }

    /// Spawn universal LSP servers if they aren't already running.
    ///
    /// Called from `try_spawn` — universal servers are spawned once and shared
    /// across all languages. Only servers with `enabled=true` and
    /// `auto_start=true` are started automatically.
    fn ensure_universal_servers_running(&mut self, file_path: Option<&Path>) {
        // Global master switch also covers universal servers — without this,
        // a manually started language server would drag the universal
        // servers up via the handles-exist fast path in `try_spawn`.
        if !self.globally_enabled {
            return;
        }
        if self
            .handles
            .iter()
            .any(|sh| sh.handle.scope().is_universal())
            || self.universal_configs.is_empty()
        {
            return;
        }

        let runtime = match self.runtime.as_ref() {
            Some(r) => r.clone(),
            None => return,
        };
        let async_bridge = match self.async_bridge.as_ref() {
            Some(b) => b.clone(),
            None => return,
        };
        let long_running_spawner =
            self.long_running_spawner
                .as_ref()
                .cloned()
                .unwrap_or_else(|| {
                    std::sync::Arc::new(crate::services::remote::LocalLongRunningSpawner::new(
                        std::sync::Arc::new(crate::services::env_provider::EnvProvider::inactive()),
                        std::sync::Arc::new(
                            crate::services::workspace_trust::WorkspaceTrust::permissive(),
                        ),
                    ))
                });

        let mut spawned = Vec::new();
        for config in &self.universal_configs {
            if !config.enabled || !config.auto_start {
                continue;
            }
            if config.command.is_empty() {
                continue;
            }

            let server_name = config.display_name();
            tracing::info!("Spawning universal LSP server '{}'", server_name);

            match LspHandle::spawn_hooked(
                &runtime,
                &config.command,
                config.args(),
                config.env.clone(),
                LanguageScope::Universal,
                server_name.clone(),
                &async_bridge,
                config.process_limits.clone(),
                config.language_id_overrides.clone(),
                long_running_spawner.clone(),
                self.server_request_hook.clone(),
            ) {
                Ok(handle) => {
                    let effective_root = file_path
                        .and_then(|p| {
                            let root =
                                detect_workspace_root(&*self.filesystem(), p, &config.root_markers);
                            path_to_uri(self.filesystem().style(), &root)
                        })
                        .or_else(|| self.root_uri.clone());
                    if let Err(e) =
                        handle.initialize(effective_root, config.initialization_options.clone())
                    {
                        tracing::error!(
                            "Failed to initialize universal LSP server '{}': {}",
                            server_name,
                            e
                        );
                        continue;
                    }
                    tracing::info!(
                        "Universal LSP server '{}' initialization started",
                        server_name
                    );
                    spawned.push(ServerHandle {
                        name: server_name,
                        handle,
                        feature_filter: config.feature_filter(),
                        capabilities: ServerCapabilitySummary::default(),
                        workspace_owned: false,
                    });
                }
                Err(e) => {
                    tracing::error!(
                        "Failed to spawn universal LSP server '{}': {}",
                        server_name,
                        e
                    );
                }
            }
        }

        self.handles.extend(spawned);
    }

    /// Handle a server crash by scheduling a restart with exponential backoff
    ///
    /// Returns a message describing the action taken (for UI notification)
    pub fn handle_server_crash(&mut self, language: &str, server_name: &str) -> String {
        // Check if the crashed server is a universal handle. Asked before the
        // attached branch below: a workspace server runs no universal
        // servers, so a crashed one is this manager's to deal with however
        // its per-language servers are run (#3970).
        if self
            .server_scope(language, server_name)
            .is_some_and(LanguageScope::is_universal)
        {
            // Drain all universal handles and shut them down
            let universals: Vec<ServerHandle> = {
                let mut drained = Vec::new();
                let mut i = 0;
                while i < self.handles.len() {
                    if self.handles[i].handle.scope().is_universal() {
                        drained.push(self.handles.remove(i));
                    } else {
                        i += 1;
                    }
                }
                drained
            };
            for sh in universals {
                fire_and_forget(sh.handle.shutdown());
            }
            // Universal servers will be re-spawned on next try_spawn call
            return "Universal LSP server crashed. It will restart on next file open.".to_string();
        }

        // Attached: the crash is the server's to handle (with the same
        // backoff); this manager takes the new handles when it next asks.
        if let Some(shared) = self.shared.clone() {
            self.handles.retain(|sh| !sh.is_server_for(language));
            return shared.crashed(language, server_name);
        }

        // Remove all handles that accept this language (but not universal ones)
        {
            let mut i = 0;
            while i < self.handles.len() {
                if self.handles[i].is_server_for(language) {
                    let sh = self.handles.remove(i);
                    fire_and_forget(sh.handle.shutdown());
                } else {
                    i += 1;
                }
            }
        }

        // Check if server was explicitly disabled by user (via stop command)
        // Don't auto-restart disabled servers
        if self.disabled_languages.contains(language) {
            return format!(
                "LSP server for {} stopped. Use 'Restart LSP Server' command to start it again.",
                language
            );
        }

        // Check if we're in cooldown
        if self.restart_cooldown.contains(language) {
            return format!(
                "LSP server for {} crashed. Too many restarts - use 'Restart LSP Server' command to retry.",
                language
            );
        }

        // Attempt-counting and the cap are owned by `spawn_decision`
        // (called at every real spawn site). Here we only schedule the
        // next restart with exponential backoff; the gate will decide
        // whether it actually proceeds when the pending restart fires.
        let now = Instant::now();
        let attempt_number = self
            .restart_attempts
            .get(language)
            .map(|v| v.len())
            .unwrap_or(0);

        let delay_ms = RESTART_BACKOFF_BASE_MS * (1 << attempt_number); // 1s, 2s, 4s, 8s
        let restart_time = now + Duration::from_millis(delay_ms);

        self.pending_restarts
            .insert(language.to_string(), restart_time);

        tracing::info!(
            "LSP server for {} crashed (attempt {}/{}), will restart in {}ms",
            language,
            attempt_number + 1,
            MAX_RESTARTS_IN_WINDOW,
            delay_ms
        );

        format!(
            "LSP server for {} crashed (attempt {}/{}), restarting in {}s...",
            language,
            attempt_number + 1,
            MAX_RESTARTS_IN_WINDOW,
            delay_ms / 1000
        )
    }

    /// Check and process any pending restarts that are due
    ///
    /// Returns list of (language, success, message) for each restart attempted
    pub fn process_pending_restarts(&mut self) -> Vec<(String, bool, String)> {
        // Attached: they are pending there; started, they are taken from
        // there when next asked for.
        if let Some(shared) = self.shared.clone() {
            let done = shared.process_pending_restarts();
            for (language, _, _) in &done {
                self.handles.retain(|sh| !sh.is_server_for(language));
            }
            return done;
        }
        let now = Instant::now();
        let mut results = Vec::new();

        // Find restarts that are due
        let due_restarts: Vec<String> = self
            .pending_restarts
            .iter()
            .filter(|(_, time)| **time <= now)
            .map(|(lang, _)| lang.clone())
            .collect();

        for language in due_restarts {
            self.pending_restarts.remove(&language);

            // Attempt to spawn the server (bypassing auto_start for
            // crash recovery). The attempt is recorded by the spawn
            // gate inside force_spawn — no need to push here.
            if self.force_spawn(&language, None).is_some() {
                let message = format!("LSP server for {} restarted successfully", language);
                tracing::info!("{}", message);
                results.push((language, true, message));
            } else {
                let message = format!("Failed to restart LSP server for {}", language);
                tracing::error!("{}", message);
                results.push((language, false, message));
            }
        }

        results
    }

    /// Check if a language server has a pending restart
    pub fn has_pending_restart(&self, language: &str) -> bool {
        self.pending_restarts.contains_key(language)
    }

    /// Clear cooldown for a language and allow manual restart
    pub fn clear_cooldown(&mut self, language: &str) {
        self.restart_cooldown.remove(language);
        self.restart_attempts.remove(language);
        self.pending_restarts.remove(language);
        tracing::info!("Cleared restart cooldown for {}", language);
    }

    /// Manually restart/start a language server (bypasses cooldown and auto_start check)
    ///
    /// This is used both to restart a crashed server and to manually start a server
    /// that has auto_start=false in its configuration.
    ///
    /// Returns (success, message) tuple
    pub fn manual_restart(&mut self, language: &str, file_path: Option<&Path>) -> (bool, String) {
        if let Some(shared) = self.shared.clone() {
            self.disabled_languages.remove(language);
            self.allowed_languages.insert(language.to_string());
            self.handles.retain(|sh| !sh.is_server_for(language));
            shared.restart(language, file_path);
            let started = self.force_spawn(language, file_path).is_some();
            return (started, format!("Restarted the {language} language server"));
        }
        // Clear any existing state
        self.clear_cooldown(language);

        // Re-enable the language (remove from disabled set)
        self.disabled_languages.remove(language);

        // Add to allowed languages so it stays active even if auto_start=false
        self.allowed_languages.insert(language.to_string());

        // Remove existing handles for this language (non-universal)
        {
            let mut i = 0;
            while i < self.handles.len() {
                if self.handles[i].is_server_for(language) {
                    let sh = self.handles.remove(i);
                    fire_and_forget(sh.handle.shutdown());
                } else {
                    i += 1;
                }
            }
        }

        // Spawn new server (bypassing auto_start for user-initiated restart)
        if self.force_spawn(language, file_path).is_some() {
            let message = format!("LSP server for {} started", language);
            tracing::info!("{}", message);
            (true, message)
        } else {
            let message = format!("Failed to start LSP server for {}", language);
            tracing::error!("{}", message);
            (false, message)
        }
    }

    /// Restart a single server by name for a specific language.
    ///
    /// Shuts down just that server and re-spawns it from config.
    /// Returns (success, message) tuple.
    pub fn manual_restart_server(
        &mut self,
        language: &str,
        server_name: &str,
        file_path: Option<&Path>,
    ) -> (bool, String) {
        self.clear_cooldown(language);
        self.disabled_languages.remove(language);
        self.allowed_languages.insert(language.to_string());

        // Find the matching config (check per-language first, then universal)
        let named = |c: &&LspServerConfig| c.display_name() == server_name;
        let own = self
            .config
            .get(language)
            .and_then(|configs| configs.iter().find(named))
            .cloned();
        let is_universal = own.is_none();
        let config = own.or_else(|| self.universal_configs.iter().find(named).cloned());

        // Shut down just the server this one takes the place of: the
        // language's own of that name (left over, if its config is gone), and
        // the universal one only when that is the one to start.
        while let Some(idx) = self.handles.iter().position(|sh| {
            sh.name == server_name
                && (sh.is_server_for(language)
                    || (is_universal && sh.handle.scope().is_universal()))
        }) {
            let sh = self.handles.remove(idx);
            fire_and_forget(sh.handle.shutdown());
        }

        let Some(config) = config else {
            let message = format!(
                "No config found for server '{}' ({})",
                server_name, language
            );
            tracing::error!("{}", message);
            return (false, message);
        };

        if config.command.is_empty() {
            let message = format!(
                "LSP command is empty for {} server '{}'",
                language, server_name
            );
            tracing::error!("{}", message);
            return (false, message);
        }

        let runtime = match self.runtime.as_ref() {
            Some(r) => r.clone(),
            None => return (false, "No tokio runtime available".to_string()),
        };
        let async_bridge = match self.async_bridge.as_ref() {
            Some(b) => b.clone(),
            None => return (false, "No async bridge available".to_string()),
        };
        let long_running_spawner =
            self.long_running_spawner
                .as_ref()
                .cloned()
                .unwrap_or_else(|| {
                    std::sync::Arc::new(crate::services::remote::LocalLongRunningSpawner::new(
                        std::sync::Arc::new(crate::services::env_provider::EnvProvider::inactive()),
                        std::sync::Arc::new(
                            crate::services::workspace_trust::WorkspaceTrust::permissive(),
                        ),
                    ))
                });

        let scope = if is_universal {
            LanguageScope::Universal
        } else {
            LanguageScope::Language(language.into())
        };

        match LspHandle::spawn_hooked(
            &runtime,
            &config.command,
            config.args(),
            config.env.clone(),
            scope,
            server_name.to_string(),
            &async_bridge,
            config.process_limits.clone(),
            config.language_id_overrides.clone(),
            long_running_spawner,
            self.server_request_hook.clone(),
        ) {
            Ok(handle) => {
                let effective_root = if is_universal {
                    file_path
                        .and_then(|p| {
                            let root =
                                detect_workspace_root(&*self.filesystem(), p, &config.root_markers);
                            path_to_uri(self.filesystem().style(), &root)
                        })
                        .or_else(|| self.root_uri.clone())
                } else {
                    self.resolve_root_uri(language, file_path)
                };
                if let Err(e) =
                    handle.initialize(effective_root, config.initialization_options.clone())
                {
                    let message = format!(
                        "Failed to initialize LSP server '{}' for {}: {}",
                        server_name, language, e
                    );
                    tracing::error!("{}", message);
                    return (false, message);
                }

                let sh = ServerHandle {
                    name: server_name.to_string(),
                    handle,
                    feature_filter: config.feature_filter(),
                    capabilities: ServerCapabilitySummary::default(),
                    workspace_owned: false,
                };

                self.handles.push(sh);

                let message = format!("LSP server '{}' for {} started", server_name, language);
                tracing::info!("{}", message);
                (true, message)
            }
            Err(e) => {
                let message = format!(
                    "Failed to start LSP server '{}' for {}: {}",
                    server_name, language, e
                );
                tracing::error!("{}", message);
                (false, message)
            }
        }
    }

    /// Get a list of currently running LSP server language labels (deduplicated).
    pub fn running_servers(&self) -> Vec<String> {
        let mut labels: Vec<String> = self
            .handles
            .iter()
            .map(|sh| sh.handle.scope().label().to_string())
            .collect();
        labels.sort();
        labels.dedup();
        labels
    }

    /// Get the names of all running servers for a given language
    pub fn server_names_for_language(&self, language: &str) -> Vec<String> {
        self.handles
            .iter()
            .filter(|sh| sh.handle.scope().accepts(language))
            .map(|sh| sh.name.clone())
            .collect()
    }

    /// Check if any LSP server for a language is running and ready to serve requests
    pub fn is_server_ready(&self, language: &str) -> bool {
        self.handles
            .iter()
            .filter(|sh| sh.handle.scope().accepts(language))
            .any(|sh| sh.handle.state().can_send_requests())
    }

    /// Shutdown a single server by name for a specific language.
    ///
    /// Returns true if the server was found and shut down.
    /// If this was the last server for the language, marks the language as disabled.
    pub fn shutdown_server_by_name(&mut self, language: &str, server_name: &str) -> bool {
        let Some(idx) = self.position_of(language, server_name) else {
            tracing::warn!(
                "No running LSP server named '{}' found for {}",
                server_name,
                language
            );
            return false;
        };

        let sh = self.handles.remove(idx);
        tracing::info!(
            "Shutting down LSP server '{}' for {} (disabled until manual restart)",
            sh.name,
            language
        );
        fire_and_forget(sh.handle.shutdown());

        // If no more non-universal handles remain for this language, mark it disabled
        let has_remaining = self.handles.iter().any(|sh| sh.is_server_for(language));
        if !has_remaining {
            self.disabled_languages.insert(language.to_string());
            self.pending_restarts.remove(language);
            self.restart_cooldown.remove(language);
            self.allowed_languages.remove(language);
        }

        true
    }

    /// Shutdown all servers for a specific language.
    ///
    /// This marks the language as disabled, preventing auto-restart until the user
    /// explicitly restarts it using the restart command.
    pub fn shutdown_server(&mut self, language: &str) -> bool {
        if let Some(shared) = self.shared.clone() {
            let found = self.handles.iter().any(|sh| sh.is_server_for(language));
            self.handles.retain(|sh| !sh.is_server_for(language));
            self.disabled_languages.insert(language.to_string());
            shared.shutdown(language);
            return found;
        }
        let mut found = false;
        let mut i = 0;
        while i < self.handles.len() {
            if self.handles[i].is_server_for(language) {
                let sh = self.handles.remove(i);
                tracing::info!(
                    "Shutting down LSP server '{}' for {} (disabled until manual restart)",
                    sh.name,
                    language
                );
                fire_and_forget(sh.handle.shutdown());
                found = true;
            } else {
                i += 1;
            }
        }

        if found {
            self.disabled_languages.insert(language.to_string());
            self.pending_restarts.remove(language);
            self.restart_cooldown.remove(language);
            self.allowed_languages.remove(language);
        } else {
            tracing::warn!("No running LSP server found for {}", language);
        }

        found
    }

    /// Stop every server this manager runs, or uses on a workspace server,
    /// because the workspace is no longer trusted: a language server is the
    /// project's tooling (build scripts, proc macros, plugins it loads), and
    /// what started under Trusted does not go on running under less. Unlike
    /// [`Self::shutdown_server`] nothing is marked disabled, so trusting the
    /// workspace again starts them as before. Returns each stopped server's
    /// `(language, name)`, for the editor to clear what they showed.
    pub fn stop_for_trust(&mut self) -> Vec<(String, String)> {
        let stopped: Vec<(String, String)> = self
            .handles
            .iter()
            .map(|sh| (sh.handle.scope().label().to_string(), sh.name.clone()))
            .collect();
        self.pending_restarts.clear();
        if self.shared.is_some() {
            // The workspace server's servers: it shares this trust and stops
            // them itself on the same change. Only the handles go here;
            // `SharedServers::shutdown` is a person's stop, which would keep
            // them stopped once the workspace is trusted again.
            self.handles.clear();
        } else {
            self.shutdown_all();
        }
        stopped
    }

    /// Shutdown all language servers (including universal servers)
    pub fn shutdown_all(&mut self) {
        for sh in &self.handles {
            tracing::info!(
                "Shutting down LSP server '{}' ({})",
                sh.name,
                sh.handle.scope().label()
            );
            fire_and_forget(sh.handle.shutdown());
        }
        self.handles.clear();
    }
}

impl Drop for LspManager {
    fn drop(&mut self) {
        self.shutdown_all();
    }
}

/// Give `lsp` the servers `config` declares: the `lsp_enabled` master
/// switch, each language's servers, and the universal ones. Every editor
/// window's manager is configured this way, and so is each workspace's in
/// the workspace server.
pub fn configure_lsp_servers(lsp: &mut LspManager, config: &crate::config::Config) {
    // Global master switch — gates auto-start of every server below.
    lsp.set_globally_enabled(config.lsp_enabled);

    // Per-language servers from config.
    for (language, lsp_configs) in &config.lsp {
        lsp.set_language_configs(language.clone(), lsp_configs.as_slice().to_vec());
    }

    // Universal (global) servers — spawned once, shared across languages.
    let universal_servers: Vec<LspServerConfig> = config
        .universal_lsp
        .values()
        .flat_map(|lc| lc.as_slice().to_vec())
        .filter(|c| c.enabled)
        .collect();
    lsp.set_universal_configs(universal_servers);

    // Project conventions that pick a different server for a language —
    // `deno lsp` for a workspace with a `deno.json` — live in plugins
    // (`plugins/deno_lsp.ts`), not here (#2981).
}

// Language detection by config lives in `fresh-editor-core`: the routing
// rules read `config::LanguageConfig` and `primitives::detected_language`
// needs them too, so they sit below both callers. Re-exported here so
// `services::lsp::manager::detect_language` keeps resolving.
pub use fresh_editor_core::language_detect::detect_language;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;
    use std::path::Path;

    #[test]
    fn test_lsp_manager_new() {
        let root_uri: Option<Uri> = "file:///test".parse().ok();
        let manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), root_uri.clone());

        // Manager should start with no handles
        assert_eq!(manager.handles.len(), 0);
        assert_eq!(manager.config.len(), 0);
        assert!(manager.root_uri.is_some());
        assert!(manager.runtime.is_none());
        assert!(manager.async_bridge.is_none());
    }

    #[test]
    fn test_lsp_manager_set_language_config() {
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);

        let config = LspServerConfig {
            enabled: true,
            command: "rust-analyzer".to_string(),
            args: Some(vec![]),
            process_limits: crate::services::process_limits::ProcessLimits::unlimited(),
            auto_start: false,
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
            root_markers: Default::default(),
        };

        manager.set_language_config("rust".to_string(), config);

        assert_eq!(manager.config.len(), 1);
        assert!(manager.config.contains_key("rust"));
        assert!(manager.config.get("rust").unwrap().first().unwrap().enabled);
    }

    #[test]
    fn test_lsp_manager_force_spawn_no_runtime() {
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);

        // Add config for rust
        manager.set_language_config(
            "rust".to_string(),
            LspServerConfig {
                enabled: true,
                command: "rust-analyzer".to_string(),
                args: Some(vec![]),
                process_limits: crate::services::process_limits::ProcessLimits::unlimited(),
                auto_start: false,
                initialization_options: None,
                env: Default::default(),
                language_id_overrides: Default::default(),
                name: None,
                only_features: None,
                except_features: None,
                root_markers: Default::default(),
            },
        );

        // force_spawn should return None without runtime
        let result = manager.force_spawn("rust", None);
        assert!(result.is_none());
    }

    /// A name says which server only with its language: servers of two
    /// languages, and one for every language, may share it.
    #[test]
    fn servers_of_one_name_are_told_apart_by_language() {
        let rt = crate::services::runtime::LiveRuntime::multi_thread("lsp-test", 1).unwrap();
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        manager.set_runtime(rt.clone(), AsyncBridge::new());
        let same = LspServerConfig {
            command: "fresh-test-no-such-server".to_string(),
            name: Some("Same".to_string()),
            enabled: true,
            ..Default::default()
        };
        manager.set_universal_configs(vec![same.clone()]);
        for language in ["markdown", "text"] {
            manager.set_language_configs(language.to_string(), vec![same.clone()]);
        }
        // The universal one first: a lookup by name alone finds it.
        for language in [UNIVERSAL_LABEL, "markdown", "text"] {
            let (started, message) = manager.manual_restart_server(language, "Same", None);
            assert!(started, "{message}");
            let server = manager.server(language, "Same").expect("it runs");
            assert_eq!(server.key(), (language.to_string(), "Same".to_string()));
        }
        // Any other language has only the universal one.
        let other = manager.server("rust", "Same").expect("the universal one");
        assert_eq!(other.key().0, UNIVERSAL_LABEL);

        // One crashes: the others' stay.
        manager.handle_server_crash("markdown", "Same");
        let mut left: Vec<String> = manager.handles.iter().map(|sh| sh.key().0).collect();
        left.sort();
        assert_eq!(left, ["text", UNIVERSAL_LABEL]);
    }

    #[test]
    fn test_lsp_manager_force_spawn_no_config() {
        let rt = crate::services::runtime::LiveRuntime::multi_thread("lsp-test", 1).unwrap();
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        let async_bridge = AsyncBridge::new();

        manager.set_runtime(rt.clone(), async_bridge);

        // force_spawn should return None for unconfigured language
        let result = manager.force_spawn("rust", None);
        assert!(result.is_none());
    }

    #[test]
    fn test_lsp_manager_force_spawn_disabled_language() {
        let rt = crate::services::runtime::LiveRuntime::multi_thread("lsp-test", 1).unwrap();
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        let async_bridge = AsyncBridge::new();

        manager.set_runtime(rt.clone(), async_bridge);

        // Add disabled config (command is optional when disabled)
        manager.set_language_config(
            "rust".to_string(),
            LspServerConfig {
                enabled: false,
                command: String::new(), // command not required when disabled
                args: Some(vec![]),
                process_limits: crate::services::process_limits::ProcessLimits::unlimited(),
                auto_start: false,
                initialization_options: None,
                env: Default::default(),
                language_id_overrides: Default::default(),
                name: None,
                only_features: None,
                except_features: None,
                root_markers: Default::default(),
            },
        );

        // force_spawn should return None for disabled language
        let result = manager.force_spawn("rust", None);
        assert!(result.is_none());
    }

    // try_spawn must distinguish "user disabled it" (enabled=false for
    // every configured server) from real spawn failures. Opening a file
    // of a deliberately-disabled language should return `Disabled`, not
    // `Failed`, so callers can log at debug level instead of warning on
    // every file open.
    #[test]
    fn test_lsp_manager_try_spawn_returns_disabled_when_all_configs_disabled() {
        let rt = crate::services::runtime::LiveRuntime::multi_thread("lsp-test", 1).unwrap();
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        let async_bridge = AsyncBridge::new();
        manager.set_runtime(rt.clone(), async_bridge);

        manager.set_language_config(
            "rust".to_string(),
            LspServerConfig {
                enabled: false,
                command: String::new(),
                args: Some(vec![]),
                process_limits: crate::services::process_limits::ProcessLimits::unlimited(),
                auto_start: false,
                initialization_options: None,
                env: Default::default(),
                language_id_overrides: Default::default(),
                name: None,
                only_features: None,
                except_features: None,
                root_markers: Default::default(),
            },
        );

        assert_eq!(manager.try_spawn("rust", None), LspSpawnResult::Disabled);
    }

    // The global master switch (top-level `lsp_enabled=false` config field)
    // must block auto-start even for a server that is individually
    // enabled+auto_start. It's a deliberate user opt-out, so the result is
    // `Disabled` (callers stay silent), not `Failed`.
    #[test]
    fn test_lsp_manager_try_spawn_returns_disabled_when_globally_disabled() {
        let rt = crate::services::runtime::LiveRuntime::multi_thread("lsp-test", 1).unwrap();
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        let async_bridge = AsyncBridge::new();
        manager.set_runtime(rt.clone(), async_bridge);

        manager.set_language_config(
            "rust".to_string(),
            LspServerConfig {
                enabled: true,
                command: "rust-analyzer".to_string(),
                args: Some(vec![]),
                process_limits: crate::services::process_limits::ProcessLimits::unlimited(),
                auto_start: true,
                initialization_options: None,
                env: Default::default(),
                language_id_overrides: Default::default(),
                name: None,
                only_features: None,
                except_features: None,
                root_markers: Default::default(),
            },
        );

        manager.set_globally_enabled(false);
        assert_eq!(manager.try_spawn("rust", None), LspSpawnResult::Disabled);

        // Flipping the switch back restores normal auto-start behaviour
        // (the spawn itself may fail in this barebones test setup, but it
        // must no longer short-circuit to Disabled).
        manager.set_globally_enabled(true);
        assert_ne!(manager.try_spawn("rust", None), LspSpawnResult::Disabled);
    }

    /// In a folder nobody has decided about, a server set to start by itself
    /// is held back and asks for trust, by name; one that isn't asks nothing
    /// (it wasn't going to run).
    #[test]
    fn a_held_back_autostart_server_asks_for_trust() {
        use crate::services::workspace_trust::{TrustLevel, TrustStore, WorkspaceTrust};
        let rt = crate::services::runtime::LiveRuntime::multi_thread("lsp-test", 1).unwrap();
        let state = tempfile::tempdir().unwrap();
        let trust = std::sync::Arc::new(WorkspaceTrust::new(None, TrustLevel::Restricted));
        trust.set_store(Some(TrustStore::for_project_dir(state.path())));
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        manager.set_runtime(rt.clone(), AsyncBridge::new());
        manager.set_workspace_trust(trust.clone());
        // Some program there is.
        let program = std::env::current_exe().unwrap();
        let server = |auto_start| LspServerConfig {
            enabled: true,
            command: program.to_string_lossy().into_owned(),
            args: Some(vec![]),
            process_limits: crate::services::process_limits::ProcessLimits::unlimited(),
            auto_start,
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
            root_markers: Default::default(),
        };

        manager.set_language_config("python".to_string(), server(false));
        assert_eq!(
            manager.try_spawn("python", None),
            LspSpawnResult::NotAutoStart
        );
        assert!(trust.wanted().is_empty());

        manager.set_language_config("rust".to_string(), server(true));
        assert_eq!(
            manager.try_spawn("rust", None),
            LspSpawnResult::NotAutoStart
        );
        assert_eq!(trust.wanted(), [server(true).display_name()]);

        // One that isn't installed asks nothing.
        let mut missing = server(true);
        missing.command = "/nowhere/gopls".to_string();
        manager.set_language_config("go".to_string(), missing);
        assert_eq!(manager.try_spawn("go", None), LspSpawnResult::NotAutoStart);
        assert_eq!(trust.wanted().len(), 1);
    }

    #[test]
    fn test_lsp_manager_shutdown_all() {
        let mut manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);

        // shutdown_all should not panic even with no handles
        manager.shutdown_all();
        assert_eq!(manager.handles.len(), 0);
    }

    fn test_languages() -> std::collections::HashMap<String, crate::config::LanguageConfig> {
        let mut languages = std::collections::HashMap::new();
        languages.insert(
            "rust".to_string(),
            crate::config::LanguageConfig {
                extensions: vec!["rs".to_string()],
                filenames: vec![],
                grammar: "rust".to_string(),
                comment_prefix: Some("//".to_string()),
                block_comment_start: None,
                block_comment_end: None,
                auto_indent: Some(true),
                auto_close: None,
                auto_surround: None,
                textmate_grammar: None,
                show_whitespace_tabs: false,
                line_wrap: None,
                wrap_column: None,
                page_view: None,
                page_width: None,
                use_tabs: None,
                tab_size: None,
                formatter: None,
                format_on_save: false,
                on_save: vec![],
                word_characters: None,
                indentation_guide: None,
                indent: None,
                edit_rules: Vec::new(),
            },
        );
        languages.insert(
            "javascript".to_string(),
            crate::config::LanguageConfig {
                extensions: vec!["js".to_string(), "jsx".to_string()],
                filenames: vec![],
                grammar: "javascript".to_string(),
                comment_prefix: Some("//".to_string()),
                block_comment_start: None,
                block_comment_end: None,
                auto_indent: Some(true),
                auto_close: None,
                auto_surround: None,
                textmate_grammar: None,
                show_whitespace_tabs: false,
                line_wrap: None,
                wrap_column: None,
                page_view: None,
                page_width: None,
                use_tabs: None,
                tab_size: None,
                formatter: None,
                format_on_save: false,
                on_save: vec![],
                word_characters: None,
                indentation_guide: None,
                indent: None,
                edit_rules: Vec::new(),
            },
        );
        languages.insert(
            "csharp".to_string(),
            crate::config::LanguageConfig {
                extensions: vec!["cs".to_string()],
                filenames: vec![],
                grammar: "c_sharp".to_string(),
                comment_prefix: Some("//".to_string()),
                block_comment_start: None,
                block_comment_end: None,
                auto_indent: Some(true),
                auto_close: None,
                auto_surround: None,
                textmate_grammar: None,
                show_whitespace_tabs: false,
                line_wrap: None,
                wrap_column: None,
                page_view: None,
                page_width: None,
                use_tabs: None,
                tab_size: None,
                formatter: None,
                format_on_save: false,
                on_save: vec![],
                word_characters: None,
                indentation_guide: None,
                indent: None,
                edit_rules: Vec::new(),
            },
        );
        languages
    }

    #[test]
    fn test_detect_language_from_config() {
        let languages = test_languages();

        // Test configured languages
        assert_eq!(
            detect_language(Path::new("main.rs"), &languages, &StdFileSystem),
            Some("rust".to_string())
        );
        assert_eq!(
            detect_language(Path::new("index.js"), &languages, &StdFileSystem),
            Some("javascript".to_string())
        );
        assert_eq!(
            detect_language(Path::new("App.jsx"), &languages, &StdFileSystem),
            Some("javascript".to_string())
        );
        assert_eq!(
            detect_language(Path::new("Program.cs"), &languages, &StdFileSystem),
            Some("csharp".to_string())
        );

        // Test unconfigured extensions return None
        assert_eq!(
            detect_language(Path::new("main.py"), &languages, &StdFileSystem),
            None
        );
        assert_eq!(
            detect_language(Path::new("file.xyz"), &languages, &StdFileSystem),
            None
        );
        assert_eq!(
            detect_language(Path::new("file"), &languages, &StdFileSystem),
            None
        );
    }

    #[test]
    fn test_detect_language_no_extension() {
        let languages = test_languages();
        assert_eq!(
            detect_language(Path::new("README"), &languages, &StdFileSystem),
            None
        );
        assert_eq!(
            detect_language(Path::new("Makefile"), &languages, &StdFileSystem),
            None
        );
    }

    #[test]
    fn test_detect_language_path_glob() {
        let mut languages = test_languages();
        languages.insert(
            "shell".to_string(),
            crate::config::LanguageConfig {
                extensions: vec!["sh".to_string()],
                filenames: vec!["/etc/**/rc.*".to_string(), "*rc".to_string()],
                grammar: "bash".to_string(),
                comment_prefix: Some("#".to_string()),
                block_comment_start: None,
                block_comment_end: None,
                auto_indent: Some(true),
                auto_close: None,
                auto_surround: None,
                textmate_grammar: None,
                show_whitespace_tabs: false,
                line_wrap: None,
                wrap_column: None,
                page_view: None,
                page_width: None,
                use_tabs: None,
                tab_size: None,
                formatter: None,
                format_on_save: false,
                on_save: vec![],
                word_characters: None,
                indentation_guide: None,
                indent: None,
                edit_rules: Vec::new(),
            },
        );

        // Path glob: /etc/**/rc.* should match
        assert_eq!(
            detect_language(Path::new("/etc/rc.conf"), &languages, &StdFileSystem),
            Some("shell".to_string())
        );
        assert_eq!(
            detect_language(Path::new("/etc/init/rc.local"), &languages, &StdFileSystem),
            Some("shell".to_string())
        );
        // Path glob should NOT match different root
        assert_eq!(
            detect_language(Path::new("/var/rc.conf"), &languages, &StdFileSystem),
            None
        );

        // Filename glob: *rc should still work
        assert_eq!(
            detect_language(Path::new("lfrc"), &languages, &StdFileSystem),
            Some("shell".to_string())
        );
    }

    /// `detect_workspace_root` used to look for its markers with
    /// `Path::exists`, i.e. on the *client*. For a remote workspace that
    /// answers no to everything, so the root silently collapsed to the file's
    /// own directory and the language server was handed the wrong project.
    ///
    /// This filesystem exists only on its own terms — no path it reports is on
    /// the machine running the test — so it fails against the `std::fs`
    /// version and passes only when the climb goes through the trait.
    #[test]
    fn detect_workspace_root_asks_the_workspaces_filesystem_not_the_clients() {
        use crate::model::filesystem::{FileMetadata, FileSystem, NoopFileSystem};
        use fresh_editor_core::model::host_path::HostPath;

        struct OnlyTheMarker;
        impl FileSystem for OnlyTheMarker {
            /// It answers for `/srv/proj/...`, i.e. it is standing in for a
            /// POSIX host.
            fn style(&self) -> fresh_editor_core::model::host_path::PathStyle {
                fresh_editor_core::model::host_path::PathStyle::Posix
            }

            fn metadata(&self, path: &HostPath) -> std::io::Result<FileMetadata> {
                if path.to_str() == Some("/srv/proj/Cargo.toml") {
                    Ok(FileMetadata::new(0))
                } else {
                    Err(std::io::Error::from(std::io::ErrorKind::NotFound))
                }
            }
            fn read_file(&self, p: &HostPath) -> std::io::Result<Vec<u8>> {
                NoopFileSystem.read_file(p)
            }
            fn read_range(&self, p: &HostPath, o: u64, l: usize) -> std::io::Result<Vec<u8>> {
                NoopFileSystem.read_range(p, o, l)
            }
            fn write_file(&self, p: &HostPath, d: &[u8]) -> std::io::Result<()> {
                NoopFileSystem.write_file(p, d)
            }
            fn create_file(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                NoopFileSystem.create_file(p)
            }
            fn create_new_file(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                NoopFileSystem.create_new_file(p)
            }
            fn create_new_private_file(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                NoopFileSystem.create_new_private_file(p)
            }
            fn open_file(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileReader>> {
                NoopFileSystem.open_file(p)
            }
            fn open_file_for_write(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                NoopFileSystem.open_file_for_write(p)
            }
            fn open_file_for_append(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Box<dyn crate::model::filesystem::FileWriter>> {
                NoopFileSystem.open_file_for_append(p)
            }
            fn set_file_length(&self, p: &HostPath, l: u64) -> std::io::Result<()> {
                NoopFileSystem.set_file_length(p, l)
            }
            fn rename(&self, f: &HostPath, t: &HostPath) -> std::io::Result<()> {
                NoopFileSystem.rename(f, t)
            }
            fn copy(&self, f: &HostPath, t: &HostPath) -> std::io::Result<u64> {
                NoopFileSystem.copy(f, t)
            }
            fn remove_file(&self, p: &HostPath) -> std::io::Result<()> {
                NoopFileSystem.remove_file(p)
            }
            fn remove_dir(&self, p: &HostPath) -> std::io::Result<()> {
                NoopFileSystem.remove_dir(p)
            }
            fn symlink_metadata(&self, p: &HostPath) -> std::io::Result<FileMetadata> {
                self.metadata(p)
            }
            fn is_dir(&self, p: &HostPath) -> std::io::Result<bool> {
                NoopFileSystem.is_dir(p)
            }
            fn is_file(&self, p: &HostPath) -> std::io::Result<bool> {
                NoopFileSystem.is_file(p)
            }
            fn set_permissions(
                &self,
                p: &HostPath,
                m: &crate::model::filesystem::FilePermissions,
            ) -> std::io::Result<()> {
                NoopFileSystem.set_permissions(p, m)
            }
            fn read_dir(
                &self,
                p: &HostPath,
            ) -> std::io::Result<Vec<crate::model::filesystem::DirEntry>> {
                NoopFileSystem.read_dir(p)
            }
            fn create_dir(&self, p: &HostPath) -> std::io::Result<()> {
                NoopFileSystem.create_dir(p)
            }
            fn create_dir_all(&self, p: &HostPath) -> std::io::Result<()> {
                NoopFileSystem.create_dir_all(p)
            }
            fn canonicalize(
                &self,
                p: &HostPath,
            ) -> std::io::Result<fresh_editor_core::model::host_path::HostPathBuf> {
                NoopFileSystem.canonicalize(p)
            }
            fn current_uid(&self) -> u32 {
                0
            }
            fn search_file(
                &self,
                p: &HostPath,
                pat: &str,
                o: &crate::model::filesystem::FileSearchOptions,
            ) -> std::io::Result<Vec<crate::model::filesystem::SearchMatch>> {
                NoopFileSystem.search_file(p, pat, o)
            }
            fn sudo_write(
                &self,
                p: &HostPath,
                d: &[u8],
                m: Option<u32>,
                o: Option<(u32, u32)>,
            ) -> std::io::Result<()> {
                NoopFileSystem.sudo_write(p, d, m, o)
            }
            fn walk(
                &self,
                r: &HostPath,
                o: &crate::model::filesystem::WalkOptions<'_>,
                c: &std::sync::atomic::AtomicBool,
                e: &mut dyn FnMut(crate::model::filesystem::WalkEntry<'_>) -> bool,
            ) -> std::io::Result<()> {
                NoopFileSystem.walk(r, o, c, e)
            }
        }

        let root = detect_workspace_root(
            &OnlyTheMarker,
            Path::new("/srv/proj/src/deep/main.rs"),
            &["Cargo.toml".to_string()],
        );
        assert_eq!(
            root,
            std::path::PathBuf::from("/srv/proj"),
            "the climb must ask the workspace's filesystem; against the client's \
             it finds nothing and collapses to the file's own directory"
        );
    }

    #[test]
    fn test_detect_workspace_root_finds_marker_in_parent() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("myproject");
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::write(project.join("Cargo.toml"), "").unwrap();
        let file = src.join("main.rs");
        std::fs::write(&file, "").unwrap();

        let root = detect_workspace_root(
            &StdFileSystem,
            &file,
            &["Cargo.toml".to_string(), ".git".to_string()],
        );
        assert_eq!(root, project);
    }

    #[test]
    fn test_detect_workspace_root_finds_marker_two_levels_up() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("myproject");
        let deep = project.join("src").join("nested");
        std::fs::create_dir_all(&deep).unwrap();
        std::fs::write(project.join("Cargo.toml"), "").unwrap();
        let file = deep.join("lib.rs");
        std::fs::write(&file, "").unwrap();

        let root = detect_workspace_root(&StdFileSystem, &file, &["Cargo.toml".to_string()]);
        assert_eq!(root, project);
    }

    #[test]
    fn test_detect_workspace_root_no_marker_returns_parent() {
        let tmp = tempfile::tempdir().unwrap();
        let dir = tmp.path().join("somedir");
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("file.txt");
        std::fs::write(&file, "").unwrap();

        let root =
            detect_workspace_root(&StdFileSystem, &file, &["nonexistent_marker".to_string()]);
        assert_eq!(root, dir);
    }

    #[test]
    fn test_detect_workspace_root_empty_markers_returns_parent() {
        let tmp = tempfile::tempdir().unwrap();
        let dir = tmp.path().join("somedir");
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("file.txt");
        std::fs::write(&file, "").unwrap();

        let root = detect_workspace_root(&StdFileSystem, &file, &[]);
        assert_eq!(root, dir);
    }

    #[test]
    fn test_detect_workspace_root_directory_marker() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("myproject");
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::create_dir_all(project.join(".git")).unwrap();
        let file = src.join("main.rs");
        std::fs::write(&file, "").unwrap();

        let root = detect_workspace_root(&StdFileSystem, &file, &[".git".to_string()]);
        assert_eq!(root, project);
    }

    /// Returns a languages map mirroring the default config's `c` + `cpp`
    /// entries: `.h` maps to `c`, and `.cpp/.cc/.cxx/.hpp/.hh/.hxx` map to
    /// `cpp`. Matches `config.rs:3010` and `:3040-3047` so the promotion
    /// logic is exercised under realistic config.
    fn c_cpp_languages() -> std::collections::HashMap<String, crate::config::LanguageConfig> {
        use crate::config::LanguageConfig;
        let mut languages = std::collections::HashMap::new();
        let base = LanguageConfig {
            extensions: vec![],
            filenames: vec![],
            grammar: String::new(),
            comment_prefix: Some("//".to_string()),
            block_comment_start: None,
            block_comment_end: None,
            auto_indent: Some(true),
            auto_close: None,
            auto_surround: None,
            textmate_grammar: None,
            show_whitespace_tabs: false,
            line_wrap: None,
            wrap_column: None,
            page_view: None,
            page_width: None,
            use_tabs: None,
            tab_size: None,
            formatter: None,
            format_on_save: false,
            on_save: vec![],
            word_characters: None,
            indentation_guide: None,
            indent: None,
            edit_rules: Vec::new(),
        };
        languages.insert(
            "c".to_string(),
            LanguageConfig {
                extensions: vec!["c".to_string(), "h".to_string()],
                grammar: "c".to_string(),
                ..base.clone()
            },
        );
        languages.insert(
            "cpp".to_string(),
            LanguageConfig {
                extensions: vec![
                    "cpp".to_string(),
                    "cc".to_string(),
                    "cxx".to_string(),
                    "hpp".to_string(),
                    "hh".to_string(),
                    "hxx".to_string(),
                ],
                grammar: "cpp".to_string(),
                ..base
            },
        );
        languages
    }

    #[test]
    fn test_detect_language_h_stays_c_without_cpp_signals() {
        // No filesystem context — plain `Path::new("foo.h")` doesn't exist,
        // so sibling scan + compile_commands walk both return false and the
        // default-config answer (`c`) survives.
        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(Path::new("foo.h"), &languages, &StdFileSystem),
            Some("c".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_promotes_to_cpp_with_sibling_cpp_source() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        std::fs::create_dir_all(&project).unwrap();
        let header = project.join("widget.h");
        std::fs::write(&header, "").unwrap();
        // Sibling .cpp source — the decisive C++ signal.
        std::fs::write(project.join("widget.cpp"), "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("cpp".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_promotes_to_cpp_with_sibling_hpp() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        std::fs::create_dir_all(&project).unwrap();
        let header = project.join("a.h");
        std::fs::write(&header, "").unwrap();
        // A `.hpp` sibling is also a C++-specific signal.
        std::fs::write(project.join("b.hpp"), "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("cpp".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_promotes_to_cpp_with_ancestor_compile_commands() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        let include = project.join("include").join("fmt");
        std::fs::create_dir_all(&include).unwrap();
        // Compile DB two levels above the header — the fmt-style layout.
        // Realistic CMake output: the compile command references clang++
        // and a C++ source, which is the C++ marker we key on.
        std::fs::write(
            project.join("compile_commands.json"),
            r#"[{"directory":"/proj","command":"/usr/bin/clang++ -std=c++17 -c src/format.cc","file":"src/format.cc"}]"#,
        ).unwrap();
        let header = include.join("format.h");
        std::fs::write(&header, "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("cpp".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_stays_c_with_pure_c_compile_commands() {
        // A compile_commands.json generated for a pure-C project (gcc,
        // -std=c11, .c sources only) must NOT promote .h to cpp.
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("cproj");
        let include = project.join("include");
        std::fs::create_dir_all(&include).unwrap();
        std::fs::write(
            project.join("compile_commands.json"),
            r#"[{"directory":"/cproj","command":"/usr/bin/gcc -std=c11 -c src/lib.c","file":"src/lib.c"}]"#,
        )
        .unwrap();
        let header = include.join("lib.h");
        std::fs::write(&header, "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("c".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_stays_c_in_pure_c_tree() {
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("cproj");
        std::fs::create_dir_all(&project).unwrap();
        let header = project.join("lib.h");
        std::fs::write(&header, "").unwrap();
        // Only `.c` siblings — no C++ signal, no compile_commands.json.
        std::fs::write(project.join("lib.c"), "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("c".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_stays_c_with_empty_compile_commands() {
        // Empty / minimal compile_commands.json carries no C++ marker,
        // so we stay conservative and leave the header as C.
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        std::fs::create_dir_all(&project).unwrap();
        std::fs::write(project.join("compile_commands.json"), "[]").unwrap();
        let header = project.join("foo.h");
        std::fs::write(&header, "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("c".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_promotes_on_cpp_std_flag_alone() {
        // `-std=c++20` with no other C++ extension is still conclusive.
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        let include = project.join("include");
        std::fs::create_dir_all(&include).unwrap();
        std::fs::write(
            project.join("compile_commands.json"),
            // A contrived entry using the `.C` (capital) source extension
            // with the c++20 flag — tests that the "c++" substring alone
            // is sufficient even when our `.cpp/.cc/.cxx` scan would miss.
            r#"[{"directory":"/proj","command":"/usr/bin/clang -std=c++20 -c src/x.C","file":"src/x.C"}]"#,
        )
        .unwrap();
        let header = include.join("x.h");
        std::fs::write(&header, "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("cpp".to_string())
        );
    }

    #[test]
    fn test_detect_language_c_source_never_promoted() {
        // `.c` files should stay `c` even in a C++ tree.
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        std::fs::create_dir_all(&project).unwrap();
        let source = project.join("legacy.c");
        std::fs::write(&source, "").unwrap();
        std::fs::write(project.join("main.cpp"), "").unwrap();

        let languages = c_cpp_languages();
        assert_eq!(
            detect_language(&source, &languages, &StdFileSystem),
            Some("c".to_string())
        );
    }

    #[test]
    fn test_detect_language_h_no_promotion_without_cpp_config() {
        // If the user hasn't configured `cpp`, we have nowhere to promote to
        // — stay with the base detection rather than inventing a language.
        let tmp = tempfile::tempdir().unwrap();
        let project = tmp.path().join("proj");
        std::fs::create_dir_all(&project).unwrap();
        let header = project.join("widget.h");
        std::fs::write(&header, "").unwrap();
        std::fs::write(project.join("widget.cpp"), "").unwrap();

        let mut languages = c_cpp_languages();
        languages.remove("cpp");
        assert_eq!(
            detect_language(&header, &languages, &StdFileSystem),
            Some("c".to_string())
        );
    }

    // These two use POSIX-absolute inputs (`/tmp/...`). On Windows such a path
    // has no drive, so `path_to_uri` resolves it against the current directory
    // and the encoded URI carries that drive (`file:///D:/tmp/...`). That is a
    // correct result, but not the literal the assertions below expect, so gate
    // them to Unix. The Windows drive and space behavior is covered by the
    // `#[cfg(windows)]` test that follows.
    #[cfg(unix)]
    #[test]
    fn test_path_to_uri_basic() {
        let uri = path_to_uri(PathStyle::Posix, Path::new("/tmp/test")).unwrap();
        assert_eq!(uri.as_str(), "file:///tmp/test");
    }

    #[cfg(unix)]
    #[test]
    fn test_path_to_uri_with_spaces() {
        let uri = path_to_uri(PathStyle::Posix, Path::new("/tmp/my project/src")).unwrap();
        assert_eq!(uri.as_str(), "file:///tmp/my%20project/src");
    }

    /// Regression test for issue #3067: on Windows the workspace `root_uri`
    /// dropped the drive letter (`file:///Users/...` instead of
    /// `file:///C:/Users/...`), breaking root-dependent LSP operations with
    /// "os error 3". The old hand-rolled encoder ignored `Component::Prefix`,
    /// and routing through the shared converter preserves the drive. Runs on
    /// the Windows CI runner, where a `C:\...` path parses to a `Prefix`
    /// component.
    #[cfg(windows)]
    #[test]
    fn test_path_to_uri_preserves_windows_drive_letter() {
        let uri = path_to_uri(
            PathStyle::Windows,
            Path::new(r"C:\Users\Lance\.config\opencode"),
        )
        .unwrap();
        assert_eq!(
            uri.as_str(),
            "file:///C:/Users/Lance/.config/opencode",
            "root_uri must keep the Windows drive letter (issue #3067)"
        );

        // Spaces are still percent-encoded on Windows (the encoding coverage the
        // Unix `test_path_to_uri_with_spaces` provides on that platform).
        let spaced = path_to_uri(PathStyle::Windows, Path::new(r"C:\my project\src")).unwrap();
        assert_eq!(spaced.as_str(), "file:///C:/my%20project/src");
    }

    /// Regression test for issue #3280: after session restore on Windows the
    /// first spawn resolves its root from the restored buffer's path, which
    /// carries the `\\?\` verbatim prefix. That path goes through
    /// `resolve_root_uri` -> `path_to_uri` (the auto-restart instead passes no
    /// file and falls back to the global `root_uri`, which is why the retry
    /// always got the drive right). The verbatim drive must survive.
    #[cfg(windows)]
    #[test]
    fn resolve_root_uri_keeps_drive_of_verbatim_file_path() {
        let manager = LspManager::new(fresh_core::WindowId::from_string("ws-1"), None);
        let file = Path::new(r"\\?\D:\Code\temp\test_fresh\main.py");
        let uri = manager.resolve_root_uri("python", Some(file)).unwrap();
        assert_eq!(uri.as_str(), "file:///D:/Code/temp/test_fresh");
    }

    /// The file-path branch of `resolve_root_uri` (the one the first spawn
    /// after restore takes) must produce the same URI as the global-root
    /// fallback the auto-restart takes, for the same directory (#3280).
    #[test]
    fn resolve_root_uri_from_file_matches_global_root_fallback() {
        let dir = std::env::current_dir().unwrap().join("some project");
        let global = path_to_uri(PathStyle::host(), &dir).unwrap();
        let manager = LspManager::new(
            fresh_core::WindowId::from_string("ws-1"),
            Some(global.clone()),
        );
        let from_file = manager
            .resolve_root_uri("python", Some(&dir.join("main.py")))
            .unwrap();
        assert_eq!(from_file, global);
        assert_eq!(manager.resolve_root_uri("python", None), Some(global));
    }

    #[test]
    fn dynamic_registration_enables_then_disables_inlay_hints() {
        // A server that advertised no static inlayHintProvider but registers it
        // dynamically must end up with the capability enabled — and unregister
        // must turn it back off (sinelaw/fresh#2195 §1).
        let mut caps = ServerCapabilitySummary::default();
        assert!(!caps.inlay_hints);

        let recognized = caps.apply_dynamic_registration("textDocument/inlayHint", None, true);
        assert!(
            recognized,
            "inlayHint must be a recognized capability method"
        );
        assert!(
            caps.inlay_hints,
            "dynamic registration must enable inlay hints"
        );

        let recognized = caps.apply_dynamic_registration("textDocument/inlayHint", None, false);
        assert!(recognized);
        assert!(!caps.inlay_hints, "unregister must disable inlay hints");
    }

    #[test]
    fn dynamic_registration_ignores_unknown_methods() {
        // Methods we don't gate a feature on (e.g. file watching, handled
        // elsewhere) must report "not recognized" so the caller doesn't
        // needlessly re-issue feature requests.
        let mut caps = ServerCapabilitySummary::default();
        let recognized =
            caps.apply_dynamic_registration("workspace/didChangeWatchedFiles", None, true);
        assert!(!recognized);
    }

    #[test]
    fn dynamic_registration_parses_completion_options() {
        let mut caps = ServerCapabilitySummary::default();
        let opts = serde_json::json!({
            "triggerCharacters": [".", "::"],
            "resolveProvider": true,
        });
        let recognized =
            caps.apply_dynamic_registration("textDocument/completion", Some(&opts), true);
        assert!(recognized);
        assert!(caps.completion);
        assert!(caps.completion_resolve);
        assert_eq!(caps.completion_trigger_characters, vec![".", "::"]);

        // Unregister clears the derived state too.
        caps.apply_dynamic_registration("textDocument/completion", None, false);
        assert!(!caps.completion);
        assert!(!caps.completion_resolve);
        assert!(caps.completion_trigger_characters.is_empty());
    }

    #[test]
    fn dynamic_registration_parses_rename_prepare_provider() {
        let mut caps = ServerCapabilitySummary::default();

        // No options: rename only, no prepareRename.
        caps.apply_dynamic_registration("textDocument/rename", None, true);
        assert!(caps.rename);
        assert!(!caps.rename_prepare);

        let opts = serde_json::json!({ "prepareProvider": true });
        caps.apply_dynamic_registration("textDocument/rename", Some(&opts), true);
        assert!(caps.rename);
        assert!(caps.rename_prepare);

        // Unregister clears both.
        caps.apply_dynamic_registration("textDocument/rename", None, false);
        assert!(!caps.rename);
        assert!(!caps.rename_prepare);
    }

    #[test]
    fn dynamic_registration_parses_semantic_tokens_legend() {
        let mut caps = ServerCapabilitySummary::default();
        let opts = serde_json::json!({
            "legend": {
                "tokenTypes": ["namespace", "type"],
                "tokenModifiers": ["declaration"],
            },
            "full": { "delta": true },
            "range": true,
        });
        let recognized =
            caps.apply_dynamic_registration("textDocument/semanticTokens", Some(&opts), true);
        assert!(recognized);
        assert!(caps.semantic_tokens_full);
        assert!(caps.semantic_tokens_full_delta);
        assert!(caps.semantic_tokens_range);
        let legend = caps
            .semantic_tokens_legend
            .as_ref()
            .expect("legend must be parsed from registration options");
        assert_eq!(legend.token_types.len(), 2);

        caps.apply_dynamic_registration("textDocument/semanticTokens", None, false);
        assert!(!caps.semantic_tokens_full);
        assert!(caps.semantic_tokens_legend.is_none());
    }

    #[test]
    fn apply_dynamic_capabilities_reports_change_only_for_known_methods() {
        // The manager-level entry point returns whether any recognized feature
        // flag changed, which gates whether the dispatcher re-issues requests.
        let mut caps = ServerCapabilitySummary::default();
        let known = caps.apply_dynamic_registration("textDocument/hover", None, true);
        let unknown = caps.apply_dynamic_registration("some/unknownMethod", None, true);
        assert!(known);
        assert!(!unknown);
        assert!(caps.hover);
    }
}
