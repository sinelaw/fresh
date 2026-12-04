//! Requests, replies and events, typed.
//!
//! A request travels as `POST /api` with a JSON object: its operation name
//! (`op`), the client making it (`client`, absent for [`Hello`]) and its
//! fields. The reply is `{"ok": <reply>}` or `{"error": {"code", "message"}}`
//! ([`ErrorReply`]). Events arrive on the client's Server-Sent Events stream,
//! each a JSON object naming itself in `ev`.
//!
//! Only what a Rust client uses is typed here; the server answers every
//! operation in its README the same way, and unknown fields are ignored in
//! both directions, so either side can grow.

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::model::ot::Prim;

/// A request: its operation name and the type of its reply.
pub trait Request: Serialize {
    const OP: &'static str;
    type Reply: DeserializeOwned;
}

/// An error reply. `code` is stable and meant for programs; `message` is
/// for people.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ErrorReply {
    pub code: String,
    pub message: String,
}

/// A reply with nothing in it.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Empty {}

/// `null` read as the field's default, as an absent field is: a client
/// may send either.
fn null_default<'de, D, T>(d: D) -> Result<T, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de> + Default,
{
    Ok(Option::<T>::deserialize(d)?.unwrap_or_default())
}

/// [`null_default`] for a field whose default is `$default()`.
macro_rules! null_or {
    ($f:ident, $default:ident, $t:ty) => {
        fn $f<'de, D: serde::Deserializer<'de>>(d: D) -> Result<$t, D::Error> {
            Ok(Option::<$t>::deserialize(d)?.unwrap_or_else($default))
        }
    };
}
null_or!(null_or_cols, default_cols, u16);
null_or!(null_or_rows, default_rows, u16);
null_or!(null_or_yes, yes, bool);
null_or!(null_or_before, default_before, usize);
null_or!(null_or_after, default_after, usize);
null_or!(null_or_max, default_max, usize);

/// A field that is absent (unchanged: `None`), `null` (cleared:
/// `Some(None)`) or a value (`Some(Some(v))`).
fn absent_null_or<'de, D, T>(d: D) -> Result<Option<Option<T>>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de>,
{
    Option::<T>::deserialize(d).map(Some)
}

macro_rules! request {
    ($t:ident, $op:literal, $reply:ty) => {
        impl Request for $t {
            const OP: &'static str = $op;
            type Reply = $reply;
        }
    };
}

// ---- session ---------------------------------------------------------------

/// Register a client, viewing `workspace` (by default the first open one).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Hello {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<u64>,
}
request!(Hello, "hello", HelloReply);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HelloReply {
    pub client: u64,
    /// The workspace the client views; none when it views none.
    pub workspace: Option<WorkspaceHello>,
}

/// A workspace as a client viewing it starts from.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkspaceHello {
    pub id: u64,
    pub name: String,
    pub root: String,
    pub trusted: bool,
}

/// Open the folder `root` on the server's machine as a workspace (or give
/// the one already open there).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WorkspaceOpen {
    pub root: String,
    #[serde(default, deserialize_with = "null_default")]
    pub trusted: bool,
    /// The machine it is on (default: this one).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub host: Option<crate::workspace_server::host::authority::HostSpec>,
    /// An agent to start in it, by its command line.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub agent: Option<String>,
    /// The command that takes the agent up again later.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub agent_resume: Option<String>,
    /// A new git worktree of the repository `root` is in, instead of
    /// `root` itself.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub worktree: Option<Worktree>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    /// The dock folder it goes in (`""`: the top level).
    #[serde(default, deserialize_with = "null_default")]
    pub folder: String,
}

/// A new worktree's branch (default: `<repo>-N`) and the branch it is cut
/// from (default: the repository's default branch).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Worktree {
    #[serde(default, deserialize_with = "null_default")]
    pub branch: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub base: Option<String>,
}
request!(WorkspaceOpen, "workspace.open", WorkspaceOpened);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkspaceOpened {
    pub workspace: WorkspaceEntry,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkspaceEntry {
    pub id: u64,
    pub root: String,
}

/// Trust the client's workspace: processes, terminals and language servers
/// may run.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WorkspaceTrust {}
request!(WorkspaceTrust, "workspace.trust", Empty);

// ---- the editor's keymap and settings --------------------------------------

/// The keys the editor acts on in a buffer: the active keymap with the
/// user's own bindings over it, as the editor resolves them (for the
/// workspace the client views, whose project config may choose the keymap).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct KeymapGet {}
request!(KeymapGet, "keymap.get", Keymap);

/// The editor's whole configuration as it resolves it for the workspace the
/// client views (defaults, the user's file, the project's), with the
/// client's session over it as the editor lays its own (the settings its
/// plugins set, `config.set`, and the defaults of the settings fields they
/// declared, `config.declare`), in the shape the plugin API's `getConfig()`
/// gives it, `plugins.<name>.settings` its `getPluginConfig()`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ConfigGet {}
request!(ConfigGet, "config.get", ResolvedConfig);

/// A plugin's `setSetting(path, value)`: `value` at dot path `path` for the
/// client's session, over the configuration it reads, never written to a
/// file; refused, as the editor refuses it, when that makes no
/// configuration. Answers the configuration as `config.get` now does.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ConfigSet {
    pub path: String,
    pub value: Value,
}
request!(ConfigSet, "config.set", ResolvedConfig);

/// A plugin `plugin` declared its settings field `field` with `default`
/// (`defineConfigX`): for the client's session the default is laid under
/// `plugins.<plugin>.settings.<field>` when the configuration sets none.
/// Answers the configuration as `config.get` now does.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ConfigDeclare {
    pub plugin: String,
    pub field: String,
    pub default: Value,
}
request!(ConfigDeclare, "config.declare", ResolvedConfig);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResolvedConfig {
    pub config: Value,
}

/// A buffer's indentation as the editor resolves it when it opens one
/// (`BufferSettings::apply_config`: the file's `.editorconfig`, else the
/// configuration for `language`, else the editor's): `path` the file's (none:
/// a buffer of no file), `language` its language id (none: no language).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ConfigIndentation {
    #[serde(default)]
    pub path: Option<String>,
    #[serde(default)]
    pub language: Option<String>,
}
request!(ConfigIndentation, "config.indentation", Indentation);

/// The editor's own words under `prefix` (`"lsp."`), in its locale (each
/// one it lacks in English), as `t!` finds them: what a client shows where
/// the editor shows those words.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct I18nStrings {
    pub prefix: String,
}
request!(I18nStrings, "i18n.strings", Strings);

/// The language of a virtual buffer named `name`, as the editor detects it
/// when a plugin makes one: the language of the file the name stands for
/// (`*abc123:src/a.rs*`, a file at a commit, is Rust).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LanguageOfName {
    pub name: String,
}
request!(LanguageOfName, "language.of_name", NamedLanguage);

/// None when the name stands for no file of a known language. `syntax`:
/// the grammar its text is highlighted with (none for a language only
/// tree-sitter knows).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct NamedLanguage {
    pub language: Option<String>,
    pub syntax: Option<String>,
}

/// `{key: text}`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Strings {
    pub strings: std::collections::BTreeMap<String, String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Indentation {
    pub tab_size: usize,
    pub use_tabs: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Keymap {
    /// The active keymap's name (`default`, `emacs`, …).
    pub keymap: String,
    /// Every key or chord that does something, single keys first and
    /// fewer modifiers first (the first of an action's keys is the one to
    /// show for it).
    pub bindings: Vec<KeyBinding>,
    /// What `getKeybindingLabel(action, context)` answers for each bound
    /// action, by action then context (`normal`, `prompt`, …), as the
    /// editor formats it for its plugins.
    pub labels: std::collections::BTreeMap<String, std::collections::BTreeMap<String, String>>,
}

/// A key or chord and the editor action it runs.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct KeyBinding {
    /// In the editor's compact syntax: `C-x C-s`, `M-S-<`, `C-S-left`,
    /// `f12` (modifiers `C-`, `M-`, `S-`, `Super-`; named keys in lowercase).
    pub keys: String,
    /// The action's name (`save`, `menu_open`).
    pub action: String,
    /// Its arguments (`{"name": "File"}` for `menu_open`; `{}` for most).
    #[serde(default, deserialize_with = "null_default")]
    pub args: serde_json::Map<String, Value>,
}

/// Keys written in any spelling the editor reads (`Return`, `C-x C-s`,
/// `asterisk`: a plugin's mode bindings), each as `keymap.get` writes keys.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct KeysParse {
    pub keys: Vec<String>,
}
request!(KeysParse, "keys.parse", ParsedKeys);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ParsedKeys {
    /// In the order asked; `None` for one the editor cannot read.
    pub keys: Vec<Option<String>>,
    /// Each single key's label as the editor shows a mode's binding
    /// (`getKeybindingLabel(command, mode)`: `format_keybinding`); `None`
    /// for a chord or a key the editor cannot read.
    pub labels: Vec<Option<String>>,
}

// ---- the editor's plugins ---------------------------------------------------

/// The editor's plugins, for a client that runs them itself: every enabled
/// one, in the order the editor loads them, compiled as the editor
/// compiles them.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct PluginsList {}
request!(PluginsList, "plugins.list", Plugins);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Plugins {
    pub plugins: Vec<PluginSource>,
    /// Why a plugin could not be prepared, one line each.
    pub errors: Vec<String>,
    /// The editor's data folder (`editor.getDataDir()`), where a plugin
    /// keeps state that outlives a session.
    pub data_dir: String,
}

/// One plugin: its name (its file's, without the extension), its script
/// (its imports bundled in), and its strings in the editor's locale
/// (`editor.t`'s templates, `%{name}` taking an argument).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PluginSource {
    pub name: String,
    pub js: String,
    pub strings: std::collections::BTreeMap<String, String>,
}

/// A folder's entries as the editor's plugin API reads them
/// (`editor.readDir`, the editor's own `PluginFilesystem`): `{name,
/// is_file, is_dir}` each, a symlink as its target, in no particular
/// order; none when the folder cannot be read.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PluginReadDir {
    pub path: String,
}
request!(PluginReadDir, "plugin.read_dir", DirEntries);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DirEntries {
    pub entries: Vec<fresh_core::api::DirEntry>,
}

/// Create the folder `path` and the folders above it, as the editor's
/// plugin API does (`editor.createDir`): whether it is there now.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PluginCreateDir {
    pub path: String,
}
request!(PluginCreateDir, "plugin.create_dir", PluginDone);

/// Write `text` to the file `path`, replacing it (atomically), as the
/// editor's plugin API does (`editor.replaceFile`): whether it was written.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PluginReplaceFile {
    pub path: String,
    pub text: String,
}
request!(PluginReplaceFile, "plugin.replace_file", PluginDone);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PluginDone {
    pub ok: bool,
}

/// The plugins' window state for the client's workspace (the editor's
/// `getWindowState`): by plugin, then key, as its workspace file keeps it
/// for every editor window on it.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WindowStateGet {}
request!(WindowStateGet, "window_state.get", WindowState);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WindowState {
    pub state: crate::workspace_server::host::registry::PluginState,
}

/// Set `key` of `plugin`'s window state for the client's workspace, or
/// for workspace `workspace` (the editor's `setWindowState`, with its
/// `windowId`): null deletes it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WindowStateSet {
    pub plugin: String,
    pub key: String,
    #[serde(default)]
    pub value: Option<Value>,
    #[serde(default)]
    pub workspace: Option<u64>,
}
request!(WindowStateSet, "window_state.set", Empty);

/// The view state kept for document `doc`'s file (its cursors, scroll and
/// folds), as the editor keeps it per file and restores it when the file
/// opens: resolved against the document's text (positions within it, each
/// fold on the line its header text is now on, or dropped).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ViewStateGet {
    pub doc: u64,
}
request!(ViewStateGet, "view_state.get", ViewState);

/// None: nothing is kept for the file (or it is one the editor keeps none
/// for: `ephemeral_file_patterns`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ViewState {
    pub state: Option<crate::workspace::SerializedFileState>,
}

/// Keep `state` as document `doc`'s file's view state (its folds' header
/// text is taken from the document's text).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ViewStateSet {
    pub doc: u64,
    pub state: crate::workspace::SerializedFileState,
}
request!(ViewStateSet, "view_state.set", Empty);

/// The plugins' global state (the editor's `getGlobalState`): by plugin,
/// then key, as the editor keeps it in its data folder (one file a plugin,
/// shared by every editor and server on the machine), read as it is now.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct GlobalStateGet {}
request!(GlobalStateGet, "global_state.get", GlobalState);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GlobalState {
    pub state: std::collections::HashMap<String, std::collections::HashMap<String, Value>>,
}

/// Set `key` of `plugin`'s global state (the editor's `setGlobalState`),
/// written as the editor writes it: null deletes it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GlobalStateSet {
    pub plugin: String,
    pub key: String,
    #[serde(default)]
    pub value: Option<Value>,
}
request!(GlobalStateSet, "global_state.set", Empty);

/// The editor settings a client has an equivalent of, by name, as the
/// editor's configuration holds them for the workspace the client views.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct SettingsGet {}
request!(SettingsGet, "settings.get", Settings);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Settings {
    /// `keymap`, `theme`, `auto_save`, `rulers`, … (the server's
    /// `host/settings.rs` names them all, with where each is in the
    /// configuration).
    pub settings: std::collections::BTreeMap<String, Value>,
    /// The keymaps `keymap` can be set to.
    pub keymaps: Vec<String>,
}

/// Write one of those settings to the user's config file, the one the
/// terminal editor reads; answers the settings as they now are, and every
/// client hears `settings.changed`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SettingsSet {
    pub name: String,
    pub value: Value,
}
request!(SettingsSet, "settings.set", Settings);

/// A plugin's `saveSetting(path, value)`: the setting at dot path `path`
/// written to the layer of the configuration that defines it (the user's,
/// when none does), as the editor writes it; refused when `path` is no
/// setting the configuration keeps, or `value` not of its shape. Every
/// client hears `settings.changed`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ConfigSave {
    pub path: String,
    pub value: Value,
}
request!(ConfigSave, "config.save", Empty);

/// The editor's release notes for its version, compiled in from its
/// changelog (`editor.releaseNotes()`).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ReleaseNotesGet {}
request!(ReleaseNotesGet, "release.notes", ReleaseNotes);

/// The latest release's notes as written (none: a build without the
/// changelog).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ReleaseNotes {
    pub notes: Option<fresh_core::api::ReleaseNotes>,
}

/// The editor's manual, compiled in from `docs/fresh.txt`: what its Help
/// (`Action::ShowHelp`) shows.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct HelpManualGet {}
request!(HelpManualGet, "help.manual", HelpManual);

/// The manual as the editor shows it, in the read-only buffer named `name`
/// (`*Fresh Manual*`): its text as drawn (the escape codes in it hidden, as
/// the editor's renderer hides them) and the styles those codes give it.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct HelpManual {
    pub name: String,
    pub text: String,
    pub styles: Vec<StyledRange>,
}

/// A byte range of a text in one style, as the editor's ANSI parser
/// (`AnsiParser`) reads the escape codes before it: colours as the plugin
/// API writes them (`[r, g, b]`, a named colour, `"Indexed:N"`; none: the
/// text's own).
#[derive(Debug, Clone, Default, Serialize, Deserialize, PartialEq)]
pub struct StyledRange {
    pub start: usize,
    pub end: usize,
    pub fg: Option<fresh_core::api::TokenColor>,
    pub bg: Option<fresh_core::api::TokenColor>,
    pub bold: bool,
    pub italic: bool,
    pub underline: bool,
    pub reverse: bool,
    pub strike: bool,
}

// ---- pipes: processes with their standard streams --------------------------

/// The editor's remote agent on the workspace's host, started by the server
/// (its own program, so a restricted workspace may run it): a pipe speaking
/// the agent protocol, whose first line says it is ready.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct AgentOpen {}
request!(AgentOpen, "agent.open", PipeOpened);

/// `program` with `args` in `cwd` on the host, its standard streams piped
/// to the client (`proc.data`, `proc.write`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ProcPipe {
    pub program: String,
    #[serde(default, deserialize_with = "null_default")]
    pub args: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub env: Vec<(String, String)>,
}
request!(ProcPipe, "proc.pipe", PipeOpened);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PipeOpened {
    pub proc: u64,
}

/// Bytes for a pipe's standard input, base64.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ProcWrite {
    pub proc: u64,
    pub data: String,
}
request!(ProcWrite, "proc.write", Empty);

/// End a pipe's standard input.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ProcCloseStdin {
    pub proc: u64,
}
request!(ProcCloseStdin, "proc.close_stdin", Empty);

/// Stop a process (a pipe or a `proc.run`) with its process group.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ProcKill {
    pub proc: u64,
}
request!(ProcKill, "proc.kill", Killed);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Killed {
    pub killed: bool,
}

// ---- terminals -------------------------------------------------------------

/// A terminal on the host: the user's shell, or `command` (a shell command
/// line) in it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TermOpen {
    #[serde(default = "default_cols", deserialize_with = "null_or_cols")]
    pub cols: u16,
    #[serde(default = "default_rows", deserialize_with = "null_or_rows")]
    pub rows: u16,
    /// Its size in pixels, where the client knows it (0: unknown).
    #[serde(default, skip_serializing_if = "is_zero")]
    pub px_width: u16,
    #[serde(default, skip_serializing_if = "is_zero")]
    pub px_height: u16,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    /// A command line run in the user's shell (none: the shell itself).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub command: Option<String>,
    /// The command that takes `command` up again later.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub resume: Option<String>,
}

fn default_cols() -> u16 {
    80
}

fn default_rows() -> u16 {
    24
}
request!(TermOpen, "term.open", TermOpened);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TermOpened {
    pub term: u64,
}

/// Input for a terminal: `data` as text, or `data64` as base64 bytes.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TermInput {
    pub term: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub data: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub data64: Option<String>,
}
request!(TermInput, "term.input", Empty);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TermResize {
    pub term: u64,
    pub cols: u16,
    pub rows: u16,
    /// Its size in pixels, where the client knows it (0: unknown).
    #[serde(default, skip_serializing_if = "is_zero")]
    pub px_width: u16,
    #[serde(default, skip_serializing_if = "is_zero")]
    pub px_height: u16,
}

fn is_zero(n: &u16) -> bool {
    *n == 0
}

/// A terminal's size, in cells and pixels (`px_*` 0: unknown).
pub fn pty_size(cols: u16, rows: u16, px_width: u16, px_height: u16) -> portable_pty::PtySize {
    portable_pty::PtySize {
        cols,
        rows,
        pixel_width: px_width,
        pixel_height: px_height,
    }
}
request!(TermResize, "term.resize", Empty);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TermClose {
    pub term: u64,
}
request!(TermClose, "term.close", Empty);

// ---- documents -------------------------------------------------------------

/// Open (or join) the document of the file at `path`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocOpen {
    /// The file (relative: to the workspace's root).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    /// An untitled document kept for its unsaved text, by its number.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub untitled: Option<u64>,
}
request!(DocOpen, "doc.open", DocInfo);

/// What a document is, at a version.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocInfo {
    pub doc: u64,
    pub path: Option<String>,
    /// Kept for its unsaved text, with no file yet.
    #[serde(default, deserialize_with = "null_default")]
    pub untitled: Option<u64>,
    pub len: usize,
    pub version: u64,
    /// Its line count, once known (a large file's is counted in the
    /// background).
    #[serde(default, deserialize_with = "null_default")]
    pub lines: Option<usize>,
    /// Too large to be held whole: read from disk as it is viewed.
    #[serde(default, deserialize_with = "null_default")]
    pub large: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub modified: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub language: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub syntax: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub comment: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub encoding: String,
    #[serde(default, deserialize_with = "null_default")]
    pub line_ending: String,
    #[serde(default, deserialize_with = "null_default")]
    pub readonly: bool,
    /// Its file is not text: shown, never edited.
    #[serde(default, deserialize_with = "null_default")]
    pub binary: bool,
    /// The file this untitled document is an unsaved copy of, beside it:
    /// restored from recovery after that file changed on disk. Until it is
    /// saved.
    #[serde(default, deserialize_with = "null_default")]
    pub copy_of: Option<String>,
}

/// The text between two byte offsets, and the version it is of.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocText {
    pub doc: u64,
    pub start: usize,
    pub end: usize,
}
request!(DocText, "doc.text", Text);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Text {
    /// The exact bytes: a string when they are UTF-8.
    pub text: crate::model::ot::Text,
    pub version: u64,
}

/// An edit made against version `base`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocEdit {
    pub doc: u64,
    pub base: u64,
    pub ops: Vec<Prim>,
}
request!(DocEdit, "doc.edit", Edited);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Edited {
    pub version: u64,
}

/// Write the document to its file; `force` over a change made on disk.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocSave {
    pub doc: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub force: bool,
}
request!(DocSave, "doc.save", DocInfo);

/// The format the next save writes the document in: a client's buffer's
/// (the editor's encoding and line-ending commands change its buffer's).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocAdoptFormat {
    pub doc: u64,
    /// An encoding's name, as `doc.info` gives it.
    pub encoding: String,
    /// A line ending's name, as `doc.info` gives it.
    pub line_ending: String,
}
request!(DocAdoptFormat, "doc.adopt_format", Empty);

/// Whether a change of the file on disk replaces the document's text while
/// it has no unsaved edits (else the change is reported).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocSetAutoRevert {
    pub doc: u64,
    #[serde(default = "yes", deserialize_with = "null_or_yes")]
    pub on: bool,
}

fn yes() -> bool {
    true
}
request!(DocSetAutoRevert, "doc.set_auto_revert", Empty);

/// Whether the document's file changed on disk since it was loaded or last
/// saved, by the editor's rule.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocChangedOnDisk {
    pub doc: u64,
}
request!(DocChangedOnDisk, "doc.changed_on_disk", ChangedOnDisk);

/// The file's mtime (ms since the epoch) when it changed; none when not.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ChangedOnDisk {
    pub mtime_ms: Option<u64>,
}

/// A client wrote the document's file itself (with sudo): the document is
/// saved, as of the file now.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocSavedExternally {
    pub doc: u64,
}
request!(DocSavedExternally, "doc.saved_externally", DocInfo);

/// A client's own save of the document failed part-way through writing
/// `path`, leaving it at `mtime_ms`: no one else's change.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocTornWrite {
    pub doc: u64,
    pub path: String,
    pub mtime_ms: u64,
}
request!(DocTornWrite, "doc.torn_write", Empty);

/// Replace the document's text, every client's unsaved edits included,
/// with its file's (sent to every client as edits).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocReload {
    pub doc: u64,
    /// Read in this encoding instead of the detected one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub encoding: Option<String>,
}
request!(DocReload, "doc.reload", DocInfo);

/// Stop holding the document; `discard` gives up unsaved edits when no
/// other client holds it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocClose {
    pub doc: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub discard: bool,
}
request!(DocClose, "doc.close", Closed);

/// A document let go: whether it was dropped, and else how many other
/// clients still hold it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Closed {
    pub dropped: bool,
    pub others: usize,
}

// ---- the rest of a workspace's documents ---------------------------------------

/// A new untitled document.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct DocNew {}
request!(DocNew, "doc.new", DocInfo);

/// What a document is now.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocInfoGet {
    pub doc: u64,
}
request!(DocInfoGet, "doc.info", DocInfo);

/// The languages, encodings and line endings a document can be set to.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct DocFormats {}
request!(DocFormats, "doc.formats", Formats);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Formats {
    /// `{language, syntax, name}` each.
    pub languages: Vec<Value>,
    pub encodings: Vec<EncodingName>,
    pub line_endings: Vec<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EncodingName {
    pub name: String,
    pub description: String,
}

/// Change a document's line ending (its text follows), encoding or
/// language (`language`: an id, or null for none).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocSet {
    pub doc: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line_ending: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub encoding: Option<String>,
    /// Absent: unchanged; null: none; a string: that language's id.
    #[serde(
        default,
        deserialize_with = "absent_null_or",
        skip_serializing_if = "Option::is_none"
    )]
    pub language: Option<Option<String>>,
}
request!(DocSet, "doc.set", DocInfo);

/// Lines before and after the byte offset `around`, read at once: at most
/// `bytes` on either side (none: as much as one read returns).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocWindow {
    pub doc: u64,
    pub around: usize,
    #[serde(default = "default_before", deserialize_with = "null_or_before")]
    pub before: usize,
    #[serde(default = "default_after", deserialize_with = "null_or_after")]
    pub after: usize,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub bytes: Option<u64>,
}
// Its lines with where each starts, whether it was cut at either end, and
// the version it is of (see `Doc::window`).
request!(DocWindow, "doc.window", Value);

fn default_before() -> usize {
    100
}

fn default_after() -> usize {
    400
}

/// The next match of `query` from byte offset `from` (or before it).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocSearch {
    pub doc: u64,
    pub query: String,
    pub from: usize,
    #[serde(default, deserialize_with = "null_default")]
    pub backward: bool,
}
request!(DocSearch, "doc.search", Found);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Found {
    pub pos: Option<usize>,
}

/// Where line `line` (0-based) starts.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocLineStart {
    pub doc: u64,
    pub line: usize,
}
// None: the document has no such line.
request!(DocLineStart, "doc.line_start", Found);

/// The documents holding unsaved text no client shows: brought back from
/// recovery when the workspace started, or left by the last client to let
/// them go. A client shows one by opening it (`doc.open`, by its path or
/// its untitled number).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct DocUnshown {}
request!(DocUnshown, "doc.unshown", Unshown);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Unshown {
    pub docs: Vec<UnshownDoc>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct UnshownDoc {
    pub doc: u64,
    /// Its file; none while untitled.
    pub path: Option<String>,
    /// Its number while untitled.
    pub untitled: Option<u64>,
    /// The file it is an unsaved copy of, beside it: that file changed on
    /// disk after this text was kept.
    pub copy_of: Option<String>,
}

/// The byte ranges where the document differs from its saved text (the
/// editor's unsaved-change marks: `TextBuffer::diff_since_saved`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocUnsaved {
    pub doc: u64,
}
request!(DocUnsaved, "doc.unsaved", Unsaved);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Unsaved {
    /// The log version the ranges are of.
    pub version: u64,
    /// `[start, end)` byte ranges, ascending.
    pub ranges: Vec<[usize; 2]>,
}

/// The line diff of two documents, in their own bytes (the plugin API's
/// `compareBuffers`, built as the editor builds it:
/// `fresh_core::diff::compare`); each side's version is its log version.
/// Refused for a binary or large document.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocCompare {
    pub left: u64,
    pub right: u64,
}
request!(DocCompare, "doc.compare", fresh_core::api::CompareResult);

/// Write the document to the file `path`, which it is then of;
/// `overwrite` a file there.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocSaveAs {
    pub doc: u64,
    pub path: String,
    #[serde(default, deserialize_with = "null_default")]
    pub overwrite: bool,
}
request!(DocSaveAs, "doc.save_as", DocInfo);

// ---- files ------------------------------------------------------------------------

/// A folder's entries (default: the workspace's root).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct FsList {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
}
request!(FsList, "fs.list", Entries);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Entries {
    /// `{name, dir, size, mtime, ignored, ...}` each, folders first.
    pub entries: Vec<Value>,
}

/// What is at `path`: whether it exists, is a folder, its size and mtime.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsStat {
    pub path: String,
}
request!(FsStat, "fs.stat", Value);

/// A file's text.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsRead {
    pub path: String,
}
request!(FsRead, "fs.read", FileText);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FileText {
    pub text: String,
}

/// A file's bytes, as they are (an image a document shows).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsReadBytes {
    pub path: String,
}
request!(FsReadBytes, "fs.read_bytes", FileBytes);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FileBytes {
    /// The bytes, base64.
    pub data64: String,
}

/// Write `text` to the file `path`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsWrite {
    pub path: String,
    pub text: String,
}
request!(FsWrite, "fs.write", Empty);

/// The project's files matching `query`, best first (Quick Open's).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsFind {
    pub query: String,
}
request!(FsFind, "fs.find", Files);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Files {
    pub files: Vec<String>,
}

/// Create the file (or, `dir`, the folder) `path`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsCreate {
    pub path: String,
    #[serde(default, deserialize_with = "null_default")]
    pub dir: bool,
}
request!(FsCreate, "fs.create", Empty);

/// Move `from` to `to`, and its open documents with it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsRename {
    pub from: String,
    pub to: String,
}
request!(FsRename, "fs.rename", Empty);

/// Delete the file or folder `path`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsDelete {
    pub path: String,
}
request!(FsDelete, "fs.delete", Empty);

/// Copy `from` to `to` (a free name near it when `to` is taken).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsCopy {
    pub from: String,
    pub to: String,
}
request!(FsCopy, "fs.copy", Copied);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Copied {
    pub path: String,
}

// ---- diff baselines --------------------------------------------------------

/// A diff baseline of the file at `path`, kept for this client and loaded:
/// `kind` `disk` (the file on disk), `gitRef` (at `git_ref`: `HEAD`, a
/// branch, a commit) or `gitIndex` (git's index). The editor's plugin API's
/// `registerDiffBaseline` for a client that runs the editor's plugins.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselineRegister {
    pub path: String,
    pub kind: String,
    #[serde(default, deserialize_with = "null_default")]
    pub git_ref: Option<String>,
}
request!(BaselineRegister, "baseline.register", BaselineId);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselineId {
    pub baseline: u64,
}

/// A baseline's text loaded again.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselineRefresh {
    pub baseline: u64,
}
request!(BaselineRefresh, "baseline.refresh", Empty);

/// A baseline no longer kept.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselineRelease {
    pub baseline: u64,
}
request!(BaselineRelease, "baseline.release", Empty);

/// Two baselines diffed, `old` against `new`: the line hunks
/// (`fresh_core::api::DiffBaselineResult`, as the plugin API gives them).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselinePair {
    pub old: u64,
    pub new: u64,
}
request!(
    BaselinePair,
    "baseline.pair",
    fresh_core::api::DiffBaselineResult
);

/// Baseline `baseline` diffed against document `doc` as it is now: the
/// line hunks, `revision` the document's version (the plugin API's
/// `diffAgainstBaseline`, as the editor diffs a buffer against one).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselineDiff {
    pub baseline: u64,
    pub doc: u64,
}
request!(
    BaselineDiff,
    "baseline.diff",
    fresh_core::api::DiffBaselineResult
);

/// Lines of baseline `baseline`: each `[start, count]` range of 0-indexed
/// lines, without their line breaks (the plugin API's `getBaselineLines`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BaselineLines {
    pub baseline: u64,
    pub ranges: Vec<(u32, u32)>,
}
request!(BaselineLines, "baseline.lines", Lines);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Lines {
    /// One list per range asked, in order.
    pub lines: Vec<Vec<String>>,
}

// ---- the file explorer's plugin slots ----------------------------------------

/// A namespace of a plugin's file-explorer decorations
/// (`setFileExplorerDecorations`; the namespace scoped by the plugin, as the
/// editor scopes it), replacing the ones it had; none: cleared
/// (`clearFileExplorerDecorations`). Kept for the client by the server.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerDecorations {
    pub namespace: String,
    pub decorations: Option<Vec<crate::view::file_tree::FileExplorerDecoration>>,
}
request!(ExplorerDecorations, "explorer.decorations", Empty);

/// A namespace of a plugin's file-explorer slot overrides
/// (`setFileExplorerSlots`), replacing the ones it had; none: cleared
/// (`clearFileExplorerSlots`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerSlots {
    pub namespace: String,
    pub slots: Option<Vec<fresh_core::file_explorer::FileExplorerSlotEntry>>,
}
request!(ExplorerSlots, "explorer.slots", Empty);

/// The client's explorer rows to resolve, in theme `theme`, with the files
/// that hold unsaved changes (a folder holding one is marked too).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerRows {
    pub theme: String,
    pub rows: Vec<ExplorerRow>,
    pub unsaved: Vec<String>,
}
request!(ExplorerRows, "explorer.rows", ExplorerRowSlots);

/// A row of the explorer: its path and what it is.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerRow {
    pub path: String,
    pub dir: bool,
    /// A folder drawn open.
    pub expanded: bool,
    pub symlink: bool,
    pub hidden: bool,
}

/// Each row's slots, in the order asked.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerRowSlots {
    pub rows: Vec<ExplorerRowSlot>,
}

/// A row's slots: the leading one (before its name), the trailing one (a
/// badge after it) with its tooltip, and its name's colour. Colours are
/// `#rrggbb`, in the theme asked; none is the row's own.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerRowSlot {
    pub leading: Option<ExplorerSlotText>,
    pub trailing: Option<ExplorerSlotText>,
    pub tooltip: Option<ExplorerTooltip>,
    pub name: Option<String>,
}

/// A slot's text, its colour and the columns it takes.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerSlotText {
    pub text: String,
    pub fg: Option<String>,
    pub width: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ExplorerTooltip {
    pub title: String,
    pub lines: Vec<String>,
}

// ---- plugin staging directories ----------------------------------------------

/// A staging directory for a plugin (`scratchCreate`): made by the editor's
/// own store, in the server's configuration folder, and named by an opaque
/// token (none: it could not be made).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ScratchCreate {
    pub label: String,
}
request!(ScratchCreate, "scratch.create", ScratchToken);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ScratchToken {
    pub token: Option<String>,
    /// The directory it names (`scratchPath`).
    pub path: Option<String>,
}

/// A staging directory let go and removed (`scratchDiscard`): false for a
/// token that names none.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ScratchDiscard {
    pub token: String,
}
request!(ScratchDiscard, "scratch.discard", Discarded);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Discarded {
    pub discarded: bool,
}

// ---- diff streams --------------------------------------------------------------

/// The old and new line numbers of each line of a unified-diff stream,
/// derived from its `@@` headers as the editor numbers a buffer's diff
/// gutter (`setBufferDiffGutter`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DiffGutter {
    pub text: String,
}
request!(DiffGutter, "diff.gutter", DiffGutterRows);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DiffGutterRows {
    /// Each line's gutter text, the old and new numbers right-aligned (a
    /// side with none blank), as the editor draws it.
    pub numbers: Vec<String>,
    /// The gutter's width in columns.
    pub width: usize,
}

// ---- composite buffers ---------------------------------------------------------

/// A composite buffer the server lays out for this client: the editor's
/// `createCompositeBuffer` (its options as the plugin API takes them, read
/// by the editor's own type), over `sources`, one per `options.sources` in
/// order. The alignment, the cursor and every move of it are the editor's
/// (`app::composite_nav`), and so is the layout of the rows a frame sends.
/// A client's composites go when it does.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeCreate {
    pub options: fresh_core::api::CreateCompositeBufferOptions,
    pub sources: Vec<CompositeSource>,
}
request!(CompositeCreate, "composite.create", CompositeId);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeId {
    pub composite: u64,
}

/// Where a composite's pane reads its text, as the editor's composite reads
/// its source buffer's: a document of the client's workspace (`doc`), as
/// it is whenever a frame is made; or a buffer of the client's own
/// (`text`), whose text it sends again whenever it changes
/// (`composite.source`).
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CompositeSource {
    Doc(u64),
    Text(String),
}

/// Pane `pane` of composite `composite` reads `text` now: its source, a
/// buffer of the client's own, changed. Its rows stay aligned as they were
/// (the editor's composite re-aligns only when asked:
/// `composite.align`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeSourceText {
    pub composite: u64,
    pub pane: usize,
    pub text: String,
}
request!(CompositeSourceText, "composite.source", Empty);

/// Composite `composite` aligned again by `hunks` over its sources' lines
/// as they are now (`updateCompositeAlignment`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeAlign {
    pub composite: u64,
    pub hunks: Vec<fresh_core::api::CompositeHunk>,
}
request!(CompositeAlign, "composite.align", Empty);

/// Composite `composite` shown in the client's split `split` (each split
/// showing it has a view of its own, as the editor keeps one per split),
/// `width` × `height` cells (its header row included; none: as that split
/// last showed it), after `act` (none: as it is): its frame.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeView {
    pub composite: u64,
    pub split: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub width: Option<u16>,
    #[serde(default, deserialize_with = "null_default")]
    pub height: Option<u16>,
    #[serde(default, deserialize_with = "null_default")]
    pub act: Option<CompositeAct>,
}
request!(CompositeView, "composite.view", CompositeFrame);

/// What is done to a composite view before its frame is made.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum CompositeAct {
    /// A key pressed in it (as `keymap.get` names keys), resolved as the
    /// editor resolves a key in a composite buffer: its pane switch and
    /// scroll keys, then the keymap's `compositeBuffer` context. A key its
    /// buffer's mode binds is the client's, which runs the mode first.
    Key { key: String },
    /// An editor action by name (`move_down`, `composite_next_hunk`,
    /// `copy`, …): one a composite does not handle is refused.
    Action { action: String },
    /// A press at column `x`, row `row` of the composite (its header row
    /// is row 0, where a press does nothing).
    Click { x: u16, row: u16 },
    /// Scrolled `delta` rows (down when positive).
    Scroll { delta: i64 },
    /// The cursor on the row showing line `line` (0-indexed) of pane
    /// `pane` (`setCompositeCursorLine`).
    Line { pane: usize, line: usize },
}

/// A composite view as drawn: where it is scrolled to, its cursor and the
/// rows on screen.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct CompositeFrame {
    /// Rows in all.
    pub rows: usize,
    pub scroll_row: usize,
    pub cursor_row: usize,
    /// The cursor's column (graphemes) in the focused pane's line.
    pub cursor_column: usize,
    pub focused_pane: usize,
    /// Each pane: its label, its width (gutter included) and its first
    /// column shown (scrolled sideways).
    pub panes: Vec<CompositePane>,
    /// The columns between two panes (a separator: 1).
    pub separator_width: u16,
    /// The gutter's width in each pane.
    pub gutter_width: u16,
    /// The rows on screen, from `scroll_row`.
    pub visible: Vec<CompositeRow>,
    /// The focused pane and the 0-indexed line each pane shows on the
    /// cursor's row, resolved to the nearest row with a line
    /// (`getCompositeCursorInfo`).
    pub cursor_lines: Vec<Option<usize>>,
    /// The act's outcome: whether the composite took the key or action
    /// (`false`: the client's keymap has it).
    pub consumed: bool,
    /// A key the composite's context binds to an action it does not do
    /// itself: the action, for the client to run.
    pub action: Option<KeyBinding>,
    /// `copy`: the selected rows' text of the focused pane.
    pub copied: Option<String>,
    /// A hunk jump found no hunk that way.
    pub no_hunk: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositePane {
    pub label: String,
    pub width: u16,
    pub left_column: usize,
}

/// A row on screen: its kind (`context`, `deletion`, `addition`,
/// `modification`, `hunk_header`), each pane's line (none: a padding row
/// there), each pane's text as the editor lays it out (none: a padding
/// row, or a line its source no longer has), and the focused pane's
/// selected columns on it (`end` none: to the line's end).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeRow {
    pub kind: String,
    pub lines: Vec<Option<usize>>,
    pub cells: Vec<Option<CompositeLine>>,
    pub selection: Option<(usize, Option<usize>)>,
}

/// A pane's line on a row, from the pane's first column shown, laid out
/// by the editor's composite renderer (`view::composite_view::pane_row`):
/// its cells, then `pad` blank columns to the pane's edge, the cursor's
/// drawn `pad_cursor` columns into them when it is past the text.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeLine {
    pub cells: Vec<CompositeCell>,
    pub pad: usize,
    pub pad_cursor: Option<usize>,
}

/// A cell of a pane's line: its text (a character, with any zero-width
/// ones after it), the columns it takes, the UTF-16 index in the line of
/// the source character it shows (a tab's spaces all show the tab; none:
/// one with no source character), and whether it is a changed character,
/// selected, or the cursor's (drawn where the split has the focus).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeCell {
    pub text: String,
    pub width: usize,
    pub at: Option<usize>,
    pub changed: bool,
    pub selected: bool,
    pub cursor: bool,
}

/// A composite let go.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CompositeClose {
    pub composite: u64,
}
request!(CompositeClose, "composite.close", Empty);

// ---- widget panels -----------------------------------------------------------

/// A plugin widget panel the server lays out for this client: the editor's
/// `mountWidgetPanel`, for a client that runs the editor's plugins. The
/// panel is `width` × `height` cells, drawn in theme `theme` (a key
/// `theme.list` names). Panels are the client's own: `plugin` and `panel`
/// name one among the client's, as the plugin API's ids do.
///
/// `place` says what the panel is, and so how the editor describes it:
/// `"pane"` (the default) a panel mounted into a pane (`mountWidgetPanel`),
/// `"section"` the body of a sidebar section (`mountSidebarSection`),
/// `"toolbar"` a prompt's toolbar (`setPromptToolbar`), `"floating"` a
/// floating panel (`mountFloatingWidget`: centred, docked or anchored, as
/// `floating` says; its box is `width` × `height` cells of the client's
/// page, where the panel is placed as the editor places it in its frame). A
/// place the server does not host is refused.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetMount {
    pub plugin: String,
    pub panel: u64,
    pub spec: fresh_core::api::WidgetSpec,
    #[serde(default, deserialize_with = "null_default")]
    pub options: fresh_core::api::WidgetPanelOptions,
    pub width: u16,
    pub height: u16,
    pub theme: String,
    #[serde(default, deserialize_with = "null_default")]
    pub place: String,
    /// For a floating panel: the rest of `mountFloatingWidget`'s arguments.
    #[serde(default)]
    pub floating: Option<WidgetFloat>,
    /// For a pane's panel: the column its buffer is composed into
    /// (`setLayoutHints`' `composeWidth`; none: the whole pane).
    #[serde(default)]
    pub compose: Option<u16>,
}
request!(WidgetMount, "widget.mount", WidgetFrame);

/// A floating panel's mount (`mountFloatingWidget`'s arguments after the
/// spec): its size as a share of the page, docked at the left instead of
/// centred, the `▸` focus marker's gutter, its title and `[×]`, mounted
/// without the keyboard, its plugin mode, and how its labels align
/// (`"left"`, `"right"`).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WidgetFloat {
    pub width_pct: u8,
    pub height_pct: u8,
    #[serde(default)]
    pub dock: bool,
    #[serde(default)]
    pub focus_marker: bool,
    #[serde(default)]
    pub title: Option<String>,
    #[serde(default)]
    pub closable: bool,
    #[serde(default)]
    pub start_blurred: bool,
    #[serde(default)]
    pub mode: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub label_align: fresh_core::api::LabelAlign,
}

/// A floating panel moved or restyled (`floatingPanelControl`), as the
/// editor applies its op (`control`, a field of its own: a request's `op`
/// is its operation's name): `"dock"`, `"center"`, `"anchor"` (`arg` the cell
/// `y << 16 | x` of the page), `"focus"`, `"blur"`, `"fullscreen"`,
/// `"fill"`, `"frameless"` (`arg` non-zero: on). Other ops are the client's
/// (the dock's width is its column's) or refused.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetFloating {
    pub plugin: String,
    pub panel: u64,
    pub control: String,
    #[serde(default)]
    pub arg: f64,
}
request!(WidgetFloating, "widget.floating", WidgetFrame);

/// A mounted panel's spec replaced (`updateWidgetPanel`): its widgets'
/// state carried over by key.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetUpdate {
    pub plugin: String,
    pub panel: u64,
    pub spec: fresh_core::api::WidgetSpec,
}
request!(WidgetUpdate, "widget.update", WidgetFrame);

/// A panel no longer shown (`unmountWidgetPanel`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetUnmount {
    pub plugin: String,
    pub panel: u64,
}
request!(WidgetUnmount, "widget.unmount", Empty);

/// A change to a mounted panel's state (`widgetMutate`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetMutate {
    pub plugin: String,
    pub panel: u64,
    pub mutation: fresh_core::api::WidgetMutation,
}
request!(WidgetMutate, "widget.mutate", WidgetFrame);

/// An action on a mounted panel's focused widget (`widgetCommand`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetCommand {
    pub plugin: String,
    pub panel: u64,
    pub action: fresh_core::api::WidgetAction,
}
request!(WidgetCommand, "widget.command", WidgetFrame);

/// A panel's box changed size.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetResize {
    pub plugin: String,
    pub panel: u64,
    pub width: u16,
    pub height: u16,
    /// For a pane's panel: its buffer's compose column, as at mount.
    #[serde(default)]
    pub compose: Option<u16>,
}
request!(WidgetResize, "widget.resize", WidgetFrame);

/// A panel drawn again because what is moving in it owes a frame
/// (`WidgetFrame::wake`): a move preview typing, a board card's gaps.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetTick {
    pub plugin: String,
    pub panel: u64,
}
request!(WidgetTick, "widget.tick", WidgetFrame);

/// Every panel of this client drawn in theme `theme` from now on; their
/// frames, each with its panel.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetTheme {
    pub theme: String,
}
request!(WidgetTheme, "widget.theme", WidgetFrames);

/// A pointer event on a panel, at a cell of its box.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetPointer {
    pub plugin: String,
    pub panel: u64,
    pub input: PointerInput,
}
request!(WidgetPointer, "widget.pointer", WidgetFrame);

/// What the pointer did, at cell (`x`, `y`) of the panel's box.
/// `button` ("left", "right", "middle") for a press or release; `clicks`
/// for a press (2 for the second of a double); `delta` (notches, positive
/// down or right) and `axis` ("vertical", "horizontal") for a wheel.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct PointerInput {
    /// "press", "release", "move" or "wheel".
    pub kind: String,
    pub x: i32,
    pub y: i32,
    #[serde(default, deserialize_with = "null_default")]
    pub button: String,
    #[serde(default, deserialize_with = "null_default")]
    pub clicks: u8,
    #[serde(default, deserialize_with = "null_default")]
    pub delta: i32,
    #[serde(default, deserialize_with = "null_default")]
    pub axis: String,
    #[serde(default, deserialize_with = "null_default")]
    pub ctrl: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub alt: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub shift: bool,
}

/// A key on a panel that holds the keyboard, in the editor's key notation
/// (`Down`, `S-Tab`, `C-c`, `a`: one key; the server holds a chord's keys
/// as they come). `mode`: the plugin mode of the buffer the panel is
/// mounted into ("" for none), as `widget.mode` defined it: a key the
/// focused control leaves, a shortcut, and the keys of a chord are the
/// mode's, resolved by the editor's keymap (`WidgetFrame::action`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetKey {
    pub plugin: String,
    pub panel: u64,
    pub key: String,
    #[serde(default, deserialize_with = "null_default")]
    pub mode: String,
    /// The character the key typed, as the client's keyboard gave it (a
    /// capital, `!` for Shift+1), when it typed one; empty otherwise. The
    /// widgets get it as the terminal reports a typed key: that character,
    /// with the key's modifiers.
    #[serde(default, deserialize_with = "null_default")]
    pub text: String,
}
request!(WidgetKey, "widget.key", WidgetFrame);

/// A plugin mode the client's panels resolve their keys against
/// (`defineMode`), in place of one of the same name: each binding's key (a
/// chord's keys with spaces between) and the command it runs; the keys
/// that are dialog-wide shortcuts; the keys bound only while one of the
/// named controls has the focus.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WidgetMode {
    pub name: String,
    pub bindings: Vec<(String, String)>,
    #[serde(default, deserialize_with = "null_default")]
    pub shortcuts: Vec<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub scoped: Vec<(String, Vec<String>)>,
    #[serde(default, deserialize_with = "null_default")]
    pub inherit_normal_bindings: bool,
}
request!(WidgetMode, "widget.mode", Empty);

/// Text into the panel's focused field: typed, or pasted (the answer to
/// `WidgetFrame::paste`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetText {
    pub plugin: String,
    pub panel: u64,
    pub text: String,
}
request!(WidgetText, "widget.text", WidgetFrame);

/// The control under `key` activated by name, focused or not: a plugin's
/// own shortcut for a toolbar control (`toggleOverlayToolbarWidget`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetToggle {
    pub plugin: String,
    pub panel: u64,
    pub key: String,
}
request!(WidgetToggle, "widget.toggle", WidgetFrame);

/// A sidebar section or a floating panel takes the keyboard (`focused`) or
/// gives it up: the editor's `focus` and `blur` of one (a press on it, the
/// keyboard leaving it), each told to its plugin as a `focus` or `blur`
/// event when it changes anything.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetFocus {
    pub plugin: String,
    pub panel: u64,
    pub focused: bool,
}
request!(WidgetFocus, "widget.focus", WidgetFrame);

/// A sidebar section closed by its user (its `×`, or the buffer it is
/// about closing): its plugin hears `cancel`, and the panel goes
/// (`WidgetFrame::closed`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetClose {
    pub plugin: String,
    pub panel: u64,
}
request!(WidgetClose, "widget.close", WidgetFrame);

/// Where the caret of a page's buffer is (`mountWidgetPanel` with `page`):
/// the buffer holds the page's rows (`WidgetFrame::mirror`), its caret is
/// moved by the client's own motions, and the page's reader follows it as
/// the editor's follows its mirror buffer's caret: `at` is `[row, byte in
/// the row]`, `anchor` the other end of a selection (none: no selection).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WidgetRead {
    pub plugin: String,
    pub panel: u64,
    pub at: [u32; 2],
    #[serde(default)]
    pub anchor: Option<[u32; 2]>,
}
request!(WidgetRead, "widget.read", WidgetFrame);

/// Where a page's reader moved (a Tab onto a control, a press on the page,
/// a sweep across it): its buffer's caret goes there, `[row, byte in the
/// row]` of the rows last sent, extending the selection when `extend`.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WidgetReader {
    pub at: [u32; 2],
    #[serde(default)]
    pub extend: bool,
}

/// A panel as drawn, and what drawing it did: the events its plugin hears
/// (the plugin API's `widget_event` hook), in order.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WidgetFrame {
    pub plugin: String,
    pub panel: u64,
    /// One row per line of the box, each a run of cells in one style.
    pub rows: Vec<Vec<WidgetRun>>,
    /// The caret: `[x, y]` in the box, when a focused field shows one.
    pub cursor: Option<[u16; 2]>,
    /// The widget the panel's focus is on ("" for none): the plugin API's
    /// `getPanelFocusKey`.
    pub focus_key: String,
    pub events: Vec<WidgetEventOut>,
    /// Text a copy put on the clipboard.
    pub clipboard: Option<String>,
    /// A paste was asked for: the client sends its clipboard's text as
    /// `widget.text`.
    pub paste: bool,
    /// For `widget.key`: the panel took the key.
    pub consumed: bool,
    /// For `widget.key`: the command the panel's plugin mode bound the key
    /// (or the chord it ended) to, which the client runs — the plugin's
    /// handler of that name, else the editor's action.
    #[serde(default)]
    pub action: Option<String>,
    /// The keys of a chord of the panel's mode typed so far, as the editor
    /// shows keys ("" for none): the next key goes on with it.
    #[serde(default)]
    pub chord: String,
    /// A press on the box that no widget took (`[x, y]`): the panel's own
    /// surface was pressed.
    pub pressed: Option<[u16; 2]>,
    /// A sidebar section took the keyboard (`true`: a press on it) or gave
    /// it up (`false`: its Esc, a key it passed on): the client moves its
    /// focus to match.
    #[serde(default)]
    pub keyboard: Option<bool>,
    /// The panel is gone (a section closed): the client draws it no more.
    #[serde(default)]
    pub closed: bool,
    /// Something in the panel is moving (a move preview typing, a board
    /// card's gaps opening and closing): in this many ms it owes its next
    /// frame, which the client asks for with `widget.tick`.
    #[serde(default)]
    pub wake: Option<u32>,
    /// For a floating panel: where its box (`rows`) is in the page it was
    /// laid out in, `[x, y]` in cells. Its pointer is sent in the page's
    /// cells too, so a press outside the box is the panel's to answer (an
    /// anchored popup closes; a centred one swallows it).
    #[serde(default)]
    pub at: Option<[u16; 2]>,
    /// For a floating panel: what is behind it recedes (a centred panel is
    /// modal, as the editor dims behind it).
    #[serde(default)]
    pub scrim: bool,
    /// For a page: its rows as text, every row of its content and not only
    /// those its window shows, when they changed since the last frame. They
    /// are its buffer's lines, as the editor mirrors a page into its buffer.
    #[serde(default)]
    pub mirror: Option<Vec<String>>,
    /// For a page: where its reader moved, for its buffer's caret.
    #[serde(default)]
    pub reader: Option<WidgetReader>,
}

/// Every frame `widget.theme` drew.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WidgetFrames {
    pub frames: Vec<WidgetFrame>,
}

/// Cells in one style. Colours are `#rrggbb`; none is the theme's own
/// ground.
#[derive(Debug, Clone, Default, Serialize, Deserialize, PartialEq)]
pub struct WidgetRun {
    pub text: String,
    pub fg: Option<String>,
    pub bg: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub bold: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub dim: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub italic: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub underline: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub reversed: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub strike: bool,
}

/// A `widget_event` for the panel's plugin: the hook's fields.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct WidgetEventOut {
    pub widget_key: String,
    pub event_type: String,
    pub payload: Value,
    pub focus_key: String,
}

// ---- the file browser --------------------------------------------------------

/// The editor's Open File browser, hosted for this client (one at a time; a
/// new one replaces it): a plugin's `pickFile`. It starts in `directory` (a
/// relative one under the workspace's root), else in the folder of `file`
/// (the client's active file), else at the root; `show_hidden` overrides the
/// configuration's `file_browser.show_hidden`. It is `width` by `height`
/// cells, drawn in theme `theme`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BrowseOpen {
    pub width: u16,
    pub height: u16,
    pub theme: String,
    #[serde(default, deserialize_with = "null_default")]
    pub directory: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub file: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub show_hidden: Option<bool>,
}
request!(BrowseOpen, "browse.open", BrowseFrame);

/// The prompt's text, as the client's input holds it now: it filters the
/// listing, and a path typed into it goes where it names.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BrowseText {
    pub text: String,
}
request!(BrowseText, "browse.text", BrowseFrame);

/// A key on the browser's prompt, in the editor's key notation (`Down`,
/// `Enter`, `M-.`), read as the editor's browser reads it: its own keys,
/// then the keymap's prompt context. Text editing is the client's input's.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BrowseKey {
    pub key: String,
}
request!(BrowseKey, "browse.key", BrowseFrame);

/// A pointer event on the browser, at a cell of its box.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BrowsePointer {
    pub input: PointerInput,
}
request!(BrowsePointer, "browse.pointer", BrowseFrame);

/// The browser's box changed size.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BrowseResize {
    pub width: u16,
    pub height: u16,
}
request!(BrowseResize, "browse.resize", BrowseFrame);

/// The browser given up by the client (its prompt closed some other way).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct BrowseClose {}
request!(BrowseClose, "browse.close", Empty);

/// The browser as drawn, and what the step did.
#[derive(Debug, Clone, Default, Serialize, Deserialize, PartialEq)]
pub struct BrowseFrame {
    /// One row per line of the box, each a run of cells in one style.
    pub rows: Vec<Vec<WidgetRun>>,
    /// The prompt's text now (a row clicked, Tab, a directory gone into
    /// change it).
    pub input: String,
    /// The key was the browser's.
    pub consumed: bool,
    /// The file chosen, by its absolute path: the browser is gone.
    pub picked: Option<String>,
    /// The browser is gone: chosen, or given up.
    pub closed: bool,
}

/// Follow `path` on disk (`fs.changed` events) until unwatched.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsWatch {
    pub path: String,
}
request!(FsWatch, "fs.watch", Watching);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Watching {
    pub watch: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FsUnwatch {
    pub watch: u64,
}
request!(FsUnwatch, "fs.unwatch", Empty);

/// Matches of `query` across the project's files, unsaved documents as
/// they are.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SearchProject {
    pub query: String,
    #[serde(default, deserialize_with = "null_default")]
    pub regex: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub case: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub whole: bool,
    #[serde(default = "default_max", deserialize_with = "null_or_max")]
    pub max: usize,
}
// `{matches: [{path, line, col, len, text}], files, truncated,
// unsearched: [{path, why}]}`.
request!(SearchProject, "search.project", Value);

fn default_max() -> usize {
    5000
}

/// Start the editor's project search (a plugin's `beginSearch`) as the
/// client's search `search`: its matches come as `search.found` events
/// (`{search, matches, done, truncated, error}`, each match as the
/// editor's `GrepMatch`, `bufferId` the document's id), the last with
/// `done`. With `doc`, only that document is searched, as it is. Open
/// documents with unsaved edits are searched as they are; `source_doc`'s go
/// first. `max` 0 finds every match.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SearchBegin {
    pub search: u64,
    pub pattern: String,
    #[serde(default, deserialize_with = "null_default")]
    pub fixed: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub case: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub whole: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub max: usize,
    /// Comma-separated globs a file's relative path must match; empty for
    /// every file.
    #[serde(default, deserialize_with = "null_default")]
    pub glob: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub source_doc: Option<u64>,
}
request!(SearchBegin, "search.begin", Empty);

/// Stop the client's search `search`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SearchCancel {
    pub search: u64,
}
request!(SearchCancel, "search.cancel", Empty);

/// Each match of `pattern` (a regex, as a search found it) at `matches`
/// (`[offset, length]`) in document `doc` at log version `version`, its
/// `replacement` template expanded (`$1`, `${name}`, `\n`) by the
/// editor's own expansion: a plugin's `replaceInFile` with `regex`.
/// Refused when the document has moved past `version`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocExpand {
    pub doc: u64,
    pub version: u64,
    pub pattern: String,
    #[serde(default, deserialize_with = "null_default")]
    pub case: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub whole: bool,
    pub matches: Vec<(usize, usize)>,
    pub replacement: String,
}
request!(DocExpand, "doc.expand", Expanded);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Expanded {
    pub texts: Vec<String>,
}

// ---- processes and terminals ---------------------------------------------

/// Run `program` with `args` in `cwd` (default: the workspace's root); its
/// output arrives as `proc.data`, its end as `proc.exit`. With `stdout_to`,
/// its standard output goes to that file instead (written as it comes, so
/// a reader can follow it), as the editor's `runOnTarget` does. With
/// `host`, it runs on the server's own computer whatever host the
/// workspace is on (a plugin's `spawnHostProcess`), in `cwd` there
/// (default: the workspace's root when that is a folder on this computer,
/// else the server's own folder); `stdout_to` is not taken then.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ProcRun {
    pub program: String,
    #[serde(default, deserialize_with = "null_default")]
    pub args: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub stdout_to: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub host: bool,
}
request!(ProcRun, "proc.run", PipeOpened);

/// A picture a program draws (a plugin's `captureProgramImage`): `program`
/// run on the server's own computer, as `proc.run` with `host` runs it, in
/// a terminal no pane shows, `cols` × `rows` cells of `cell` pixels (width,
/// height), and what it draws there with the kitty graphics protocol.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ImageCapture {
    pub program: String,
    #[serde(default, deserialize_with = "null_default")]
    pub args: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    pub cols: u16,
    pub rows: u16,
    pub cell: [u16; 2],
}
request!(ImageCapture, "image.capture", CapturedPicture);

/// What a program drew: the cells it takes, and the picture of them, a PNG
/// of `width` × `height` pixels (the cells at the cell size asked).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CapturedPicture {
    pub cols: u16,
    pub rows: u16,
    pub width: u32,
    pub height: u32,
    /// The PNG, base64.
    pub png64: String,
}

/// A terminal's replay (the output so far, base64) and what it is.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TermAttach {
    pub term: u64,
}
request!(TermAttach, "term.attach", Value);

// ---- language servers ------------------------------------------------------------

/// A language server request: about document `doc` (its `textDocument`
/// filled in, and `position` from byte offset `pos`), or, without `doc`,
/// to `language`'s server. The reply is the server's, reduced to one shape
/// per method.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LspCall {
    pub method: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub params: Option<Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pos: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub language: Option<String>,
}
request!(LspCall, "lsp.call", Value);

/// Each language's server state.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct LspStatus {}
request!(LspStatus, "lsp.status", Value);

/// Start `language`'s server again.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LspRestart {
    pub language: String,
}
request!(LspRestart, "lsp.restart", Value);

/// Stop `language`'s server until restarted.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LspStop {
    pub language: String,
}
request!(LspStop, "lsp.stop", Value);

// ---- workspaces, machines, folders, looks ------------------------------------

/// The workspace was looked at: what it asked of the user is seen.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WorkspaceSeen {}
request!(WorkspaceSeen, "workspace.seen", Empty);

/// Close workspace `workspace`: its terminals and agents stop; `discard`
/// its unsaved documents; `remove_worktree` the worktree made for it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkspaceClose {
    pub workspace: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub discard: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub remove_worktree: bool,
}
request!(WorkspaceClose, "workspace.close", Empty);

/// Every workspace (started or asleep) and the dock's folders: what
/// `hello` gives a client, for one that says no hello (the editor's
/// plugins).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct WorkspaceList {}
request!(WorkspaceList, "workspace.list", Value);

/// Open a workspace that could not be opened again (its host unreachable,
/// say) once more.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkspaceRetry {
    pub workspace: u64,
}
request!(WorkspaceRetry, "workspace.retry", Value);

/// Change what the user gave a workspace: its name (null: none), dock
/// folder, pin.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkspaceSet {
    pub workspace: u64,
    /// Absent: unchanged; null: none.
    #[serde(
        default,
        deserialize_with = "absent_null_or",
        skip_serializing_if = "Option::is_none"
    )]
    pub name: Option<Option<String>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub folder: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pinned: Option<bool>,
}
request!(WorkspaceSet, "workspace.set", Value);

/// The host's load (CPU, memory), for a skin's readouts.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct HostStats {}
request!(HostStats, "host.stats", Value);

/// The machines the user declared, and those found in the SSH config.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct MachineList {}
request!(MachineList, "machine.list", Machines);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Machines {
    pub machines: Vec<Value>,
}

/// Declare a machine (`{name, host}`, as `machine.list` gives them).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MachineAdd {
    #[serde(flatten)]
    pub machine: Value,
}
request!(MachineAdd, "machine.add", Machines);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MachineRemove {
    pub name: String,
}
request!(MachineRemove, "machine.remove", Machines);

/// What git says of the folder `path` on `host` (its repository, branches).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct MachineGit {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub host: Option<crate::workspace_server::host::authority::HostSpec>,
    #[serde(default, deserialize_with = "null_default")]
    pub path: String,
}
request!(MachineGit, "machine.git", Value);

/// The folders in `path` on `host`, to choose a workspace's.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct MachineBrowse {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub host: Option<crate::workspace_server::host::authority::HostSpec>,
    #[serde(default, deserialize_with = "null_default")]
    pub path: String,
}
request!(MachineBrowse, "machine.browse", Value);

/// Agent sessions run outside the editor on `host`, to import.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct AgentsScan {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub host: Option<crate::workspace_server::host::authority::HostSpec>,
}
request!(AgentsScan, "agents.scan", Value);

/// A dock folder: created at `path` (its parents too).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FolderCreate {
    pub path: String,
}
request!(FolderCreate, "folder.create", Value);

/// A dock folder renamed (or moved) from `from` to `to`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FolderRename {
    pub from: String,
    pub to: String,
}
request!(FolderRename, "folder.rename", Value);

/// A dock folder deleted; its workspaces move to its parent.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FolderDelete {
    pub path: String,
}
request!(FolderDelete, "folder.delete", Value);

/// Every skin's header.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct SkinList {}
request!(SkinList, "skin.list", Value);

/// Every theme's key and name.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ThemeList {}
request!(ThemeList, "theme.list", Value);

/// One theme, resolved, in the theme file format.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ThemeGet {
    pub key: String,
}
request!(ThemeGet, "theme.get", Value);

// ---- events ----------------------------------------------------------------

/// An edit sequenced into a document's log, sent to every client holding
/// it — the client that made it takes it as the acknowledgement.
#[derive(Debug, Clone, Deserialize)]
pub struct DocOps {
    pub doc: u64,
    /// The version the edit produced.
    pub version: u64,
    /// Who made it: a client id, or 0 for the server following the file on
    /// disk.
    pub client: u64,
    pub ops: Vec<Prim>,
}

/// Output of a pipe.
#[derive(Debug, Clone, Deserialize)]
pub struct ProcData {
    pub proc: u64,
    /// `out` or `err`.
    pub stream: String,
    /// Base64.
    pub data: String,
}

/// A process ended; `code` is none when a signal ended it.
#[derive(Debug, Clone, Deserialize)]
pub struct ProcExit {
    pub proc: u64,
    pub code: Option<i32>,
}

/// Terminal output: base64 bytes at stream offset `at`.
#[derive(Debug, Clone, Deserialize)]
pub struct TermData {
    pub term: u64,
    pub at: u64,
    pub data: String,
}

/// What an event is about, for routing it to whoever follows that.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Route {
    Proc(u64),
    Term(u64),
    Doc(u64),
}

/// An event, as far as a Rust client reads it.
#[derive(Debug, Clone)]
pub enum Event {
    DocOps(DocOps),
    ProcData(ProcData),
    ProcExit(ProcExit),
    TermData(TermData),
    TermExit {
        term: u64,
    },
    /// Anything else, as it came.
    Other(Value),
}

impl Event {
    /// Read an event from its JSON; one of an unknown kind, or one that does
    /// not read as its kind, stays as it came.
    pub fn parse(v: Value) -> Event {
        fn read<T: DeserializeOwned>(v: &Value) -> Option<T> {
            serde_json::from_value(v.clone()).ok()
        }
        let parsed = match v.get("ev").and_then(Value::as_str) {
            Some("doc.ops") => read(&v).map(Event::DocOps),
            Some("proc.data") => read(&v).map(Event::ProcData),
            Some("proc.exit") => read(&v).map(Event::ProcExit),
            Some("term.data") => read(&v).map(Event::TermData),
            Some("term.exit") => v
                .get("term")
                .and_then(Value::as_u64)
                .map(|term| Event::TermExit { term }),
            _ => None,
        };
        parsed.unwrap_or(Event::Other(v))
    }

    /// The pipe, terminal or document it is about.
    pub fn route(&self) -> Option<Route> {
        match self {
            Event::DocOps(o) => Some(Route::Doc(o.doc)),
            Event::ProcData(d) => Some(Route::Proc(d.proc)),
            Event::ProcExit(e) => Some(Route::Proc(e.proc)),
            Event::TermData(d) => Some(Route::Term(d.term)),
            Event::TermExit { term } => Some(Route::Term(*term)),
            Event::Other(v) => {
                let id = |k: &str| v.get(k).and_then(Value::as_u64);
                match v.get("ev").and_then(Value::as_str)? {
                    e if e.starts_with("doc.") => id("doc").map(Route::Doc),
                    e if e.starts_with("term.") => id("term").map(Route::Term),
                    _ => None,
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn requests_read_what_a_client_sends_absent_null_or_set() {
        let set: WorkspaceSet = serde_json::from_value(json!({
            "op": "workspace.set", "client": 3, "workspace": 1, "name": null
        }))
        .unwrap();
        assert_eq!(set.name, Some(None), "null clears the name");
        assert_eq!(set.folder, None);
        let set: WorkspaceSet =
            serde_json::from_value(json!({"workspace": 1, "name": "w"})).unwrap();
        assert_eq!(set.name, Some(Some("w".to_string())));
        let set: WorkspaceSet = serde_json::from_value(json!({"workspace": 1})).unwrap();
        assert_eq!(set.name, None, "absent leaves it");

        // A null option reads as its default, as an absent one.
        let search: SearchProject = serde_json::from_value(json!({
            "query": "x", "regex": null, "case": true, "max": null
        }))
        .unwrap();
        assert!(!search.regex && search.case && !search.whole);
        assert_eq!(search.max, 5000);
        let term: TermOpen = serde_json::from_value(json!({"rows": null})).unwrap();
        assert_eq!((term.cols, term.rows), (80, 24));

        let lang: DocSet = serde_json::from_value(json!({"doc": 2, "language": null})).unwrap();
        assert_eq!(lang.language, Some(None));
    }

    use super::*;
    use serde_json::json;

    #[test]
    fn events_read_as_the_server_sends_them() {
        let e = Event::parse(json!({
            "ev": "doc.ops", "doc": 7, "version": 42, "client": 3,
            "ops": [{"t": "ins", "pos": 1, "text": "x", "nl": 0}, {"t": "del", "pos": 0, "len": 1, "nl": 0}],
            "len": 10, "lines": 1, "modified": true,
        }));
        let Event::DocOps(o) = &e else {
            panic!("{e:?}")
        };
        assert_eq!(o.version, 42);
        assert_eq!(
            o.ops,
            [
                Prim::Ins {
                    pos: 1,
                    text: "x".into()
                },
                Prim::Del { pos: 0, len: 1 }
            ]
        );
        assert_eq!(e.route(), Some(Route::Doc(7)));
        let saved = Event::parse(json!({"ev": "doc.saved", "doc": 7, "info": {}}));
        assert_eq!(saved.route(), Some(Route::Doc(7)));
        let other = Event::parse(json!({"ev": "workspace.status", "workspace": 1}));
        assert_eq!(other.route(), None);
    }

    #[test]
    fn requests_travel_with_their_op() {
        let edit = DocEdit {
            doc: 1,
            base: 4,
            ops: vec![Prim::Ins {
                pos: 0,
                text: "a".into(),
            }],
        };
        assert_eq!(DocEdit::OP, "doc.edit");
        assert_eq!(
            serde_json::to_value(&edit).unwrap(),
            json!({"doc": 1, "base": 4, "ops": [{"t": "ins", "pos": 0, "text": "a"}]})
        );
    }
}
