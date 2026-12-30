//! Requests, replies and events, typed.
//!
//! A request travels as `POST /api` with a JSON object: its operation name
//! (`op`), the client making it (`client`, absent for [`Hello`]), the
//! workspace it is about (`workspace`: the workspace's `stable_id`, a
//! [`WindowId`]; a client's per-window handle stamps it, see
//! [`super::client::Client::in_workspace`]) and its fields. The server
//! keeps no record of which workspace a client looks at: it routes each
//! request by the workspace it names. The reply is `{"ok": <reply>}` or `{"error": {"code", "message"}}`
//! ([`ErrorReply`]). Events arrive on the client's Server-Sent Events stream,
//! each a JSON object naming itself in `ev`.
//!
//! Only what a Rust client uses is typed here; the server answers every
//! operation in its README the same way, and unknown fields are ignored in
//! both directions, so either side can grow.

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;

use super::TS;
use crate::model::ot::Prim;
pub use fresh_core::WindowId;

/// A request: its operation name and the type of its reply.
pub trait Request: Serialize {
    const OP: &'static str;
    type Reply: DeserializeOwned;
}

/// An error reply. `code` is stable and meant for programs; `message` is
/// for people.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ErrorReply {
    pub code: String,
    pub message: String,
    /// The kind of the filesystem's error, when one is why it failed
    /// (its name, as `fs.call`'s failures carry it): finer than `code`, for
    /// a client that acts on it (a move across devices is copied instead).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub io: Option<String>,
    /// `sudo_required`: the save the server staged for writing with sudo,
    /// whose temp file the client now owns.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub sudo: Option<SudoStaged>,
    /// `needs_full_load`: the large file an open would read whole, in an
    /// encoding that cannot be read a piece at a time; opened again with
    /// `full_load` once the user agrees.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub full_load: Option<FullLoad>,
}

/// A large file that is only read whole, in its encoding.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FullLoad {
    pub size: u64,
    /// Its encoding's display name, as `DocInfo` names it.
    pub encoding: String,
}

/// A save the server could not write for lack of permission
/// (`sudo_required`): the new content is in the temp file at `temp`, to be
/// written to `dest` with sudo, restoring `owner` (uid, gid) and `mode`
/// when known. The client that asked owns the temp file from then on: it
/// deletes it (`fs.call`) whether or not it writes it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
pub struct SudoStaged {
    pub temp: fresh_editor_core::model::host_path::HostPathBuf,
    pub dest: fresh_editor_core::model::host_path::HostPathBuf,
    pub owner: Option<(u32, u32)>,
    pub mode: Option<u32>,
}

/// A reply with nothing in it.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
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

/// A field that is absent (unchanged: `None`), `null` (cleared:
/// `Some(None)`) or a value (`Some(Some(v))`).
fn absent_null_or<'de, D, T>(d: D) -> Result<Option<Option<T>>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de>,
{
    Option::<T>::deserialize(d).map(Some)
}

/// Every request type's operation: its name, its reply, and the flags that
/// apply (`ordered`, `runs`: see [`Operation`]), declared once, in the
/// table at the end of this file.
macro_rules! requests {
    ($($(#[$doc:meta])* $t:ident = $op:literal -> $reply:ty $(, $flag:ident)*;)*) => {
        $(
            $(#[$doc])*
            impl Request for $t {
                const OP: &'static str = $op;
                type Reply = $reply;
            }
        )*
        /// Every operation, as [`requests!`] declares it.
        pub const OPERATIONS: &[Operation] = &[
            $(Operation { name: $op, $($flag: true,)* ..Operation::PLAIN },)*
        ];

        /// Every reply type, for the web client's wire types
        /// ([`super::wire_types`]).
        #[cfg(feature = "ts")]
        pub fn visit_replies(v: &mut impl ts_rs::TypeVisitor) {
            $(v.visit::<$reply>();)*
        }
    };
}

/// An operation, and how it is carried.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Operation {
    pub name: &'static str,
    /// It changes documents, files or the configuration: a client sends
    /// its own one at a time, each once the one before it is answered, so
    /// the server applies them in the order made (an edit and the save
    /// after it, a close and the reopen after it). `hello` gives every
    /// client the list ([`ordered`]).
    pub ordered: bool,
    /// It runs a program (a process, a terminal's, a language server): a
    /// restricted workspace refuses it until the user trusts it.
    pub runs: bool,
}

impl Operation {
    const PLAIN: Operation = Operation {
        name: "",
        ordered: false,
        runs: false,
    };
}

/// Operation `name`; none when there is no such operation.
pub fn operation(name: &str) -> Option<&'static Operation> {
    OPERATIONS.iter().find(|o| o.name == name)
}

/// The operations sent in order ([`Operation::ordered`]).
pub fn ordered() -> Vec<&'static str> {
    OPERATIONS
        .iter()
        .filter(|o| o.ordered)
        .map(|o| o.name)
        .collect()
}

// ---- session ---------------------------------------------------------------

/// Register a client. It works in no workspace until a request of its
/// names one (`workspace`).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct Hello {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct HelloReply {
    pub client: u64,
    /// The operations sent in order ([`ordered`]).
    #[serde(default)]
    pub ordered: Vec<String>,
    /// A remote client watches the session now (a page has its event
    /// stream open): this one attaches to the session it shows rather than
    /// starting it (a second page), so it shows no startup pages
    /// (`editor.attachLaunch()`). A program that only makes requests, or the
    /// process's own in-process clients, watch nothing; a page reloaded, or
    /// opened once the others are gone, starts the session again.
    #[serde(default)]
    pub attached: bool,
}

/// What a client working in the named workspace starts from: its name,
/// root, host, trust, terminals, language servers and diagnostics so far
/// (the server builds it as JSON, `Workspace::hello`: the web client's own
/// `WorkspaceHello` declares it). An asleep workspace is started.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WorkspaceHello {}

/// Open the folder `root` on the server's machine as a workspace (or give
/// the one already open there).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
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
    /// The id it takes when it is a new workspace: one the server minted
    /// beforehand (`window.mint`) for the window being prepared for it,
    /// which grows into it, as the editor's preparing window does (default:
    /// a new one). A folder open already, or asleep, is that workspace,
    /// with its own id.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<WindowId>,
}

/// A window's id, minted for one being prepared before its workspace is
/// open (`WindowId::generate`, the editor's own minting): the id the
/// workspace takes when it opens (`workspace.open`'s `id`).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WindowMint {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct MintedWindow {
    pub id: WindowId,
}

/// A new worktree's branch (default: `<repo>-N`) and the branch it is cut
/// from (default: the repository's default branch).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct Worktree {
    #[serde(default, deserialize_with = "null_default")]
    pub branch: Option<String>,
    #[serde(default, deserialize_with = "null_default")]
    pub base: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceOpened {
    // The server builds all it sends as JSON (`Workspace::entry`): the web
    // client's own `WorkspaceEntry` declares it.
    #[ts(type = "Json")]
    pub workspace: WorkspaceEntry,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceEntry {
    pub id: WindowId,
    pub root: String,
}

/// A person's answer to the client's workspace's trust question: `level`
/// (default `trusted`: processes, terminals and language servers may run;
/// `restricted`: only what is safe in any folder runs; `blocked`: nothing
/// runs), recorded as the folder's. Every client hears it
/// (`workspace.trust_state`).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WorkspaceTrust {
    /// `trusted`, `restricted` or `blocked`; absent: `trusted`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub level: Option<String>,
    /// Only when nobody has decided about the folder yet: a decision
    /// already recorded (on this computer or by another client) stands. An
    /// editor that trusted its own window sends this, so it cannot undo a
    /// person's Blocked or Restricted for the folder.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub unless_chosen: bool,
    /// The project answered about (a question's `folder`); absent: the
    /// workspace's own.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub folder: Option<String>,
    /// The answer is for every folder without a decision of its own: saved
    /// as the user's default level (`workspace_trust.default_level`).
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub everywhere: bool,
}

/// The person put the trust question off: the folder stays undecided and
/// is not asked about again this session (every client stops asking).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WorkspaceTrustLater {
    /// The project it was about (a question's `folder`); absent: the
    /// workspace's own.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub folder: Option<String>,
}

/// Something the person just did (a command, a click) runs `program`, which
/// needs the project trusted. One nobody has decided about is asked about:
/// every client hears it (`workspace.trust_state`'s `wanted`) and asks.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceTrustAsk {
    pub program: String,
    /// The folder it works in; absent: the workspace's own.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
}

/// The trust of the project a `workspace.trust_ask` is about, now.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceTrustAsked {
    /// `trusted`, `restricted` or `blocked`.
    pub level: String,
}

// ---- the editor's keymap and settings --------------------------------------

/// The keys the editor acts on in a buffer: the active keymap with the
/// user's own bindings over it, as the editor resolves them (for the
/// workspace the client views, whose project config may choose the keymap).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct KeymapGet {}

/// The editor's whole configuration as it resolves it for the workspace the
/// client views (defaults, the user's file, the project's), with the
/// client's session over it as the editor lays its own (the settings its
/// plugins set, `config.set`, and the defaults of the settings fields they
/// declared, `config.declare`), in the shape the plugin API's `getConfig()`
/// gives it, `plugins.<name>.settings` its `getPluginConfig()`.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct ConfigGet {}

/// A plugin's `setSetting(path, value)`: `value` at dot path `path` for the
/// client's session, over the configuration it reads, never written to a
/// file; refused, as the editor refuses it, when that makes no
/// configuration. Answers the configuration as `config.get` now does.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ConfigSet {
    pub path: String,
    pub value: Value,
}

/// A plugin `plugin` declared its settings field `field`: the call
/// (`method`, `defineConfigBoolean` and the like, with its `options`;
/// `order`, the order a map's `value` names its fields in), read as the
/// editor reads it. For the client's session the field's default is laid
/// under `plugins.<plugin>.settings.<field>` when the configuration sets
/// none, and the field is on its Settings' plugin page. Answers the
/// configuration as `config.get` now does.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ConfigDeclare {
    pub plugin: String,
    pub method: String,
    pub field: String,
    pub options: Value,
    #[serde(default)]
    pub order: Vec<String>,
}

/// A plugin `plugin` registered status-bar token `token`, titled `title`
/// (`registerStatusBarElement`), as the editor registers one (refused when
/// a name is empty or the token is taken): the client's Settings offers it
/// for the status bar, as `{plugin:token}`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct StatusRegister {
    pub plugin: String,
    pub token: String,
    pub title: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ResolvedConfig {
    pub config: Value,
}

/// A buffer's indentation as the editor resolves it when it opens one
/// (`BufferSettings::apply_config`: the file's `.editorconfig`, else the
/// configuration for `language`, else the editor's): `path` the file's (none:
/// a buffer of no file), `language` its language id (none: no language).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct ConfigIndentation {
    #[serde(default)]
    pub path: Option<String>,
    #[serde(default)]
    pub language: Option<String>,
}

/// What the editor's Enter reads of a buffer's `language` (none: no
/// language): see [`NewLineConfig`].
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct ConfigNewLine {
    #[serde(default)]
    pub language: Option<String>,
}

/// The editor's own words under `prefix` (`"lsp."`), in its locale (each
/// one it lacks in English), as `t!` finds them: what a client shows where
/// the editor shows those words.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct I18nStrings {
    pub prefix: String,
}

/// The language of a virtual buffer named `name`, as the editor detects it
/// when a plugin makes one: the language of the file the name stands for
/// (`*abc123:src/a.rs*`, a file at a commit, is Rust).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct LanguageOfName {
    pub name: String,
}

/// None when the name stands for no file of a known language. `syntax`:
/// the grammar its text is highlighted with (none for a language only
/// tree-sitter knows).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct NamedLanguage {
    pub language: Option<String>,
    pub syntax: Option<String>,
}

/// `{key: text}`.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct Strings {
    pub strings: std::collections::BTreeMap<String, String>,
    /// Whether the editor's UI runs right to left (an RTL locale, or
    /// `FRESH_UI_DIRECTION=rtl`): the page mirrors its layout.
    #[serde(default)]
    pub rtl: bool,
}

/// What the editor's Enter reads of a language's configuration: whether it
/// auto-indents, the language's own indentation patterns
/// (`languages.<id>.indent`), and its edit rules (`languages.<id>.edit_rules`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct NewLineConfig {
    pub auto_indent: bool,
    // The web client hands these to its WebAssembly module's `new_line`
    // as they are (the module reads them with serde), unread.
    #[ts(type = "Json")]
    pub indent: Option<fresh_core::indent_rules::IndentRulesConfig>,
    #[ts(type = "Json[]")]
    pub edit_rules: Vec<fresh_core::api::EditRule>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Indentation {
    pub tab_size: usize,
    pub use_tabs: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: the editor's keymap.
#[ts(rename = "EditorKeymap")]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: one of the editor's bindings.
#[ts(rename = "EditorBinding")]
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
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct KeysParse {
    pub keys: Vec<String>,
}

/// A binding of `keys` (in any spelling the editor reads: `C-S-p`,
/// `C-x C-s`) to the editor's `action` (`menu_open:File` with its args)
/// added to the configuration's `keybindings` (with `remove`: the user's
/// binding of them to it taken out), written to the user's configuration as
/// the editor's keybinding editor writes one. Every client hears
/// `settings.changed`.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct KeymapBind {
    pub keys: String,
    pub action: String,
    #[serde(default)]
    pub remove: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct PluginsList {
    /// The client was opened on a file rather than as a session: the dock
    /// stays closed (`dock_open`).
    #[serde(default, deserialize_with = "null_default")]
    pub file_launch: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Plugins {
    pub plugins: Vec<PluginSource>,
    /// Why a plugin could not be prepared, one line each.
    pub errors: Vec<String>,
    /// The editor's data folder (`editor.getDataDir()`), where a plugin
    /// keeps state that outlives a session.
    pub data_dir: String,
    /// The user's home folder as the editor resolves it
    /// (`editor.getHomeDir()`; `""`: none).
    #[serde(default)]
    pub home_dir: String,
    /// Whether the dock opens at this launch, as the editor decides it: the
    /// declaring plugin's manifest and setting, and whether the user left
    /// it open (`chrome.dock_open`).
    #[serde(default)]
    pub dock_open: bool,
    /// The locale the plugins' strings are in (`editor.getCurrentLocale()`).
    #[serde(default)]
    pub locale: String,
}

/// A session ends with the dock `open` or not: the next launch opens it as
/// the user left it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ChromeDockOpen {
    pub open: bool,
}

/// Read the rules that tell a terminal waits on the user again (the data
/// folder's `orchestrator/detection-rules.json`), and, with `url`, download
/// the published set and take it when it is newer. Answers with the rules
/// in force: `{version, source, rules, idle_after_ms, work_min_ms,
/// recent_lines, problem, messages: [{level, text}]}`; a download's comes
/// later, to every client, as the `detection.rules` event.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DetectionLoad {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub url: Option<String>,
}

/// An environment variable of the server's (the editor's `getEnv`: the
/// environment its plugins' programs run in); none when unset.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct EnvGet {
    pub name: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct EnvValue {
    pub value: Option<String>,
}

/// One plugin: its name (its file's, without the extension), its script
/// (its imports bundled in), and its strings in the editor's locale
/// (`editor.t`'s templates, `%{name}` taking an argument).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginSource {
    pub name: String,
    pub js: String,
    pub strings: std::collections::BTreeMap<String, String>,
}

/// A folder's entries as the editor's plugin API reads them
/// (`editor.readDir`, the editor's own `PluginFilesystem`): `{name,
/// is_file, is_dir}` each, a symlink as its target, in no particular
/// order; none when the folder cannot be read.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginReadDir {
    pub path: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DirEntries {
    pub entries: Vec<fresh_core::api::DirEntry>,
}

/// Create the folder `path` and the folders above it, as the editor's
/// plugin API does (`editor.createDir`): whether it is there now.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginCreateDir {
    pub path: String,
}

/// Write `text`, or `data64`'s bytes (base64), to the file `path`,
/// replacing it (atomically), as the editor's plugin API does
/// (`editor.replaceFile`, `editor.replaceFileBase64`): whether it was
/// written.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginReplaceFile {
    pub path: String,
    #[serde(default, deserialize_with = "null_default")]
    pub text: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub data64: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginDone {
    pub ok: bool,
}

/// The plugins' window state for the client's workspace (the editor's
/// `getWindowState`): by plugin, then key, as its workspace file keeps it
/// for every editor window on it.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WindowStateGet {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WindowState {
    pub state: crate::workspace_server::host::registry::PluginState,
}

/// Set `key` of `plugin`'s window state for the named workspace (the
/// editor's `setWindowState`): null deletes it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WindowStateSet {
    pub plugin: String,
    pub key: String,
    #[serde(default)]
    pub value: Option<Value>,
}

/// The view state kept for document `doc`'s file (its cursors, scroll and
/// folds), as the editor keeps it per file and restores it when the file
/// opens: resolved against the document's text (positions within it, each
/// fold on the line its header text is now on, or dropped).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ViewStateGet {
    pub doc: u64,
}

/// None: nothing is kept for the file (or it is one the editor keeps none
/// for: `ephemeral_file_patterns`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ViewState {
    pub state: Option<crate::workspace::SerializedFileState>,
}

/// Keep `state` as document `doc`'s file's view state (its folds' header
/// text is taken from the document's text).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ViewStateSet {
    pub doc: u64,
    pub state: crate::workspace::SerializedFileState,
}

/// The plugins' global state (the editor's `getGlobalState`): by plugin,
/// then key, as the editor keeps it in its data folder (one file a plugin,
/// shared by every editor and server on the machine), read as it is now.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct GlobalStateGet {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct GlobalState {
    pub state: std::collections::HashMap<String, std::collections::HashMap<String, Value>>,
}

/// Set `key` of `plugin`'s global state (the editor's `setGlobalState`),
/// written as the editor writes it: null deletes it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct GlobalStateSet {
    pub plugin: String,
    pub key: String,
    #[serde(default)]
    pub value: Option<Value>,
}

/// The plugins' namespaced state (the editor's `stateGet`, `stateKeys`):
/// namespace, then key, then value, as the editor keeps it in its data
/// folder (a file an entry), read as it is now.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct PluginStateGet {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginState {
    pub state: std::collections::HashMap<String, std::collections::HashMap<String, String>>,
}

/// Set entry `key` of `namespace` (the editor's `stateSet`), or, with no
/// value, clear it (`stateDelete`), written as the editor writes it.
/// Answers whether it took (the editor's `false`: a name it refuses, or a
/// write that failed).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginStateSet {
    pub namespace: String,
    pub key: String,
    #[serde(default)]
    pub value: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PluginStateSetDone {
    pub ok: bool,
}

/// The editor settings a client has an equivalent of, by name, as the
/// editor's configuration holds them for the workspace the client views.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct SettingsGet {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: the editor's settings, read.
#[ts(rename = "EditorSettingsReply")]
pub struct Settings {
    /// `keymap`, `theme`, `auto_save`, `rulers`, … (the server's
    /// `host/settings.rs` names them all, with where each is in the
    /// configuration).
    pub settings: std::collections::BTreeMap<String, Value>,
    /// Each one's dot path in the configuration, which `config.save`
    /// writes it by.
    pub paths: std::collections::BTreeMap<String, String>,
    /// The keymaps `keymap` can be set to.
    pub keymaps: Vec<String>,
}

/// A plugin's `saveSetting(path, value)`: the setting at dot path `path`
/// written to the layer of the configuration that defines it (the user's,
/// when none does), as the editor writes it; refused when `path` is no
/// setting the configuration keeps, or `value` not of its shape. Every
/// client hears `settings.changed`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ConfigSave {
    pub path: String,
    pub value: Value,
}

/// The editor's Settings, as its settings screen builds them
/// (`view::settings`): pages of items, each item's control as the screen
/// holds it, for a client to draw and edit. `layer` is the layer edited:
/// "user" (the default) or "project".
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct SettingsPagesGet {
    #[serde(default)]
    pub layer: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsPages {
    pub pages: Vec<SettingsPage>,
    /// The layer the pages show as edited ("user" or "project").
    pub layer: String,
}

/// A page of settings: a category of the configuration.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsPage {
    pub name: String,
    pub display_name: String,
    pub path: String,
    pub description: Option<String>,
    pub items: Vec<SettingItem>,
    pub subpages: Vec<SettingsPage>,
    /// The page this one is nested under (plugin pages: "Plugins").
    pub parent: Option<String>,
}

/// One setting: its JSON pointer, name and description, its control, its
/// default, whether the edited layer sets it, the layer its value comes
/// from ("system", "user", "project" or "session"), and its section.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingItem {
    pub path: String,
    pub name: String,
    pub description: Option<String>,
    pub control: SettingControl,
    pub default: Option<Value>,
    pub modified: bool,
    pub layer: String,
    pub read_only: bool,
    pub nullable: bool,
    pub is_null: bool,
    pub section: Option<String>,
}

/// A setting's control, as the editor's settings screen holds it. A map's
/// `previews` and an array's `rows` are what the screen shows for each
/// entry; `editable` says its entries open in an entry editor
/// (`settings.entry`). Inside an entry, a map or array is edited as JSON.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SettingControl {
    Toggle {
        checked: bool,
        inherited: bool,
    },
    Number {
        value: f64,
        min: Option<f64>,
        max: Option<f64>,
        integer: bool,
        percent: bool,
    },
    Dropdown {
        options: Vec<String>,
        values: Vec<String>,
        selected: usize,
    },
    Text {
        value: String,
        placeholder: String,
    },
    TextList {
        items: Vec<String>,
        integer: bool,
    },
    DualList {
        options: Vec<SettingOption>,
        included: Vec<String>,
        excluded: Vec<String>,
    },
    Map {
        entries: Vec<SettingEntry>,
        previews: Vec<String>,
        no_add: bool,
        editable: bool,
        /// A map whose values are plain values (a toggle, a number, a
        /// choice, text): edited in its rows instead of an entry editor.
        #[serde(default)]
        inline: Option<InlineValues>,
    },
    ObjectArray {
        items: Vec<Value>,
        rows: Vec<SettingRow>,
        editable: bool,
    },
    Json {
        text: String,
    },
    Complex {
        type_name: String,
    },
}

/// A map's entry: its key and value.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingEntry {
    pub key: String,
    pub value: Value,
}

/// A dual list's option: the value stored, and its name.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingOption {
    pub value: String,
    pub name: String,
}

/// An array item's row as the settings screen shows it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingRow {
    pub text: String,
    pub detail: String,
}

/// A plain-valued map's values as controls: each entry's, in order, and a
/// new entry's. A client hands back the entries' keys and these controls as
/// edited; the server reads the values from them.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct InlineValues {
    pub values: Vec<SettingControl>,
    pub blank: Box<SettingControl>,
}

/// A value written at a JSON pointer.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: a value the settings UI writes.
#[ts(rename = "SettingWrite")]
pub struct SettingChange {
    pub path: String,
    pub value: Value,
}

/// One entry editor of those a client has open, one over another: the
/// field of the editor below that holds its entry (`""` for the first, whose
/// entry is the setting's own), the entry's index there (none: a new one),
/// and its fields as the client edited them.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct EntryLevel {
    #[serde(default)]
    pub field: String,
    #[serde(default)]
    pub entry: Option<usize>,
    #[serde(default)]
    pub items: Vec<SettingEdit>,
}

/// The entry editor at the top of `levels`, over the map or array setting
/// at `path`, the setting's control being `control` (as the client holds
/// it, edits and all).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsEntryGet {
    pub path: String,
    pub control: SettingControl,
    pub levels: Vec<EntryLevel>,
}

/// An entry's fields as items (a map entry's first is its key, `__key__`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsEntry {
    pub items: Vec<SettingItem>,
    pub is_new: bool,
    pub no_delete: bool,
}

/// One edited field of an entry, or one edited setting: its control as the
/// client has it, and whether it is left unset (inherited).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingEdit {
    pub path: String,
    pub control: SettingControl,
    #[serde(default)]
    pub is_null: bool,
}

/// The entry editor at the top of `levels` saved (or, `delete`, its entry
/// removed), as the editor's entry editor saves it. Answers, for the first
/// level, the setting's control after it and the changes it makes to the
/// layer; for a level over another, the control of the field it is of in
/// the level below (that level's save writes it).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsEntrySave {
    pub path: String,
    pub control: SettingControl,
    pub levels: Vec<EntryLevel>,
    #[serde(default)]
    pub delete: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsEntrySaved {
    pub control: SettingControl,
    pub changes: Vec<SettingChange>,
    pub deletions: Vec<String>,
}

/// The client's edits written to `layer` as the editor's settings screen
/// saves them: settings edited (`edits`), entries' changes (`changes`, as
/// `settings.entry_save` answered them) and settings reset (`deletions`).
/// Answers the pages as they now are; every client hears
/// `settings.changed`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SettingsSave {
    pub layer: String,
    #[serde(default)]
    pub edits: Vec<SettingEdit>,
    #[serde(default)]
    pub changes: Vec<SettingChange>,
    #[serde(default)]
    pub deletions: Vec<String>,
}

/// The editor's release notes for its version, compiled in from its
/// changelog (`editor.releaseNotes()`).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct ReleaseNotesGet {}

/// The latest release's notes as written (none: a build without the
/// changelog).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
// As the web client names it: the plugin API's `ReleaseNotes` is what it holds.
#[ts(rename = "ReleaseNotesReply")]
pub struct ReleaseNotes {
    pub notes: Option<fresh_core::api::ReleaseNotes>,
}

/// The editor's manual, compiled in from `docs/fresh.txt`: what its Help
/// (`Action::ShowHelp`) shows.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct HelpManualGet {}

/// The manual as the editor shows it, in the read-only buffer named `name`
/// (`*Fresh Manual*`): its text as drawn (the escape codes in it hidden, as
/// the editor's renderer hides them) and the styles those codes give it.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct HelpManual {
    pub name: String,
    pub text: String,
    pub styles: Vec<StyledRange>,
}

/// A byte range of a text in one style, as the editor's ANSI parser
/// (`AnsiParser`) reads the escape codes before it: colours as the plugin
/// API writes them (`[r, g, b]`, a named colour, `"Indexed:N"`; none: the
/// text's own).
#[derive(Debug, Clone, Default, Serialize, Deserialize, PartialEq, TS)]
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

// ---- files: the editor's filesystem ----------------------------------------

/// A call of the workspace's filesystem (`protocol::fs`): what an editor
/// in another process reads and writes its files with.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsCall {
    pub call: super::fs::Call,
}

// ---- pipes: processes with their standard streams --------------------------

/// `program` with `args` in `cwd` on the host, its standard streams piped
/// to the client (`proc.data`, `proc.write`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ProcPipe {
    pub program: String,
    #[serde(default, deserialize_with = "null_default")]
    pub args: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub env: Vec<(String, String)>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct PipeOpened {
    pub proc: u64,
}

/// Bytes for a pipe's standard input, base64.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ProcWrite {
    pub proc: u64,
    pub data: String,
}

/// End a pipe's standard input.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ProcCloseStdin {
    pub proc: u64,
}

/// Stop a process (a pipe or a `proc.run`) with its process group.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ProcKill {
    pub proc: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Killed {
    pub killed: bool,
}

// ---- terminals -------------------------------------------------------------

/// A terminal on the host: the user's shell, or `command` (a shell command
/// line) in it; or, with `argv`, that program exactly.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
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
    /// A program and its arguments, run as they are (not in the shell):
    /// what the terminal editor's own terminals run, its backend's shell
    /// or an agent's command.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub argv: Option<Vec<String>>,
    /// With `argv`: the folder it runs in (none: the workspace's root).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    /// With `argv`: variables set over the server's environment.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub env: Vec<(String, String)>,
    /// With `argv`: variables taken out of it.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub env_remove: Vec<String>,
    /// With `argv`: where its shell runs, when the program is a client on
    /// the host that reaches it there (`docker exec`, `ssh`), as the user
    /// knows the place (e.g. `Container: 0123456789ab`). Its tab is named
    /// for the place, not for the client.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub place: Option<String>,
}

fn default_cols() -> u16 {
    80
}

fn default_rows() -> u16 {
    24
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermOpened {
    pub term: u64,
    /// The colors its workspace's terminals are drawn in.
    pub colors: TermPaneColors,
}

/// The colors a terminal is drawn in, by every client, and what its
/// program is told when it asks (`OSC 10/11/12 ; ?`, `OSC 4 ; n ; ?`), so
/// the answer is what shows: the workspace's, with those the program set
/// itself (OSC 4/10/11) over them. Each `[r, g, b]`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
pub struct TermPaneColors {
    pub foreground: [u8; 3],
    pub background: [u8; 3],
    /// The 256 indexed colors: the 16 ANSI colors (black, red, green,
    /// yellow, blue, magenta, cyan, white, then their bright forms), the
    /// 6x6x6 cube and the 24 grays.
    pub palette: Vec<[u8; 3]>,
}

impl TermPaneColors {
    /// Its foreground, its background and its 16 ANSI colors.
    pub fn pane(&self) -> crate::services::terminal::PaneColors {
        let ansi = self.palette.first_chunk();
        pane_colors(self.foreground, self.background, ansi)
    }
}

fn pane_colors(
    foreground: [u8; 3],
    background: [u8; 3],
    ansi: Option<&[[u8; 3]; 16]>,
) -> crate::services::terminal::PaneColors {
    use crate::services::terminal::{PaneAnsi, PaneColors};
    PaneColors {
        foreground: foreground.into(),
        background: background.into(),
        ansi: match ansi {
            Some(ansi) => ansi.map(|[r, g, b]| PaneAnsi::Rgb(r, g, b)),
            None => PaneColors::default().ansi,
        },
    }
}

/// The colors this client's theme draws terminals in. They are the
/// workspace's terminals' while this client is the one in use: the last to
/// type in a terminal or to say it is in use ([`TermFocus`]), or, before
/// any did, the last to say its colors. Every client draws its terminals in
/// the workspace's, and their programs are told those.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermColorsSet {
    pub foreground: [u8; 3],
    pub background: [u8; 3],
    /// The 16 ANSI colors (black, red, green, yellow, blue, magenta, cyan,
    /// white, then their bright forms). Left out, the standard ones.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "Array<[number, number, number]>")]
    pub ansi: Option<[[u8; 3]; 16]>,
}

impl TermColorsSet {
    pub fn pane(&self) -> crate::services::terminal::PaneColors {
        pane_colors(self.foreground, self.background, self.ansi.as_ref())
    }
}

/// This client is the one in use now (its window has the focus): its
/// colors ([`TermColorsSet`]) become the workspace's terminals'.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermFocus {}

/// Input for a terminal: `data` as text, or `data64` as base64 bytes.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermInput {
    pub term: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub data: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub data64: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermClose {
    pub term: u64,
}

/// What runs in a terminal, as its PTY tells.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermProcessesGet {
    pub term: u64,
}

/// The facts of the server's process and its host: a client in another
/// process reads none of them as its own.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct TermProcesses {
    /// The server's process id: whether the facts below are a client's own
    /// (its process's) to use.
    pub process: u32,
    /// The shell's (or program's) process id.
    pub pid: Option<u32>,
    /// The process group in the foreground of its PTY.
    pub foreground: Option<i32>,
    /// Its PTY's device.
    pub tty: Option<String>,
    /// Its PTY master's descriptor, in the server's process.
    pub master_fd: Option<i32>,
}

// ---- documents -------------------------------------------------------------

/// Open (or join) the document of the file at `path`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocOpen {
    /// The file (relative: to the workspace's root).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    /// An untitled document kept for its unsaved text, by its number.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub untitled: Option<u64>,
    /// Read a large file whole even in an encoding that cannot be read a
    /// piece at a time: the user agreed to, after an open that answered
    /// `needs_full_load`.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub full_load: bool,
    /// Read in this encoding, whole, instead of the detected one, unless it
    /// is open already.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub encoding: Option<String>,
    /// Opened by going to a definition in it, not by the person: they are
    /// not asked to trust its project.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub followed: bool,
}

/// What a document is, at a version.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
    /// Its text holds `\n` where the file has CR (a Classic-Mac file read
    /// for editing): a save writes CR back.
    #[serde(default, deserialize_with = "null_default")]
    pub line_endings_normalized: bool,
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocText {
    pub doc: u64,
    pub start: usize,
    pub end: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: the OT's `Text` is what it holds.
#[ts(rename = "DocTextReply")]
pub struct Text {
    /// The exact bytes: a string when they are UTF-8.
    pub text: crate::model::ot::Text,
    pub version: u64,
}

/// An edit made against version `base`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocEdit {
    pub doc: u64,
    pub base: u64,
    pub ops: Vec<Prim>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Edited {
    pub version: u64,
}

/// Write the document to its file; `force` over a change made on disk.
/// `sudo`: a client that writes with sudo itself takes a save that lacks
/// permission over (`sudo_required`, [`SudoStaged`]); for any other the
/// save just fails (`permission_denied`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocSave {
    pub doc: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub force: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub sudo: bool,
}

/// Whether a change of the file on disk replaces the document's text while
/// it has no unsaved edits (else the change is reported).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocSetAutoRevert {
    pub doc: u64,
    #[serde(default = "yes", deserialize_with = "null_or_yes")]
    pub on: bool,
}

fn yes() -> bool {
    true
}

/// Whether the document's file changed on disk since it was loaded or last
/// saved, by the editor's rule.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocChangedOnDisk {
    pub doc: u64,
}

/// The file's mtime (ms since the epoch) when it changed; none when not.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ChangedOnDisk {
    pub mtime_ms: Option<u64>,
}

/// A client wrote the document's file itself (with sudo): the document is
/// saved, as of the file now.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocSavedExternally {
    pub doc: u64,
}

/// A client's own save of the document failed part-way through writing
/// `path`, leaving it at `mtime_ns`: no one else's change. In nanoseconds
/// since the epoch, as exact as the file's: the file is known as the torn
/// one by that time.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocTornWrite {
    pub doc: u64,
    pub path: String,
    pub mtime_ns: u64,
}

/// A client is about to write the document's text, `size` bytes, to its
/// file at `path` itself (with sudo): its recovery entry records the save
/// first, as the document's own save does, so a crash on either side of
/// the write is settled at the next start. `doc.saved_externally` follows
/// the write, `doc.abandon_external_save` a failed one.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocBeginExternalSave {
    pub doc: u64,
    pub path: String,
    pub size: u64,
}

/// Whether the save was recorded (never for a file the server reaches on
/// another host, whose state the next start cannot take).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExternalSave {
    pub journaled: bool,
}

/// The write `doc.begin_external_save` recorded (`journaled`) failed: the
/// document's recovery entry is its unsaved text again.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocAbandonExternalSave {
    pub doc: u64,
    pub journaled: bool,
}

/// A large document's unsaved changes to its file, as recovery keeps them:
/// what a client that reads the file itself (the terminal editor) replays
/// over it to hold the document's text.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocChanges {
    pub doc: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Changes {
    /// The log version they are of.
    pub version: u64,
    pub chunks: Vec<Chunk>,
}

/// `original_len` bytes of the file at `offset` replaced by `content`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Chunk {
    pub offset: usize,
    pub original_len: usize,
    pub content: crate::model::ot::Text,
}

/// This client paces the server's look at the documents' files from now
/// on, while it is connected: the server looks when it asks (`disk.check`),
/// on its own poll's clock, and not on its own.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DiskPace {}

/// Look at the documents' files now: what changed comes as their events.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DiskCheck {}

/// Write the documents' unsaved text to the recovery store now. The client
/// paces the recovery from then on, while it is connected: the server's own
/// clock stands aside.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct RecoveryWrite {
    /// The editor window asking, when it is a workspace of its own: the
    /// documents it holds are its work. None: the server's own workspace's.
    #[serde(default)]
    #[ts(optional)]
    pub window: Option<WindowId>,
}

/// Replace the document's text, every client's unsaved edits included,
/// with its file's (sent to every client as edits).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocReload {
    pub doc: u64,
    /// Read in this encoding instead of the detected one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub encoding: Option<String>,
}

/// Stop holding the document; `discard` gives up unsaved edits when no
/// other client holds it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocClose {
    pub doc: u64,
    #[serde(default, deserialize_with = "null_default")]
    pub discard: bool,
}

/// A document let go: whether it was dropped, and else how many other
/// clients still hold it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Closed {
    pub dropped: bool,
    pub others: usize,
}

// ---- the rest of a workspace's documents ---------------------------------------

/// A new untitled document.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DocNew {}

/// What a document is now.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocInfoGet {
    pub doc: u64,
}

/// The languages, encodings and line endings a document can be set to.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DocFormats {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: what a document can be set to.
#[ts(rename = "DocFormats")]
pub struct Formats {
    pub languages: Vec<LanguageName>,
    pub encodings: Vec<EncodingName>,
    pub line_endings: Vec<String>,
}

/// A language a document can be set to: its id, its grammar, and its name
/// for people.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it.
#[ts(rename = "Language")]
pub struct LanguageName {
    pub language: String,
    pub syntax: Option<String>,
    pub name: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct EncodingName {
    pub name: String,
    pub description: String,
}

/// Change a document's line ending (its text follows), encoding or
/// language (`language`: an id, or null for none).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// Lines before and after the byte offset `around`, read at once: at most
/// `bytes` on either side (none: as much as one read returns).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

fn default_before() -> usize {
    100
}

fn default_after() -> usize {
    400
}

/// A window of a document's text: bytes `start` to `end`, of a document
/// `len` bytes long at log version `version`, starting at line
/// `first_line` (none: the document has no line index yet). A window of a
/// huge line starts or ends inside it: `head_cut`, its first line starts
/// before `start`; `tail_cut`, its last line goes on past `end`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[ts(rename = "DocWindowReply")]
pub struct TextWindow {
    pub start: usize,
    pub end: usize,
    /// The bytes as they are (`ot::parts`): a binary file's a byte at a
    /// time past ASCII, as the editor shows it.
    #[ts(as = "crate::model::ot::Text")]
    pub text: Vec<crate::model::ot::Part<'static>>,
    pub first_line: Option<usize>,
    pub bof: bool,
    pub eof: bool,
    pub head_cut: bool,
    pub tail_cut: bool,
    pub len: usize,
    pub version: u64,
}

impl TextWindow {
    /// The bytes its text stands for.
    pub fn bytes(&self) -> Vec<u8> {
        crate::model::ot::bytes_of(&self.text)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Found {
    pub pos: Option<usize>,
}

/// Where line `line` (0-based) starts.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocLineStart {
    pub doc: u64,
    pub line: usize,
}

/// The documents holding unsaved text no client shows: brought back from
/// recovery now, or left by the last client to
/// let them go. A client shows one by opening it (`doc.open`, by its path or
/// its untitled number). Those of its workspace, and those of none that is
/// saved: another saved workspace on the folder shows its own.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DocUnshown {
    /// The editor window asking, when it is a workspace of its own; none
    /// (a browser, an editor's window on a server of another process) shows
    /// the server's own workspace's.
    #[serde(default)]
    #[ts(optional)]
    pub window: Option<WindowId>,
    /// Every workspace's on the folder: each stays that one's work until it
    /// is edited here.
    #[serde(default)]
    pub everyones: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Unshown {
    pub docs: Vec<UnshownDoc>,
}

/// Bring back into documents `docs`, which clients hold, the unsaved text
/// kept for their files that nobody holds now (another editor that had a
/// file open let it go): into each as an edit from the server
/// (`doc.ops`, client 0), or beside it as an untitled copy nobody holds yet
/// when it holds unsaved text of its own or its file changed on disk since.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocRecover {
    pub docs: Vec<u64>,
}

/// The documents `doc.recover` brought text back into: those asked about,
/// and the untitled copies beside them that no client shows yet.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Recovered {
    pub docs: Vec<UnshownDoc>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// The unsaved text of unnamed buffers and untitled documents that nobody
/// holds, any workspace's on any machine, for the user to pick from
/// (`doc.recover_unnamed`).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct DocUnnamed {}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Unnamed {
    /// Newest first.
    pub kept: Vec<UnnamedText>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct UnnamedText {
    pub id: String,
    /// The start of its text; none when that can't be read.
    pub text: Option<String>,
    /// The file it is an unsaved copy of, else the folder it was last edited
    /// in; for one that can't be read, where it is kept.
    pub place: String,
}

/// Bring back the unsaved text `id` (one `doc.unnamed` listed) as an
/// untitled document of this workspace, which no client shows yet.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocRecoverUnnamed {
    pub id: String,
}

/// The byte ranges where the document differs from its saved text (the
/// editor's unsaved-change marks: `TextBuffer::diff_since_saved`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocUnsaved {
    pub doc: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocCompare {
    pub left: u64,
    pub right: u64,
}

/// Write the document to the file `path`, which it is then of;
/// `overwrite` a file there. `sudo` as for [`DocSave`].
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DocSaveAs {
    pub doc: u64,
    pub path: String,
    #[serde(default, deserialize_with = "null_default")]
    pub overwrite: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub sudo: bool,
}

// ---- files ------------------------------------------------------------------------

/// A folder's entries (default: the workspace's root).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct FsList {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Entries {
    /// `{name, dir, size, mtime, ignored, ...}` each, folders first.
    pub entries: Vec<Value>,
}

/// What is at `path`: whether it exists, is a folder, its size and mtime.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsStat {
    pub path: String,
}

/// A file's text.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsRead {
    pub path: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FileText {
    pub text: String,
}

/// A file's bytes, as they are (an image a document shows).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsReadBytes {
    pub path: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FileBytes {
    /// The bytes, base64.
    pub data64: String,
}

/// Write `text` to the file `path`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsWrite {
    pub path: String,
    pub text: String,
}

/// The project's files matching `query`, best first (Quick Open's).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsFind {
    pub query: String,
}

/// The git repositories nested below `root`, at most `max_depth` levels
/// down (none: the editor's monorepo depth): `discoverSubRepos`, the scan
/// the editor's git index watching makes.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsSubRepos {
    pub root: String,
    #[serde(default)]
    pub max_depth: Option<u32>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Files {
    pub files: Vec<String>,
}

/// Create the file (or, `dir`, the folder) `path`. An existing file is
/// refused (`exists`), or with `ignore_existing` left as it is: nothing is
/// done (a language server's edit that says `ignoreIfExists`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsCreate {
    pub path: String,
    #[serde(default, deserialize_with = "null_default")]
    pub dir: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub ignore_existing: bool,
}

/// Whether an operation that may be skipped (`ignore_existing`) was made.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Made {
    pub made: bool,
}

/// Move `from` to `to`, and its open documents with it, into the folders
/// `to` names. An existing `to` is refused (`exists`), or with
/// `ignore_existing` left as it is: nothing is done.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsRename {
    pub from: String,
    pub to: String,
    #[serde(default, deserialize_with = "null_default")]
    pub ignore_existing: bool,
}

/// Delete the file or folder `path`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsDelete {
    pub path: String,
}

/// Copy `from` to `to` (a free name near it when `to` is taken).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsCopy {
    pub from: String,
    pub to: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Copied {
    pub path: String,
}

// ---- diff baselines --------------------------------------------------------

/// A diff baseline of the file at `path`, kept for this client and loaded:
/// `kind` `disk` (the file on disk), `gitRef` (at `git_ref`: `HEAD`, a
/// branch, a commit) or `gitIndex` (git's index). The editor's plugin API's
/// `registerDiffBaseline` for a client that runs the editor's plugins.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselineRegister {
    pub path: String,
    pub kind: String,
    #[serde(default, deserialize_with = "null_default")]
    pub git_ref: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselineId {
    pub baseline: u64,
}

/// A baseline's text loaded again.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselineRefresh {
    pub baseline: u64,
}

/// A baseline no longer kept.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselineRelease {
    pub baseline: u64,
}

/// Two baselines diffed, `old` against `new`: the line hunks
/// (`fresh_core::api::DiffBaselineResult`, as the plugin API gives them).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselinePair {
    pub old: u64,
    pub new: u64,
}

/// Baseline `baseline` diffed against document `doc` as it is now: the
/// line hunks, `revision` the document's version (the plugin API's
/// `diffAgainstBaseline`, as the editor diffs a buffer against one).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselineDiff {
    pub baseline: u64,
    pub doc: u64,
}

/// Lines of baseline `baseline`: each `[start, count]` range of 0-indexed
/// lines, without their line breaks (the plugin API's `getBaselineLines`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct BaselineLines {
    pub baseline: u64,
    pub ranges: Vec<(u32, u32)>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
// As the web client names it: a baseline's lines.
#[ts(rename = "BaselineLines")]
pub struct Lines {
    /// One list per range asked, in order.
    pub lines: Vec<Vec<String>>,
}

// ---- the file explorer's plugin slots ----------------------------------------

/// A namespace of a plugin's file-explorer decorations
/// (`setFileExplorerDecorations`; the namespace scoped by the plugin, as the
/// editor scopes it), replacing the ones it had; none: cleared
/// (`clearFileExplorerDecorations`). Kept for the client by the server.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerDecorations {
    pub namespace: String,
    pub decorations: Option<Vec<crate::view::file_tree::FileExplorerDecoration>>,
}

/// A namespace of a plugin's file-explorer slot overrides
/// (`setFileExplorerSlots`), replacing the ones it had; none: cleared
/// (`clearFileExplorerSlots`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerSlots {
    pub namespace: String,
    pub slots: Option<Vec<fresh_core::file_explorer::FileExplorerSlotEntry>>,
}

/// The client's explorer rows to resolve, in theme `theme`, with the files
/// that hold unsaved changes (a folder holding one is marked too).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerRows {
    pub theme: String,
    pub rows: Vec<ExplorerRow>,
    pub unsaved: Vec<String>,
}

/// A row of the explorer: its path and what it is.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerRow {
    pub path: String,
    pub dir: bool,
    /// A folder drawn open.
    pub expanded: bool,
    pub symlink: bool,
    pub hidden: bool,
}

/// Each row's slots, in the order asked.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerRowSlots {
    pub rows: Vec<ExplorerRowSlot>,
}

/// A row's slots: the leading one (before its name), the trailing one (a
/// badge after it) with its tooltip, and its name's colour. Colours are
/// `#rrggbb`, in the theme asked; none is the row's own.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerRowSlot {
    pub leading: Option<ExplorerSlotText>,
    pub trailing: Option<ExplorerSlotText>,
    pub tooltip: Option<ExplorerTooltip>,
    pub name: Option<String>,
}

/// A slot's text, its colour and the columns it takes.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerSlotText {
    pub text: String,
    pub fg: Option<String>,
    pub width: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ExplorerTooltip {
    pub title: String,
    pub lines: Vec<String>,
}

// ---- plugin staging directories ----------------------------------------------

/// A staging directory for a plugin (`scratchCreate`): made by the editor's
/// own store, in the server's configuration folder, and named by an opaque
/// token (none: it could not be made).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ScratchCreate {
    pub label: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ScratchToken {
    pub token: Option<String>,
    /// The directory it names (`scratchPath`).
    pub path: Option<String>,
}

/// A staging directory let go and removed (`scratchDiscard`): false for a
/// token that names none.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ScratchDiscard {
    pub token: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Discarded {
    pub discarded: bool,
}

/// A URL fetched into a staging directory of the client's (a plugin's
/// `httpFetch` whose file is in one): `path` is the file's, relative to the
/// directory, its parts plain names; `headers` are sent with the request.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ScratchFetch {
    pub token: String,
    pub path: String,
    pub url: String,
    #[serde(default, deserialize_with = "null_default")]
    pub headers: Vec<(String, String)>,
}

/// How a fetch went: the HTTP status the server answered (the file is
/// written only for a 2xx one), or why there was none (`error`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Fetched {
    pub status: Option<u16>,
    pub error: Option<String>,
}

/// A staging directory of the client's installed as a package of the
/// editor's (a plugin's `installScratch`), as the editor installs one.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ScratchInstall {
    pub token: String,
    pub kind: String,
    pub name: String,
    #[serde(default, deserialize_with = "null_default")]
    pub subpath: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Installed {
    pub installed: bool,
}

// ---- diff streams --------------------------------------------------------------

/// The old and new line numbers of each line of a unified-diff stream,
/// derived from its `@@` headers as the editor numbers a buffer's diff
/// gutter (`setBufferDiffGutter`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct DiffGutter {
    pub text: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CompositeCreate {
    pub options: fresh_core::api::CreateCompositeBufferOptions,
    pub sources: Vec<CompositeSource>,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CompositeId {
    pub composite: u64,
}

/// Where a composite's pane reads its text, as the editor's composite reads
/// its source buffer's: a document of the client's workspace (`doc`), as
/// it is whenever a frame is made; or a buffer of the client's own
/// (`text`), whose text it sends again whenever it changes
/// (`composite.source`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
pub enum CompositeSource {
    Doc(u64),
    Text(String),
}

/// Pane `pane` of composite `composite` reads `text` now: its source, a
/// buffer of the client's own, changed. Its rows stay aligned as they were
/// (the editor's composite re-aligns only when asked:
/// `composite.align`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CompositeSourceText {
    pub composite: u64,
    pub pane: usize,
    pub text: String,
}

/// Composite `composite` aligned again by `hunks` over its sources' lines
/// as they are now (`updateCompositeAlignment`).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CompositeAlign {
    pub composite: u64,
    pub hunks: Vec<fresh_core::api::CompositeHunk>,
}

/// Composite `composite` shown in the client's split `split` (each split
/// showing it has a view of its own, as the editor keeps one per split),
/// `width` × `height` cells (its header row included; none: as that split
/// last showed it), after `act` (none: as it is): its frame.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// What is done to a composite view before its frame is made.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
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

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CompositeCell {
    pub text: String,
    pub width: usize,
    pub at: Option<usize>,
    pub changed: bool,
    pub selected: bool,
    pub cursor: bool,
}

/// A composite let go.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CompositeClose {
    pub composite: u64,
}

/// Follow `path` on disk (`fs.changed` events) until unwatched.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsWatch {
    pub path: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Watching {
    pub watch: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FsUnwatch {
    pub watch: u64,
}

/// Start the editor's project search (a plugin's `beginSearch`) as the
/// client's search `search`: its matches come as `search.found` events
/// (`{search, matches, done, truncated, error}`, each match as the
/// editor's `GrepMatch`, `bufferId` the document's id), the last with
/// `done`. With `doc`, only that document is searched, as it is. Open
/// documents with unsaved edits are searched as they are; `source_doc`'s go
/// first. `max` 0 finds every match.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// Stop the client's search `search`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct SearchCancel {
    pub search: u64,
}

/// A search's matches since its last event (`search.found`); the last says
/// it is `done`, and whether it stopped at its `max` (`truncated`) or on an
/// error.
#[derive(Debug, Clone, Deserialize)]
pub struct SearchFound {
    pub search: u64,
    pub matches: Vec<fresh_core::api::GrepMatch>,
    #[serde(default)]
    pub done: bool,
    #[serde(default)]
    pub truncated: bool,
    #[serde(default)]
    pub error: Option<String>,
}

/// Each match of `pattern` (a regex, as a search found it) at `matches`
/// (`[offset, length]`) in document `doc` at log version `version`, its
/// `replacement` template expanded (`$1`, `${name}`, `\n`) by the
/// editor's own expansion: a plugin's `replaceInFile` with `regex`.
/// Refused when the document has moved past `version`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// A picture a program draws (a plugin's `captureProgramImage`): `program`
/// run on the server's own computer, as `proc.run` with `host` runs it, in
/// a terminal no pane shows, `cols` × `rows` cells of `cell` pixels (width,
/// height), and what it draws there with the kitty graphics protocol.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// An image file on the server's own computer as a picture (a plugin's
/// `loadImageFile`): at most `cols` × `rows` cells of `cell` pixels (width,
/// height), at its own size when it fits there, else scaled down to fit.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ImageLoad {
    pub path: String,
    pub cols: u16,
    pub rows: u16,
    pub cell: [u16; 2],
}

/// Text for a page a plugin lays out, shaped in the server's fonts (a
/// plugin's `typesetMeasure`): `request` is a `TypesetMeasureRequest`, the
/// reply a `TypesetMeasureResult`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TypesetMeasure {
    #[ts(type = "unknown")]
    pub request: Value,
}

/// Laid-out pages written as a PDF, or one drawn as a PNG on the server's
/// computer (a plugin's `typesetRender`): `request` is a
/// `TypesetRenderRequest`, the reply a `TypesetRenderResult`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TypesetRender {
    #[ts(type = "unknown")]
    pub request: Value,
}

/// The font families the server's typesetter can use, and the folder of
/// Fresh's own fonts there (a plugin's `typesetFonts`): the reply is a
/// `TypesetFontList`.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct TypesetFonts {}

/// What a program drew: the cells it takes, and the picture of them, a PNG
/// of `width` × `height` pixels (the cells at the cell size asked).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct CapturedPicture {
    pub cols: u16,
    pub rows: u16,
    pub width: u32,
    pub height: u32,
    /// The PNG, base64.
    pub png64: String,
}

/// A terminal's replay (the output so far, base64) and what it is.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct TermAttach {
    pub term: u64,
}

// ---- language servers ------------------------------------------------------------

/// A language server request: about document `doc` (its `textDocument`
/// filled in, and `position` from byte offset `pos`), or, without `doc`,
/// to `language`'s server. The reply is the server's, reduced to one shape
/// per method.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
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

/// Each language's server state.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct LspStatus {}

/// Start `language`'s server again.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct LspRestart {
    pub language: String,
}

/// Stop `language`'s server until restarted.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct LspStop {
    pub language: String,
}

// ---- workspaces, machines, folders, looks ------------------------------------

/// The named workspace was looked at: what it asked of the user is seen,
/// and the work it did.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WorkspaceSeen {}

/// Forget every workspace kept at `root` on the server's machine that is
/// not started: it is no longer listed, and the registry's files for the
/// folder go.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceForget {
    pub root: String,
}

/// Send `signal` (`SIGTERM`, `SIGKILL`, `SIGINT`, `SIGHUP`) to what
/// workspace `workspace`'s terminals run; the terminals stay.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceSignal {
    pub workspace: WindowId,
    pub signal: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct Signalled {
    /// The process groups it reached.
    pub signalled: usize,
}

/// Close workspace `workspace`: its terminals and agents stop; its unsaved
/// documents stay in the recovery store for whoever opens it next (refused,
/// `unsaved`, where nothing keeps them), or go with `discard`;
/// `remove_worktree` the worktree made for it.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceClose {
    pub workspace: WindowId,
    #[serde(default, deserialize_with = "null_default")]
    pub discard: bool,
    #[serde(default, deserialize_with = "null_default")]
    pub remove_worktree: bool,
}

/// Every workspace (started or asleep) and the dock's folders: what
/// `hello` gives a client, for one that says no hello (the editor's
/// plugins).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct WorkspaceList {}

/// Change what the user gave a workspace: its name (null: none), dock
/// folder, pin.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct WorkspaceSet {
    pub workspace: WindowId,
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

/// The host's load (CPU, memory), for a skin's readouts.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct HostStats {}

/// A dock folder: created at `path` (its parents too).
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FolderCreate {
    pub path: String,
}

/// A dock folder renamed (or moved) from `from` to `to`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FolderRename {
    pub from: String,
    pub to: String,
}

/// A dock folder deleted; its workspaces move to its parent.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct FolderDelete {
    pub path: String,
}

/// Every skin's header.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct SkinList {}

/// Every theme's key and name.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
pub struct ThemeList {}

/// One theme, resolved, in the theme file format.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct ThemeGet {
    pub key: String,
}

// ---- every operation ---------------------------------------------------------

requests! {
    // session
    Hello = "hello" -> HelloReply;
    WorkspaceHello = "workspace.hello" -> Value;
    WorkspaceOpen = "workspace.open" -> WorkspaceOpened;
    WindowMint = "window.mint" -> MintedWindow;
    WorkspaceTrust = "workspace.trust" -> Empty, ordered;
    WorkspaceTrustLater = "workspace.trust_later" -> Empty, ordered;
    WorkspaceTrustAsk = "workspace.trust_ask" -> WorkspaceTrustAsked, ordered;

    // the editor's keymap and settings
    KeymapGet = "keymap.get" -> Keymap;
    ConfigGet = "config.get" -> ResolvedConfig;
    ConfigSet = "config.set" -> ResolvedConfig, ordered;
    ConfigDeclare = "config.declare" -> ResolvedConfig, ordered;
    StatusRegister = "status.register" -> Empty;
    ConfigIndentation = "config.indentation" -> Indentation;
    I18nStrings = "i18n.strings" -> Strings;
    LanguageOfName = "language.of_name" -> NamedLanguage;
    KeysParse = "keys.parse" -> ParsedKeys;
    KeymapBind = "keymap.bind" -> Empty;
    ConfigNewLine = "config.new_line" -> NewLineConfig;

    // the editor's plugins
    PluginsList = "plugins.list" -> Plugins;
    ChromeDockOpen = "chrome.dock_open" -> Empty;
    DetectionLoad = "detection.load" -> Value;
    EnvGet = "env.get" -> EnvValue;
    PluginReadDir = "plugin.read_dir" -> DirEntries;
    PluginCreateDir = "plugin.create_dir" -> PluginDone;
    PluginReplaceFile = "plugin.replace_file" -> PluginDone;
    WindowStateGet = "window_state.get" -> WindowState;
    WindowStateSet = "window_state.set" -> Empty;
    ViewStateGet = "view_state.get" -> ViewState;
    ViewStateSet = "view_state.set" -> Empty, ordered;
    GlobalStateGet = "global_state.get" -> GlobalState;
    GlobalStateSet = "global_state.set" -> Empty;
    PluginStateGet = "plugin_state.get" -> PluginState;
    PluginStateSet = "plugin_state.set" -> PluginStateSetDone;
    SettingsGet = "settings.get" -> Settings;
    ConfigSave = "config.save" -> Empty, ordered;
    SettingsPagesGet = "settings.pages" -> SettingsPages;
    SettingsEntryGet = "settings.entry" -> SettingsEntry;
    SettingsEntrySave = "settings.entry_save" -> SettingsEntrySaved;
    SettingsSave = "settings.save" -> SettingsPages, ordered;
    ReleaseNotesGet = "release.notes" -> ReleaseNotes;
    HelpManualGet = "help.manual" -> HelpManual;

    // pipes: processes with their standard streams
    ProcPipe = "proc.pipe" -> PipeOpened, runs;
    ProcWrite = "proc.write" -> Empty;
    ProcCloseStdin = "proc.close_stdin" -> Empty;
    ProcKill = "proc.kill" -> Killed;

    // terminals
    TermOpen = "term.open" -> TermOpened;
    TermInput = "term.input" -> Empty;
    TermResize = "term.resize" -> Empty;
    TermColorsSet = "term.colors" -> Empty;
    TermFocus = "term.focus" -> Empty;
    TermClose = "term.close" -> Empty;
    TermProcessesGet = "term.processes" -> TermProcesses;

    // documents
    DocOpen = "doc.open" -> DocInfo, ordered;
    DocText = "doc.text" -> Text;
    DocEdit = "doc.edit" -> Edited, ordered;
    DocSave = "doc.save" -> DocInfo, ordered;
    DocSetAutoRevert = "doc.set_auto_revert" -> Empty;
    DocChangedOnDisk = "doc.changed_on_disk" -> ChangedOnDisk;
    DocSavedExternally = "doc.saved_externally" -> DocInfo;
    DocTornWrite = "doc.torn_write" -> Empty;
    DocReload = "doc.reload" -> DocInfo, ordered;
    DocClose = "doc.close" -> Closed, ordered;
    DocBeginExternalSave = "doc.begin_external_save" -> ExternalSave;
    DocAbandonExternalSave = "doc.abandon_external_save" -> Empty;
    DocChanges = "doc.changes" -> Changes;
    DiskPace = "disk.pace" -> Empty;
    DiskCheck = "disk.check" -> Empty;
    RecoveryWrite = "recovery.write" -> Empty;

    // the rest of a workspace's documents
    DocNew = "doc.new" -> DocInfo, ordered;
    DocInfoGet = "doc.info" -> DocInfo;
    DocFormats = "doc.formats" -> Formats;
    DocSet = "doc.set" -> DocInfo, ordered;
    /// Its lines with where each starts, whether it was cut at either end, and
    /// the version it is of (see `Doc::window`).
    DocWindow = "doc.window" -> TextWindow;
    /// None: the document has no such line.
    DocLineStart = "doc.line_start" -> Found;
    DocUnshown = "doc.unshown" -> Unshown;
    DocRecover = "doc.recover" -> Recovered, ordered;
    DocUnnamed = "doc.unnamed" -> Unnamed;
    DocRecoverUnnamed = "doc.recover_unnamed" -> UnshownDoc, ordered;
    DocUnsaved = "doc.unsaved" -> Unsaved;
    DocCompare = "doc.compare" -> fresh_core::api::CompareResult;
    DocSaveAs = "doc.save_as" -> DocInfo, ordered;

    // files
    FsList = "fs.list" -> Entries;
    FsStat = "fs.stat" -> Value;
    FsRead = "fs.read" -> FileText;
    FsReadBytes = "fs.read_bytes" -> FileBytes;
    FsWrite = "fs.write" -> Empty, ordered;
    FsFind = "fs.find" -> Files;
    FsSubRepos = "fs.sub_repos" -> Files;
    FsCreate = "fs.create" -> Made, ordered;
    FsRename = "fs.rename" -> Made, ordered;
    FsDelete = "fs.delete" -> Empty, ordered;
    FsCopy = "fs.copy" -> Copied, ordered;
    /// Not `runs` as a whole: of its calls only `sudo_write` runs a program
    /// (`sudo`), refused in a restricted workspace by its `Op`.
    FsCall = "fs.call" -> super::fs::Outcome;

    // diff baselines
    BaselineRegister = "baseline.register" -> BaselineId;
    BaselineRefresh = "baseline.refresh" -> Empty;
    BaselineRelease = "baseline.release" -> Empty;
    BaselinePair = "baseline.pair" -> fresh_core::api::DiffBaselineResult;
    BaselineDiff = "baseline.diff" -> fresh_core::api::DiffBaselineResult;
    BaselineLines = "baseline.lines" -> Lines;

    // the file explorer's plugin slots
    ExplorerDecorations = "explorer.decorations" -> Empty;
    ExplorerSlots = "explorer.slots" -> Empty;
    ExplorerRows = "explorer.rows" -> ExplorerRowSlots;

    // plugin staging directories
    ScratchCreate = "scratch.create" -> ScratchToken;
    ScratchDiscard = "scratch.discard" -> Discarded;
    ScratchFetch = "scratch.fetch" -> Fetched;
    ScratchInstall = "scratch.install" -> Installed;

    // diff streams
    DiffGutter = "diff.gutter" -> DiffGutterRows;

    // composite buffers
    CompositeCreate = "composite.create" -> CompositeId;
    CompositeSourceText = "composite.source" -> Empty;
    CompositeAlign = "composite.align" -> Empty;
    CompositeView = "composite.view" -> CompositeFrame;
    CompositeClose = "composite.close" -> Empty;
    FsWatch = "fs.watch" -> Watching;
    FsUnwatch = "fs.unwatch" -> Empty;
    SearchBegin = "search.begin" -> Empty;
    SearchCancel = "search.cancel" -> Empty;
    DocExpand = "doc.expand" -> Expanded;

    // processes and terminals
    ProcRun = "proc.run" -> PipeOpened, runs;
    ImageCapture = "image.capture" -> CapturedPicture;
    ImageLoad = "image.load" -> CapturedPicture;
    TypesetMeasure = "typeset.measure" -> Value;
    TypesetRender = "typeset.render" -> Value;
    TypesetFonts = "typeset.fonts" -> Value;
    TermAttach = "term.attach" -> Value;

    // language servers
    LspCall = "lsp.call" -> Value, runs;
    LspStatus = "lsp.status" -> Value, runs;
    LspRestart = "lsp.restart" -> Value, runs;
    LspStop = "lsp.stop" -> Value, runs;

    // workspaces, machines, folders, looks
    WorkspaceSeen = "workspace.seen" -> Empty;
    WorkspaceForget = "workspace.forget" -> Empty;
    WorkspaceSignal = "workspace.signal" -> Signalled;
    WorkspaceClose = "workspace.close" -> Empty;
    WorkspaceList = "workspace.list" -> Value;
    WorkspaceSet = "workspace.set" -> Value;
    HostStats = "host.stats" -> Value;
    FolderCreate = "folder.create" -> Value;
    FolderRename = "folder.rename" -> Value;
    FolderDelete = "folder.delete" -> Value;
    SkinList = "skin.list" -> Value;
    ThemeList = "theme.list" -> Value;
    ThemeGet = "theme.get" -> Value;
}

// ---- events ----------------------------------------------------------------

/// An edit sequenced into a document's log, sent to every client holding
/// it — the client that made it takes it as the acknowledgement.
#[derive(Debug, Clone, Deserialize, TS)]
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
#[derive(Debug, Clone, Deserialize, TS)]
pub struct ProcData {
    pub proc: u64,
    /// `out` or `err`.
    pub stream: String,
    /// Base64.
    pub data: String,
}

/// A process ended; `code` is none when a signal ended it. One `proc.run`
/// started says what it wrote (a pipe's output came as `proc.data`).
#[derive(Debug, Clone, Deserialize, TS)]
pub struct ProcExit {
    pub proc: u64,
    pub code: Option<i32>,
    #[serde(default)]
    pub stdout: String,
    #[serde(default)]
    pub stderr: String,
}

/// Terminal output: base64 bytes at stream offset `at`.
#[derive(Debug, Clone, Deserialize, TS)]
pub struct TermData {
    pub term: u64,
    pub at: u64,
    pub data: String,
}

/// A terminal's colors changed: the workspace's, or those its program set.
#[derive(Debug, Clone, Deserialize, TS)]
pub struct TermColors {
    pub term: u64,
    pub colors: TermPaneColors,
}

/// What an event is about, for routing it to whoever follows that.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Route {
    Proc(u64),
    Term(u64),
    Doc(u64),
    /// A project search this client started (`search.begin`).
    Search(u64),
    /// A path this client watches (`fs.watch`): its `fs.changed` events.
    Watch(u64),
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
    /// The colors a terminal is drawn in changed.
    TermColors(TermColors),
    SearchFound(SearchFound),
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
            Some("term.colors") => read(&v).map(Event::TermColors),
            Some("search.found") => read(&v).map(Event::SearchFound),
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
            Event::TermColors(c) => Some(Route::Term(c.term)),
            Event::SearchFound(f) => Some(Route::Search(f.search)),
            Event::Other(v) => {
                let id = |k: &str| v.get(k).and_then(Value::as_u64);
                match v.get("ev").and_then(Value::as_str)? {
                    e if e.starts_with("doc.") => id("doc").map(Route::Doc),
                    e if e.starts_with("term.") => id("term").map(Route::Term),
                    "fs.changed" => id("watch").map(Route::Watch),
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
            "op": "workspace.set", "client": 3, "workspace": "ws-1", "name": null
        }))
        .unwrap();
        assert_eq!(set.name, Some(None), "null clears the name");
        assert_eq!(set.folder, None);
        let set: WorkspaceSet =
            serde_json::from_value(json!({"workspace": "ws-1", "name": "w"})).unwrap();
        assert_eq!(set.name, Some(Some("w".to_string())));
        let set: WorkspaceSet = serde_json::from_value(json!({"workspace": "ws-1"})).unwrap();
        assert_eq!(set.name, None, "absent leaves it");

        // A null option reads as its default, as an absent one.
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
            "ops": [{"t": "ins", "pos": 1, "text": ["x"], "nl": 0}, {"t": "del", "pos": 0, "len": 1, "nl": 0}],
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
        let changed = Event::parse(json!({"ev": "fs.changed", "watch": 4, "path": "/a"}));
        assert_eq!(changed.route(), Some(Route::Watch(4)));
        let other = Event::parse(json!({"ev": "workspace.status", "workspace": "ws-1"}));
        assert_eq!(other.route(), None);
    }

    #[test]
    fn every_operation_is_declared_once_with_how_it_is_carried() {
        let mut names: Vec<_> = OPERATIONS.iter().map(|o| o.name).collect();
        names.sort_unstable();
        let n = names.len();
        names.dedup();
        assert_eq!(names.len(), n, "an operation declared twice");
        assert_eq!(operation(DocEdit::OP).map(|o| o.ordered), Some(true));
        assert_eq!(operation(DocText::OP).map(|o| o.ordered), Some(false));
        assert!(ordered().contains(&SettingsSave::OP));
        assert_eq!(operation(ProcRun::OP).map(|o| o.runs), Some(true));
        assert_eq!(operation(ProcKill::OP).map(|o| o.runs), Some(false));
        assert!(operation("no.such").is_none());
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
            json!({"doc": 1, "base": 4, "ops": [{"t": "ins", "pos": 0, "text": ["a"]}]})
        );
    }
}
