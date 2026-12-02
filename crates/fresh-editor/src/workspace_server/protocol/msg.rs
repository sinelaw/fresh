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
#[derive(Debug, Clone, Default, Serialize)]
pub struct Hello {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<u64>,
}
request!(Hello, "hello", HelloReply);

#[derive(Debug, Clone, Deserialize)]
pub struct HelloReply {
    pub client: u64,
    /// The workspace the client views; none when it views none.
    pub workspace: Option<WorkspaceHello>,
}

/// A workspace as a client viewing it starts from.
#[derive(Debug, Clone, Deserialize)]
pub struct WorkspaceHello {
    pub id: u64,
    pub name: String,
    pub root: String,
    pub trusted: bool,
}

/// Open the folder `root` on the server's machine as a workspace (or give
/// the one already open there).
#[derive(Debug, Clone, Serialize)]
pub struct WorkspaceOpen {
    pub root: String,
    pub trusted: bool,
}
request!(WorkspaceOpen, "workspace.open", WorkspaceOpened);

#[derive(Debug, Clone, Deserialize)]
pub struct WorkspaceOpened {
    pub workspace: WorkspaceEntry,
}

#[derive(Debug, Clone, Deserialize)]
pub struct WorkspaceEntry {
    pub id: u64,
    pub root: String,
}

/// Trust the client's workspace: processes, terminals and language servers
/// may run.
#[derive(Debug, Clone, Default, Serialize)]
pub struct WorkspaceTrust {}
request!(WorkspaceTrust, "workspace.trust", Value);

// ---- the editor's keymap and settings --------------------------------------

/// The keys the editor acts on in a buffer: the active keymap with the
/// user's own bindings over it, as the editor resolves them (for the
/// workspace the client views, whose project config may choose the keymap).
#[derive(Debug, Clone, Default, Serialize)]
pub struct KeymapGet {}
request!(KeymapGet, "keymap.get", Keymap);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Keymap {
    /// The active keymap's name (`default`, `emacs`, …).
    pub keymap: String,
    /// Every key or chord that does something, single keys first and
    /// fewer modifiers first (the first of an action's keys is the one to
    /// show for it).
    pub bindings: Vec<KeyBinding>,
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
    #[serde(default)]
    pub args: serde_json::Map<String, Value>,
}

/// The editor settings a client has an equivalent of, by name, as the
/// editor's configuration holds them for the workspace the client views.
#[derive(Debug, Clone, Default, Serialize)]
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
#[derive(Debug, Clone, Serialize)]
pub struct SettingsSet {
    pub name: String,
    pub value: Value,
}
request!(SettingsSet, "settings.set", Settings);

// ---- pipes: processes with their standard streams --------------------------

/// The editor's remote agent on the workspace's host, started by the server
/// (its own program, so a restricted workspace may run it): a pipe speaking
/// the agent protocol, whose first line says it is ready.
#[derive(Debug, Clone, Default, Serialize)]
pub struct AgentOpen {}
request!(AgentOpen, "agent.open", PipeOpened);

/// `program` with `args` in `cwd` on the host, its standard streams piped
/// to the client (`proc.data`, `proc.write`).
#[derive(Debug, Clone, Serialize)]
pub struct ProcPipe {
    pub program: String,
    pub args: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cwd: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub env: Vec<(String, String)>,
}
request!(ProcPipe, "proc.pipe", PipeOpened);

#[derive(Debug, Clone, Deserialize)]
pub struct PipeOpened {
    pub proc: u64,
}

/// Bytes for a pipe's standard input, base64.
#[derive(Debug, Clone, Serialize)]
pub struct ProcWrite {
    pub proc: u64,
    pub data: String,
}
request!(ProcWrite, "proc.write", Empty);

/// End a pipe's standard input.
#[derive(Debug, Clone, Serialize)]
pub struct ProcCloseStdin {
    pub proc: u64,
}
request!(ProcCloseStdin, "proc.close_stdin", Empty);

/// Stop a process (a pipe or a `proc.run`) with its process group.
#[derive(Debug, Clone, Serialize)]
pub struct ProcKill {
    pub proc: u64,
}
request!(ProcKill, "proc.kill", Killed);

#[derive(Debug, Clone, Deserialize)]
pub struct Killed {
    pub killed: bool,
}

// ---- terminals -------------------------------------------------------------

/// A terminal on the host: the user's shell, or `command` (a shell command
/// line) in it.
#[derive(Debug, Clone, Serialize)]
pub struct TermOpen {
    pub cols: u16,
    pub rows: u16,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub command: Option<String>,
}
request!(TermOpen, "term.open", TermOpened);

#[derive(Debug, Clone, Deserialize)]
pub struct TermOpened {
    pub term: u64,
}

/// Input for a terminal: `data` as text, or `data64` as base64 bytes.
#[derive(Debug, Clone, Serialize)]
pub struct TermInput {
    pub term: u64,
    pub data: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub data64: Option<String>,
}
request!(TermInput, "term.input", Empty);

#[derive(Debug, Clone, Serialize)]
pub struct TermResize {
    pub term: u64,
    pub cols: u16,
    pub rows: u16,
}
request!(TermResize, "term.resize", Empty);

#[derive(Debug, Clone, Serialize)]
pub struct TermClose {
    pub term: u64,
}
request!(TermClose, "term.close", Empty);

// ---- documents -------------------------------------------------------------

/// Open (or join) the document of the file at `path`.
#[derive(Debug, Clone, Serialize)]
pub struct DocOpen {
    pub path: String,
}
request!(DocOpen, "doc.open", DocInfo);

/// What a document is, at a version.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DocInfo {
    pub doc: u64,
    pub path: Option<String>,
    /// Kept for its unsaved text, with no file yet.
    #[serde(default)]
    pub untitled: Option<u64>,
    pub len: usize,
    pub version: u64,
    /// Its line count, once known (a large file's is counted in the
    /// background).
    #[serde(default)]
    pub lines: Option<usize>,
    /// Too large to be held whole: read from disk as it is viewed.
    #[serde(default)]
    pub large: bool,
    #[serde(default)]
    pub modified: bool,
    #[serde(default)]
    pub language: Option<String>,
    #[serde(default)]
    pub syntax: Option<String>,
    #[serde(default)]
    pub comment: Option<String>,
    #[serde(default)]
    pub encoding: String,
    #[serde(default)]
    pub line_ending: String,
    #[serde(default)]
    pub readonly: bool,
}

/// The text between two byte offsets, and the version it is of.
#[derive(Debug, Clone, Serialize)]
pub struct DocText {
    pub doc: u64,
    pub start: usize,
    pub end: usize,
}
request!(DocText, "doc.text", Text);

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Text {
    pub text: String,
    pub version: u64,
}

/// An edit made against version `base`.
#[derive(Debug, Clone, Serialize)]
pub struct DocEdit {
    pub doc: u64,
    pub base: u64,
    pub ops: Vec<Prim>,
}
request!(DocEdit, "doc.edit", Edited);

#[derive(Debug, Clone, Deserialize)]
pub struct Edited {
    pub version: u64,
}

/// Write the document to its file; `force` over a change made on disk.
#[derive(Debug, Clone, Serialize)]
pub struct DocSave {
    pub doc: u64,
    pub force: bool,
}
request!(DocSave, "doc.save", DocInfo);

/// The format the next save writes the document in: a client's buffer's
/// (the editor's encoding and line-ending commands change its buffer's).
#[derive(Debug, Clone, Serialize)]
pub struct DocAdoptFormat {
    pub doc: u64,
    /// An encoding's name, as `doc.info` gives it.
    pub encoding: String,
    /// A line ending's name, as `doc.info` gives it.
    pub line_ending: String,
}
request!(DocAdoptFormat, "doc.adopt_format", Value);

/// Whether a change of the file on disk replaces the document's text while
/// it has no unsaved edits (else the change is reported).
#[derive(Debug, Clone, Serialize)]
pub struct DocSetAutoRevert {
    pub doc: u64,
    pub on: bool,
}
request!(DocSetAutoRevert, "doc.set_auto_revert", Value);

/// Whether the document's file changed on disk since it was loaded or last
/// saved, by the editor's rule.
#[derive(Debug, Clone, Serialize)]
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
#[derive(Debug, Clone, Serialize)]
pub struct DocSavedExternally {
    pub doc: u64,
}
request!(DocSavedExternally, "doc.saved_externally", DocInfo);

/// A client's own save of the document failed part-way through writing
/// `path`, leaving it at `mtime_ms`: no one else's change.
#[derive(Debug, Clone, Serialize)]
pub struct DocTornWrite {
    pub doc: u64,
    pub path: String,
    pub mtime_ms: u64,
}
request!(DocTornWrite, "doc.torn_write", Value);

/// Replace the document's text, every client's unsaved edits included,
/// with its file's (sent to every client as edits).
#[derive(Debug, Clone, Serialize)]
pub struct DocReload {
    pub doc: u64,
}
request!(DocReload, "doc.reload", Value);

/// Stop holding the document; `discard` gives up unsaved edits when no
/// other client holds it.
#[derive(Debug, Clone, Serialize)]
pub struct DocClose {
    pub doc: u64,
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
