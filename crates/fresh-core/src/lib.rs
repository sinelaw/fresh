use serde::{Deserialize, Serialize};

// `#[derive(TS)]` describes a plugin API type for `fresh.d.ts`. With the `ts`
// feature (which the `fresh.d.ts` generator turns on) it is ts-rs's derive;
// without it, a no-op stand-in that accepts the same `#[ts(...)]` attributes,
// so other builds do not need ts-rs.
#[cfg(not(feature = "ts"))]
pub(crate) use fresh_plugin_api_macros::TS;
#[cfg(feature = "ts")]
pub(crate) use ts_rs::TS;

/// Unique identifier for a cursor
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct CursorId(pub usize);

impl CursorId {
    /// Sentinel value used for inverse events during undo/redo
    /// This indicates that the event shouldn't move any cursor
    pub const UNDO_SENTINEL: CursorId = CursorId(usize::MAX);
}

/// Unique identifier for a split pane (leaf or container)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct SplitId(pub usize);

/// A split pane that displays a buffer (leaf node in the split tree)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct LeafId(pub SplitId);

impl From<LeafId> for SplitId {
    fn from(id: LeafId) -> Self {
        id.0
    }
}

/// A split container that holds two children (internal node in the split tree)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ContainerId(pub SplitId);

impl From<ContainerId> for SplitId {
    fn from(id: ContainerId) -> Self {
        id.0
    }
}

/// Unique identifier for a buffer
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(transparent)]
#[derive(TS)]
#[ts(export)]
pub struct BufferId(pub usize);

/// Direction of a split
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[ts(export)]
pub enum SplitDirection {
    Horizontal,
    Vertical,
}

pub mod action;
pub mod api;
pub mod command;
pub mod hooks;

/// Unique identifier for a terminal session.
///
/// Ids are allocated from one editor-wide counter shared by every window's
/// terminal manager, so a bare `TerminalId` names at most one terminal in the
/// whole editor: looking it up in a window that doesn't own it finds nothing,
/// never a different terminal that happens to share the number. Ids are not
/// stable across editor runs (a restored terminal gets a fresh id).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize, TS)]
#[ts(export)]
pub struct TerminalId(pub usize);

impl std::fmt::Display for TerminalId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Terminal-{}", self.0)
    }
}

/// A window's id: the durable identity (`ws-…`) of its workspace — a
/// project-rooted unit of editor state (file tree, language servers,
/// splits, buffers) the user switches between as a whole. It is unique
/// across processes and machines and kept across restarts, so it still
/// names the same workspace after the editor comes back.
// Workspace files, recovery entries and the workspace server's registry
// are keyed by it, and requests name a workspace by it
// (`docs/internal/orchestrator-sessions-design.md`). Minted by
// `WindowId::generate`; read from the wire, a URL or a workspace file by
// `WindowId::from_string` (serde reads it as a plain string through it).
// Orchestrator presents windows as "agent sessions" in its UX; internally
// they are windows, apart from Fresh's workspace-recovery and config-layer
// "session" concepts.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, TS)]
#[serde(transparent)]
#[ts(export)]
pub struct WindowId(String);

impl WindowId {
    /// A new id, unique across processes and machines.
    pub fn generate() -> WindowId {
        use std::sync::atomic::{AtomicU64, Ordering};
        static SEQ: AtomicU64 = AtomicU64::new(0);
        let nanos = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0);
        WindowId(format!(
            "ws-{:x}-{:x}",
            nanos,
            SEQ.fetch_add(1, Ordering::Relaxed)
        ))
    }

    /// The id written `s` (in a request, a URL, a workspace file).
    pub fn from_string(s: impl Into<String>) -> WindowId {
        WindowId(s.into())
    }

    /// As written.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl<'de> Deserialize<'de> for WindowId {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        String::deserialize(d).map(WindowId::from_string)
    }
}

impl std::fmt::Display for WindowId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::borrow::Borrow<str> for WindowId {
    fn borrow(&self) -> &str {
        &self.0
    }
}

/// A terminal together with the window that owns it.
///
/// `TerminalId`s are unique editor-wide, so the bare id never collides
/// across windows. This pair is the *routing* tag: layers that must act on
/// the terminal without already holding its window — most importantly the
/// async PTY-output and exit messages routed through the main loop — use
/// `window` to reach the owning window directly instead of searching every
/// window for the id.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct WindowTerminalId {
    pub window: WindowId,
    pub terminal: TerminalId,
}

impl WindowTerminalId {
    pub fn new(window: WindowId, terminal: TerminalId) -> Self {
        Self { window, terminal }
    }
}

impl std::fmt::Display for WindowTerminalId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}/{}", self.window, self.terminal)
    }
}

pub mod arabic_shaping;
pub mod bidi;
pub mod config;
pub mod diff;
pub mod display_width;
pub mod edit_rules;
pub mod escapes;
pub mod file_explorer;
pub mod file_uri;
/// The editor's fuzzy matcher (Quick Open's, the command palette's): here
/// so the web client's WebAssembly module ranks with it too.
pub mod fuzzy;
/// Grapheme clusters: what a cursor steps over.
pub mod grapheme;
/// What the line commands (indent, dedent, Backspace in indentation, Toggle
/// Comment, Sort Lines) do to a line's text.
pub mod line_edit;
// The editor's auto-indentation where no tree-sitter grammar decides (its
// heuristics, per-language regex rules and Pascal's structural indenter),
// over any text (`indent_text`): the editor's buffer, or the web client's.
pub mod indent_heuristic;
pub mod indent_pascal;
pub mod indent_pattern;
pub mod indent_rules;
pub mod indent_text;
pub mod menu;
/// Operational transform over a document's bytes: the server's and both
/// clients' (the web client's through its WebAssembly module).
pub mod ot;
pub mod overlay;
pub mod path_encode;
pub mod plugin_schemas;
pub mod plugin_source;
pub mod scroll_sync;
pub mod services;
/// Where Home goes on a row: the line's indentation, then its start.
pub mod smart_home;
// The text of the status bar's elements, for the editor's and the web
// client's.
pub mod status_text;
pub mod text_property;
/// The editor's word motions over a window of text (Ctrl+Left/Right, word
/// end, vi's `e`, the word at a position): here so the web client's
/// WebAssembly module moves by words as the editor does.
pub mod word_navigation;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn terminal_id_display_format() {
        assert_eq!(TerminalId(0).to_string(), "Terminal-0");
        assert_eq!(TerminalId(42).to_string(), "Terminal-42");
    }

    #[test]
    fn window_id_is_its_stable_id_as_written() {
        let id = WindowId::generate();
        assert!(id.as_str().starts_with("ws-"));
        assert_ne!(id, WindowId::generate(), "unique");
        assert_eq!(WindowId::from_string(id.to_string()), id);
        assert_eq!(serde_json::to_value(&id).unwrap(), id.as_str());
        let read: WindowId = serde_json::from_value(serde_json::json!("ws-1")).unwrap();
        assert_eq!(read, WindowId::from_string("ws-1"));
    }
}
