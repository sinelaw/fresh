use crate::model::buffer::BufferSnapshot;
use crate::model::cursor::GoalColumn;
pub use fresh_core::api::{OverlayColorSpec, OverlayOptions};
pub use fresh_core::overlay::{OverlayHandle, OverlayNamespace};
pub use fresh_core::{BufferId, ContainerId, CursorId, LeafId, SplitDirection, SplitId};
use serde::{Deserialize, Serialize};
use std::ops::Range;
use std::sync::Arc;

/// The text an `Insert` adds or a `Delete` removes.
///
/// A buffer can hold bytes that are not UTF-8: a file opened as UTF-8 that
/// isn't, or an encoding reload. Undo puts back what a `Delete` recorded, so
/// a `String` made with `from_utf8_lossy` would put back U+FFFD instead of
/// the byte that was there, and the next save writes it (#3652). The exact
/// bytes are kept beside a lossy rendering of them, which is what readers
/// that want text (LSP, plugins, line counting) see through `Deref`.
///
/// `len` and `as_bytes` are the exact bytes: they are what the buffer holds.
#[derive(Clone, Default, PartialEq, Eq)]
pub struct EditText {
    /// The text, with any invalid sequence replaced by U+FFFD.
    text: String,
    /// The exact bytes, when they are not valid UTF-8 (`text` is then lossy).
    raw: Option<Box<[u8]>>,
}

impl EditText {
    /// Text from bytes taken out of a buffer, kept exactly as they were.
    pub fn from_bytes(bytes: Vec<u8>) -> Self {
        match String::from_utf8(bytes) {
            Ok(text) => Self { text, raw: None },
            Err(e) => {
                let bytes = e.into_bytes();
                Self {
                    text: String::from_utf8_lossy(&bytes).into_owned(),
                    raw: Some(bytes.into_boxed_slice()),
                }
            }
        }
    }

    /// The exact bytes.
    pub fn as_bytes(&self) -> &[u8] {
        self.raw.as_deref().unwrap_or(self.text.as_bytes())
    }

    /// Length of the exact bytes.
    pub fn len(&self) -> usize {
        self.as_bytes().len()
    }

    pub fn is_empty(&self) -> bool {
        self.as_bytes().is_empty()
    }

    /// The text, lossy when the bytes are not UTF-8.
    pub fn as_str(&self) -> &str {
        &self.text
    }
}

impl std::ops::Deref for EditText {
    type Target = str;
    fn deref(&self) -> &str {
        &self.text
    }
}

impl From<String> for EditText {
    fn from(text: String) -> Self {
        Self { text, raw: None }
    }
}

impl From<&str> for EditText {
    fn from(text: &str) -> Self {
        Self::from(text.to_string())
    }
}

impl From<&String> for EditText {
    fn from(text: &String) -> Self {
        Self::from(text.clone())
    }
}

impl PartialEq<str> for EditText {
    fn eq(&self, other: &str) -> bool {
        self.as_bytes() == other.as_bytes()
    }
}

impl PartialEq<&str> for EditText {
    fn eq(&self, other: &&str) -> bool {
        self.as_bytes() == other.as_bytes()
    }
}

impl PartialEq<String> for EditText {
    fn eq(&self, other: &String) -> bool {
        self.as_bytes() == other.as_bytes()
    }
}

impl std::fmt::Debug for EditText {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.raw {
            None => std::fmt::Debug::fmt(&self.text, f),
            Some(raw) => write!(f, "{:?}", String::from_utf8_lossy(raw)),
        }
    }
}

impl std::fmt::Display for EditText {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.text)
    }
}

/// UTF-8 text serializes as a plain string, as `String` did, so existing
/// event logs read back unchanged; other bytes serialize as `{"bytes": [..]}`.
#[derive(Serialize, Deserialize)]
#[serde(untagged)]
enum EditTextRepr {
    Text(String),
    Bytes { bytes: Vec<u8> },
}

impl Serialize for EditText {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match &self.raw {
            None => serializer.serialize_str(&self.text),
            Some(raw) => EditTextRepr::Bytes {
                bytes: raw.to_vec(),
            }
            .serialize(serializer),
        }
    }
}

impl<'de> Deserialize<'de> for EditText {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Ok(match EditTextRepr::deserialize(deserializer)? {
            EditTextRepr::Text(text) => Self::from(text),
            EditTextRepr::Bytes { bytes } => Self::from_bytes(bytes),
        })
    }
}

/// Core event types representing all possible state changes
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum Event {
    /// Insert text at a position
    Insert {
        position: usize,
        text: EditText,
        cursor_id: CursorId,
    },

    /// Delete a range of text
    Delete {
        range: Range<usize>,
        deleted_text: EditText,
        cursor_id: CursorId,
    },

    /// Move a cursor to a new position
    MoveCursor {
        cursor_id: CursorId,
        old_position: usize,
        new_position: usize,
        old_anchor: Option<usize>,
        new_anchor: Option<usize>,
        old_sticky_column: Option<GoalColumn>,
        new_sticky_column: Option<GoalColumn>,
    },

    /// Add a new cursor
    AddCursor {
        cursor_id: CursorId,
        position: usize,
        anchor: Option<usize>,
        /// The cursor's goal column. Past the end of its line, with virtual
        /// space on, this is what places it there.
        #[serde(default)]
        sticky_column: Option<GoalColumn>,
    },

    /// Remove a cursor (stores cursor state for undo)
    RemoveCursor {
        cursor_id: CursorId,
        position: usize,
        anchor: Option<usize>,
        #[serde(default)]
        sticky_column: Option<GoalColumn>,
    },

    /// Scroll the viewport
    Scroll {
        line_offset: isize,
    },

    /// Center the viewport on the cursor
    Recenter,

    /// Set the anchor (selection start) for a cursor
    SetAnchor {
        cursor_id: CursorId,
        position: usize,
    },

    /// Cancel the anchor (reset the selection on cursor move)
    CancelAnchor {
        cursor_id: CursorId,
    },

    /// Clear the anchor and reset deselect_on_move for a cursor
    /// Used to cancel Emacs mark mode
    ClearAnchor {
        cursor_id: CursorId,
    },

    /// Change mode (if implementing modal editing)
    ChangeMode {
        mode: String,
    },

    /// Add an overlay (for decorations like underlines, highlights)
    AddOverlay {
        namespace: Option<OverlayNamespace>,
        range: Range<usize>,
        face: OverlayFace,
        priority: i32,
        message: Option<String>,
        /// Whether to extend the overlay's background to the end of the visual line
        extend_to_line_end: bool,
        /// Optional URL for OSC 8 terminal hyperlinks
        url: Option<String>,
    },

    /// Remove overlay by handle
    RemoveOverlay {
        handle: OverlayHandle,
    },

    /// Remove all overlays in a range
    RemoveOverlaysInRange {
        range: Range<usize>,
    },

    /// Clear all overlays in a namespace
    ClearNamespace {
        namespace: OverlayNamespace,
    },

    /// Clear all overlays
    ClearOverlays,

    /// Show a popup
    ShowPopup {
        popup: PopupData,
    },

    /// Hide the topmost popup
    HidePopup,

    /// Clear all popups
    ClearPopups,

    /// Navigate popup selection (for list popups)
    PopupSelectNext,
    PopupSelectPrev,
    PopupPageDown,
    PopupPageUp,

    /// Margin events
    /// Add a margin annotation
    AddMarginAnnotation {
        line: usize,
        position: MarginPositionData,
        content: MarginContentData,
        annotation_id: Option<String>,
    },

    /// Remove margin annotation by ID
    RemoveMarginAnnotation {
        annotation_id: String,
    },

    /// Remove all margin annotations at a specific line
    RemoveMarginAnnotationsAtLine {
        line: usize,
        position: MarginPositionData,
    },

    /// Clear all margin annotations in a position
    ClearMarginPosition {
        position: MarginPositionData,
    },

    /// Clear all margin annotations
    ClearMargins,

    /// Enable/disable line numbers
    SetLineNumbers {
        enabled: bool,
    },

    /// Split view events
    /// Split the active pane
    SplitPane {
        direction: SplitDirection,
        new_buffer_id: BufferId,
        ratio: f32,
    },

    /// Close a split pane
    CloseSplit {
        split_id: SplitId,
    },

    /// Set the active split pane
    SetActiveSplit {
        split_id: SplitId,
    },

    /// Adjust the split ratio
    AdjustSplitRatio {
        split_id: SplitId,
        delta: f32,
    },

    /// Navigate to next split
    NextSplit,

    /// Navigate to previous split
    PrevSplit,

    /// Cycle through the next pane (split + tab) across all splits in the
    /// active window.
    NextPane,

    /// Cycle through the previous pane (split + tab) across all splits in
    /// the active window.
    PrevPane,

    /// Batch of events that should be undone/redone atomically
    /// Used for multi-cursor operations where all cursors perform the same action
    Batch {
        events: Vec<Event>,
        description: String,
    },

    /// Efficient bulk edit that stores tree snapshots for O(1) undo/redo
    /// Used for multi-cursor operations, toggle comment, indent/dedent, etc.
    /// This avoids O(n²) complexity by applying all edits in a single tree pass.
    ///
    /// Key insight: PieceTree uses Arc<PieceTreeNode> (persistent data structure),
    /// so storing trees for undo/redo is O(1) (Arc clone), not O(n) (content copy).
    BulkEdit {
        /// Buffer state before the edit (for undo)
        #[serde(skip)]
        old_snapshot: Option<Arc<BufferSnapshot>>,
        /// Buffer state after the edit (for redo)
        #[serde(skip)]
        new_snapshot: Option<Arc<BufferSnapshot>>,
        /// Cursor states before the edit
        old_cursors: Vec<(CursorId, usize, Option<usize>)>,
        /// Cursor states after the edit
        new_cursors: Vec<(CursorId, usize, Option<usize>)>,
        /// Human-readable description
        description: String,
        /// Edit operations as (position, delete_len, insert_len), sorted descending by position.
        /// Used to replay marker adjustments on undo/redo:
        /// - On redo: replayed as-is (same adjustments as the forward path)
        /// - On undo: inverse() swaps del_len/ins_len (reverse adjustments)
        #[serde(default)]
        edits: Vec<(usize, usize, usize)>,
        /// Marker positions displaced by deletions: (marker_id_raw, original_byte_position).
        /// On undo, after marker adjustments, these markers are restored to their
        /// original positions. This fixes the limitation where markers inside a
        /// deleted range collapse and can't be precisely restored by undo.
        #[serde(default)]
        displaced_markers: Vec<(u64, usize)>,
    },
}

/// Overlay face data for events (must be serializable)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum OverlayFace {
    Underline {
        color: (u8, u8, u8), // RGB color
        style: UnderlineStyle,
    },
    Background {
        color: (u8, u8, u8),
    },
    Foreground {
        color: (u8, u8, u8),
    },
    /// Full style with theme-aware colors
    ///
    /// Uses OverlayOptions which supports both RGB colors and theme keys.
    /// Theme keys are resolved at render time.
    Style {
        options: OverlayOptions,
    },
}

impl OverlayFace {
    /// Create an OverlayFace from OverlayOptions
    pub fn from_options(options: OverlayOptions) -> Self {
        OverlayFace::Style { options }
    }
}

/// Underline style for overlays
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum UnderlineStyle {
    Straight,
    Wavy,
    Dotted,
    Dashed,
}

/// What kind of popup this is — determines input handling behavior.
///
/// This replaces the old approach of inferring popup kind from the title string,
/// which broke when titles were translated to non-English locales.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum PopupKindHint {
    /// LSP completion popup - supports type-to-filter, Tab/Enter accept
    Completion,
    /// Generic list popup - navigate and select
    #[default]
    List,
    /// Generic text popup - read-only
    Text,
}

/// Popup data for events (must be serializable)
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PopupData {
    /// Popup kind — determines input handling behavior.
    #[serde(default)]
    pub kind: PopupKindHint,
    pub title: Option<String>,
    /// Optional description text shown above the content
    #[serde(default)]
    pub description: Option<String>,
    #[serde(default)]
    pub transient: bool,
    pub content: PopupContentData,
    pub position: PopupPositionData,
    pub width: u16,
    pub max_height: u16,
    pub bordered: bool,
}

/// Popup content for events
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum PopupContentData {
    Text(Vec<String>),
    List {
        items: Vec<PopupListItemData>,
        selected: usize,
    },
}

/// Popup list item for events
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PopupListItemData {
    /// What this row is, unique in its list; the row is keyed by it. See
    /// `PopupListItem::id`.
    pub id: String,
    pub text: String,
    pub detail: Option<String>,
    pub icon: Option<String>,
    pub data: Option<String>,
}

/// Popup position for events
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum PopupPositionData {
    AtCursor,
    BelowCursor,
    AboveCursor,
    Fixed { x: u16, y: u16 },
    Centered,
    BottomRight,
}

/// Margin position for events
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum MarginPositionData {
    Left,
    Right,
}

/// Margin content for events
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum MarginContentData {
    Text(String),
    Symbol {
        text: String,
        color: Option<(u8, u8, u8)>, // RGB color
    },
    Empty,
}

impl Event {
    /// Add `cursor` under `cursor_id`, carrying every part of its state the
    /// event records — so a new field cannot be left out at one call site.
    pub fn add_cursor(cursor_id: CursorId, cursor: &crate::model::cursor::Cursor) -> Self {
        Self::AddCursor {
            cursor_id,
            position: cursor.position,
            anchor: cursor.anchor,
            sticky_column: cursor.sticky_column,
        }
    }

    /// Remove the cursor `cursor_id`, recording `cursor` (its state now) so
    /// undo restores it as it was.
    pub fn remove_cursor(cursor_id: CursorId, cursor: &crate::model::cursor::Cursor) -> Self {
        Self::RemoveCursor {
            cursor_id,
            position: cursor.position,
            anchor: cursor.anchor,
            sticky_column: cursor.sticky_column,
        }
    }

    /// Returns the inverse event for undo functionality
    /// Uses UNDO_SENTINEL cursor_id to avoid moving the cursor during undo
    pub fn inverse(&self) -> Option<Self> {
        match self {
            Self::Insert { position, text, .. } => {
                let range = *position..(position + text.len());
                Some(Self::Delete {
                    range,
                    deleted_text: text.clone(),
                    cursor_id: CursorId::UNDO_SENTINEL,
                })
            }
            Self::Delete {
                range,
                deleted_text,
                ..
            } => Some(Self::Insert {
                position: range.start,
                text: deleted_text.clone(),
                cursor_id: CursorId::UNDO_SENTINEL,
            }),
            Self::Batch {
                events,
                description,
            } => {
                // Invert all events in the batch in reverse order
                let inverted: Option<Vec<Self>> =
                    events.iter().rev().map(|e| e.inverse()).collect();

                inverted.map(|inverted_events| Self::Batch {
                    events: inverted_events,
                    description: format!("Undo: {}", description),
                })
            }
            Self::AddCursor {
                cursor_id,
                position,
                anchor,
                sticky_column,
            } => {
                // To undo adding a cursor, we remove it (store its state for redo)
                Some(Self::RemoveCursor {
                    sticky_column: *sticky_column,
                    cursor_id: *cursor_id,
                    position: *position,
                    anchor: *anchor,
                })
            }
            Self::RemoveCursor {
                cursor_id,
                position,
                anchor,
                sticky_column,
            } => {
                // To undo removing a cursor, we add it back
                Some(Self::AddCursor {
                    sticky_column: *sticky_column,
                    cursor_id: *cursor_id,
                    position: *position,
                    anchor: *anchor,
                })
            }
            Self::MoveCursor {
                cursor_id,
                old_position,
                new_position,
                old_anchor,
                new_anchor,
                old_sticky_column,
                new_sticky_column,
            } => {
                // Invert by swapping old and new positions
                Some(Self::MoveCursor {
                    cursor_id: *cursor_id,
                    old_position: *new_position,
                    new_position: *old_position,
                    old_anchor: *new_anchor,
                    new_anchor: *old_anchor,
                    old_sticky_column: *new_sticky_column,
                    new_sticky_column: *old_sticky_column,
                })
            }
            Self::AddOverlay { .. } => {
                // Overlays are ephemeral decorations, not undoable
                None
            }
            Self::RemoveOverlay { .. } => {
                // Overlays are ephemeral decorations, not undoable
                None
            }
            Self::ClearNamespace { .. } => {
                // Overlays are ephemeral decorations, not undoable
                None
            }
            Self::Scroll { line_offset } => Some(Self::Scroll {
                line_offset: -line_offset,
            }),
            Self::ChangeMode { mode: _ } => {
                // Can't invert without knowing old mode
                None
            }
            Self::BulkEdit {
                old_snapshot,
                new_snapshot,
                old_cursors,
                new_cursors,
                description,
                edits,
                displaced_markers,
            } => {
                // Inverse swaps both snapshots, cursor states, and edit directions.
                // Swapping del_len/ins_len makes undo apply reverse marker adjustments.
                let inverted_edits: Vec<(usize, usize, usize)> = edits
                    .iter()
                    .map(|(pos, del_len, ins_len)| (*pos, *ins_len, *del_len))
                    .collect();

                Some(Self::BulkEdit {
                    old_snapshot: new_snapshot.clone(),
                    new_snapshot: old_snapshot.clone(),
                    old_cursors: new_cursors.clone(),
                    new_cursors: old_cursors.clone(),
                    description: format!("Undo: {}", description),
                    edits: inverted_edits,
                    // displaced_markers only applies to undo (restoring original positions).
                    // The redo direction doesn't need them — forward adjustments are correct.
                    // We pass them through so undo can use them.
                    displaced_markers: displaced_markers.clone(),
                })
            }
            // Other events (popups, margins, splits, etc.) are not automatically invertible
            _ => None,
        }
    }

    /// Returns true if this event modifies the buffer content
    pub fn modifies_buffer(&self) -> bool {
        match self {
            Self::Insert { .. } | Self::Delete { .. } | Self::BulkEdit { .. } => true,
            Self::Batch { events, .. } => events.iter().any(|e| e.modifies_buffer()),
            _ => false,
        }
    }

    /// Returns true if this event is a write action (modifies state in a way that should be undoable)
    /// Returns false for readonly actions like cursor movement, scrolling, viewport changes, etc.
    ///
    /// Write actions include:
    /// - Buffer modifications (Insert, Delete)
    /// - Cursor structure changes (AddCursor, RemoveCursor)
    /// - Batches containing write actions
    ///
    /// Readonly actions include:
    /// - Cursor movement (MoveCursor)
    /// - Scrolling and viewport changes (Scroll, Recenter)
    /// - UI events (overlays, popups, margins, mode changes, etc.)
    pub fn is_write_action(&self) -> bool {
        match self {
            // Buffer modifications are write actions
            Self::Insert { .. } | Self::Delete { .. } | Self::BulkEdit { .. } => true,

            // Adding/removing cursors are write actions (structural changes)
            Self::AddCursor { .. } | Self::RemoveCursor { .. } => true,

            // Batches are write actions if they contain any write actions
            Self::Batch { events, .. } => events.iter().any(|e| e.is_write_action()),

            // All other events are readonly (movement, scrolling, UI, etc.)
            _ => false,
        }
    }

    /// Returns the cursor ID associated with this event, if any
    pub fn cursor_id(&self) -> Option<CursorId> {
        match self {
            Self::Insert { cursor_id, .. }
            | Self::Delete { cursor_id, .. }
            | Self::MoveCursor { cursor_id, .. }
            | Self::AddCursor { cursor_id, .. }
            | Self::RemoveCursor { cursor_id, .. } => Some(*cursor_id),
            _ => None,
        }
    }
}

/// A log entry containing an event and metadata
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LogEntry {
    /// The event
    pub event: Event,

    /// Timestamp when the event occurred (milliseconds since epoch)
    pub timestamp: u64,

    /// Optional description for debugging
    pub description: Option<String>,

    /// Markers displaced by deletions in this event.
    /// Stored as (marker_id_raw, original_byte_position).
    /// When this event is undone, the inverse Insert restores these markers
    /// to their exact original positions.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub displaced_markers: Vec<(u64, usize)>,

    /// Undo-group id. Entries sharing the same id are undone/redone as a
    /// single atomic unit (e.g. a whole macro replay). `None` means the entry
    /// stands on its own. Runtime-only — not persisted, so reloaded logs fall
    /// back to per-entry undo.
    #[serde(skip)]
    pub group_id: Option<u64>,
}

impl LogEntry {
    pub fn new(event: Event) -> Self {
        Self {
            event,
            timestamp: std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_millis() as u64,
            description: None,
            displaced_markers: Vec::new(),
            group_id: None,
        }
    }

    pub fn with_description(mut self, description: String) -> Self {
        self.description = Some(description);
        self
    }
}

/// Snapshot of editor state for fast undo/redo
#[derive(Debug, Clone)]
pub struct Snapshot {
    /// Index in the event log where this snapshot was taken
    pub log_index: usize,

    /// Buffer content at this point (stored as ChunkTree reference)
    /// For now we'll use a placeholder - will be filled in when we implement Buffer
    pub buffer_state: (),

    /// Cursor positions at this point
    pub cursor_positions: Vec<(CursorId, usize, Option<usize>)>,
}

/// The event log - append-only log of all events
pub struct EventLog {
    /// All logged events
    entries: Vec<LogEntry>,

    /// Current position in the log (for undo/redo)
    current_index: usize,

    /// Periodic snapshots for fast seeking
    snapshots: Vec<Snapshot>,

    /// How often to create snapshots (every N events)
    snapshot_interval: usize,

    /// Optional file for streaming events to disk (runtime only)
    #[cfg(feature = "runtime")]
    stream_file: Option<std::fs::File>,

    /// Index at which the buffer was last saved (for tracking modified status)
    /// When current_index equals saved_at_index, the buffer is not modified
    saved_at_index: Option<usize>,

    /// Monotonic allocator for undo-group ids.
    next_group_id: u64,

    /// Id tagged onto appended entries while an undo group is open.
    current_group: Option<u64>,

    /// Nesting depth of open undo groups. The group is closed (and a fresh id
    /// allocated for the next group) only when this returns to zero.
    group_depth: u32,
    /// Whether the last thing to happen to the log was a typed character
    /// (see [`Self::append_typed`]), which the next one may then join.
    typing_run: bool,
}

impl EventLog {
    /// Create a new empty event log
    pub fn new() -> Self {
        Self {
            entries: Vec::new(),
            current_index: 0,
            snapshots: Vec::new(),
            snapshot_interval: 100,
            #[cfg(feature = "runtime")]
            stream_file: None,
            saved_at_index: Some(0), // New buffer starts at "saved" state (index 0)
            next_group_id: 0,
            current_group: None,
            group_depth: 0,
            typing_run: false,
        }
    }

    /// Open an undo group. All write actions appended until the matching
    /// [`Self::end_undo_group`] are reverted/reapplied together as one unit.
    /// Nestable: only the outermost begin/end pair establishes the group.
    pub fn begin_undo_group(&mut self) {
        if self.group_depth == 0 {
            self.current_group = Some(self.next_group_id);
            self.next_group_id += 1;
        }
        self.group_depth += 1;
    }

    /// Close the undo group opened by [`Self::begin_undo_group`].
    pub fn end_undo_group(&mut self) {
        if self.group_depth > 0 {
            self.group_depth -= 1;
            if self.group_depth == 0 {
                self.current_group = None;
            }
        }
    }

    /// Mark the current position as the saved point
    /// Call this when the buffer is saved to disk
    pub fn mark_saved(&mut self) {
        self.saved_at_index = Some(self.current_index);
        self.typing_run = false;
    }

    /// Invalidate the saved position so the buffer is always considered modified.
    /// Call this after hot exit recovery, where the buffer content differs from
    /// disk but the event log has no record of the changes.
    pub fn clear_saved_position(&mut self) {
        self.saved_at_index = None;
    }

    /// Check if the buffer is at the saved position (not modified)
    /// Returns true if we're at the saved position OR if all events between
    /// saved_at_index and current_index are readonly (don't modify buffer content)
    pub fn is_at_saved_position(&self) -> bool {
        match self.saved_at_index {
            None => false,
            Some(saved_idx) if saved_idx == self.current_index => true,
            Some(saved_idx) => {
                // Check if all events between saved position and current position
                // are readonly (don't modify buffer content)
                let (start, end) = if saved_idx < self.current_index {
                    (saved_idx, self.current_index)
                } else {
                    (self.current_index, saved_idx)
                };

                // All events in range [start, end) must be readonly
                self.entries[start..end]
                    .iter()
                    .all(|entry| !entry.event.modifies_buffer())
            }
        }
    }

    /// Enable streaming events to a file (runtime only)
    #[cfg(feature = "runtime")]
    pub fn enable_streaming<P: AsRef<std::path::Path>>(&mut self, path: P) -> std::io::Result<()> {
        use std::io::Write;

        let mut file = std::fs::OpenOptions::new()
            .create(true)
            .write(true)
            .truncate(true)
            .open(path)?;

        // Write header
        writeln!(file, "# Event Log Stream")?;
        writeln!(file, "# Started at: {}", chrono::Local::now())?;
        writeln!(file, "# Format: JSON Lines (one event per line)")?;
        writeln!(file, "#")?;

        self.stream_file = Some(file);
        Ok(())
    }

    /// Log rendering state (for debugging, runtime only)
    #[cfg(feature = "runtime")]
    pub fn log_render_state(
        &mut self,
        cursor_pos: usize,
        screen_cursor_x: u16,
        screen_cursor_y: u16,
        buffer_len: usize,
    ) {
        if let Some(ref mut file) = self.stream_file {
            use std::io::Write;

            let render_info = serde_json::json!({
                "type": "render",
                "timestamp": chrono::Local::now().to_rfc3339(),
                "cursor_position": cursor_pos,
                "screen_cursor": {"x": screen_cursor_x, "y": screen_cursor_y},
                "buffer_length": buffer_len,
            });

            if let Err(e) = writeln!(file, "{render_info}") {
                tracing::trace!("Warning: Failed to write render info to stream: {e}");
            }
            if let Err(e) = file.flush() {
                tracing::trace!("Warning: Failed to flush event stream: {e}");
            }
        }
    }

    /// Log keystroke (for debugging, runtime only)
    #[cfg(feature = "runtime")]
    pub fn log_keystroke(&mut self, key_code: &str, modifiers: &str) {
        if let Some(ref mut file) = self.stream_file {
            use std::io::Write;

            let keystroke_info = serde_json::json!({
                "type": "keystroke",
                "timestamp": chrono::Local::now().to_rfc3339(),
                "key": key_code,
                "modifiers": modifiers,
            });

            if let Err(e) = writeln!(file, "{keystroke_info}") {
                tracing::trace!("Warning: Failed to write keystroke to stream: {e}");
            }
            if let Err(e) = file.flush() {
                tracing::trace!("Warning: Failed to flush event stream: {e}");
            }
        }
    }

    /// Append an event to the log
    pub fn append(&mut self, event: Event) -> usize {
        self.typing_run = false;
        // When redo history exists (after undo), only write actions are logged.
        // Non-write events (MoveCursor, Scroll, etc.) are still applied to the
        // editor state but not recorded in the log, preserving redo history.
        // This matches standard editor behavior (VS Code, Sublime, etc.) where
        // navigation after undo does not destroy the redo chain.
        if self.current_index < self.entries.len() {
            if event.is_write_action() {
                // Write action: truncate redo history and log normally
                self.entries.truncate(self.current_index);

                // Invalidate saved_at_index if it pointed to a truncated entry
                if let Some(saved_idx) = self.saved_at_index {
                    if saved_idx > self.current_index {
                        self.saved_at_index = None;
                    }
                }
            } else {
                // Non-write event while redo exists: skip logging to preserve redo
                return self.current_index;
            }
        }

        // Stream event to file if enabled (runtime only)
        #[cfg(feature = "runtime")]
        if let Some(ref mut file) = self.stream_file {
            use std::io::Write;

            let stream_entry = serde_json::json!({
                "index": self.entries.len(),
                "timestamp": chrono::Local::now().to_rfc3339(),
                "event": event,
            });

            // Write JSON line and flush immediately for real-time logging
            if let Err(e) = writeln!(file, "{stream_entry}") {
                tracing::trace!("Warning: Failed to write to event stream: {e}");
            }
            if let Err(e) = file.flush() {
                tracing::trace!("Warning: Failed to flush event stream: {e}");
            }
        }

        let mut entry = LogEntry::new(event);
        entry.group_id = self.current_group;
        self.entries.push(entry);
        self.current_index = self.entries.len();

        // Check if we should create a snapshot
        if self.entries.len().is_multiple_of(self.snapshot_interval) {
            // Snapshot creation will be implemented when we have Buffer
            // For now, just track that we'd create one here
        }

        self.current_index - 1
    }

    /// Append a character the user typed.
    ///
    /// A run of typing is undone a word at a time, as in a word processor,
    /// not a character at a time: undoing a slip in a sentence took one
    /// Ctrl+Z per letter. A typed insertion joins the previous entry's undo
    /// group when that entry was typed too, by the same cursor, ending
    /// exactly where this one starts, and nothing else happened to the log in
    /// between: an entry of any other kind (a cursor move, a deletion), an
    /// undo or redo that did something, or a save ends the run, so an undo
    /// stops where the file was saved. The space after a word starts a new
    /// step, so an undo leaves the text as it stood at the end of a word.
    /// Inside an open [`Self::begin_undo_group`] the group already decides.
    pub fn append_typed(&mut self, event: Event) -> usize {
        let joins = self.typing_run
            && self.current_group.is_none()
            && self
                .entries
                .last()
                .is_some_and(|prev| Self::continues_typing(&prev.event, &event));
        let group = joins.then(|| {
            let prev = self.entries.last_mut().expect("a run has an entry");
            *prev.group_id.get_or_insert_with(|| {
                let g = self.next_group_id;
                self.next_group_id += 1;
                g
            })
        });
        let index = self.append(event);
        if let (Some(g), Some(entry)) = (group, self.entries.get_mut(index)) {
            entry.group_id = Some(g);
        }
        self.typing_run = true;
        index
    }

    /// Whether `next` is typed straight after `prev` within one word.
    fn continues_typing(prev: &Event, next: &Event) -> bool {
        let (
            Event::Insert {
                position: p,
                text: pt,
                cursor_id: pc,
            },
            Event::Insert {
                position: n,
                text: nt,
                cursor_id: nc,
            },
        ) = (prev, next)
        else {
            return false;
        };
        let prev_text = pt.as_str();
        let next_text = nt.as_str();
        // A space after a word starts the next step, so an undo leaves the
        // text as it stood at the end of a word.
        let ends_word =
            !prev_text.ends_with(char::is_whitespace) && next_text.starts_with(char::is_whitespace);
        pc == nc && *n == p + prev_text.len() && !ends_word
    }

    /// Set displaced markers on the last appended entry.
    /// Call this right after `append()` to record markers that were inside
    /// the deleted range, so undo can restore them to exact positions.
    pub fn set_displaced_markers_on_last(&mut self, markers: Vec<(u64, usize)>) {
        if let Some(entry) = self.entries.last_mut() {
            entry.displaced_markers = markers;
        }
    }

    /// Get the current event index
    pub fn current_index(&self) -> usize {
        self.current_index
    }

    /// Get the number of events in the log
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    /// Check if the event log is empty
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Can we undo?
    pub fn can_undo(&self) -> bool {
        self.current_index > 0
    }

    /// Can we redo?
    pub fn can_redo(&self) -> bool {
        self.current_index < self.entries.len()
    }

    /// Move back through events (for undo)
    /// Collects all events up to and including the first write action, returns their inverses.
    /// Each inverse event is paired with displaced markers from the original event,
    /// which should be restored after applying the inverse Insert.
    /// This processes readonly events (like scrolling) and stops at write events (like Insert/Delete)
    pub fn undo(&mut self) -> Vec<(Event, Vec<(u64, usize)>)> {
        if self.can_undo() {
            self.typing_run = false;
        }
        let mut inverse_events = Vec::new();
        let mut found_write_action = false;
        // Group id of the write action that opened this undo unit, if any.
        // While set, the walk keeps consuming entries belonging to the same
        // group so a whole grouped edit (e.g. a macro replay) reverts at once.
        let mut group: Option<u64> = None;

        while self.can_undo() {
            let idx = self.current_index - 1;
            let is_write = self.entries[idx].event.is_write_action();
            let entry_group = self.entries[idx].group_id;

            if found_write_action {
                match group {
                    // Ungrouped edit: stop after the first write action.
                    None => break,
                    // Grouped edit: stop at the first entry outside the group.
                    Some(g) if entry_group != Some(g) => break,
                    Some(_) => {}
                }
            }

            self.current_index = idx;

            if is_write && !found_write_action {
                found_write_action = true;
                group = entry_group;
            }

            // Try to get the inverse of this event
            if let Some(inverse) = self.entries[idx].event.inverse() {
                inverse_events.push((inverse, self.entries[idx].displaced_markers.clone()));
            }
            // If no inverse exists (like MoveCursor), we just skip it
        }

        inverse_events
    }

    /// Move forward through events (for redo)
    /// Collects the first write action plus all readonly events after it (until next write action)
    /// This processes readonly events (like scrolling) with write events (like Insert/Delete)
    pub fn redo(&mut self) -> Vec<Event> {
        if self.can_redo() {
            self.typing_run = false;
        }
        let mut events = Vec::new();
        let mut found_write_action = false;
        // Mirror of `undo`'s grouping: once a grouped write action is reached,
        // keep reapplying entries from the same group as one unit.
        let mut group: Option<u64> = None;

        // Keep moving forward to collect write action and subsequent readonly events
        while self.can_redo() {
            let idx = self.current_index;
            let is_write = self.entries[idx].event.is_write_action();
            let entry_group = self.entries[idx].group_id;

            // If we've already found a write action and this is another write action, stop
            // (unless it belongs to the same open undo group).
            if found_write_action && is_write {
                match group {
                    None => break,
                    Some(g) if entry_group != Some(g) => break,
                    Some(_) => {}
                }
            }

            if is_write && !found_write_action {
                found_write_action = true;
                group = entry_group;
            }

            events.push(self.entries[idx].event.clone());
            self.current_index = idx + 1;
        }

        events
    }

    /// Get all events from the log
    pub fn entries(&self) -> &[LogEntry] {
        &self.entries
    }

    /// Get events in a range
    pub fn range(&self, range: Range<usize>) -> &[LogEntry] {
        &self.entries[range]
    }

    /// Carry the undo history across an edit someone else made to the text
    /// (another client of a shared document): each recorded edit is moved to
    /// where its text now is, so undoing it undoes it there. The history is
    /// cut at the newest edit that cannot be moved — one the other edit
    /// overlaps, or a bulk edit (a snapshot of the whole text) — and redo
    /// history is dropped.
    pub fn shift_for_external_edit(&mut self, prim: &crate::model::journal::Prim) {
        use crate::model::journal::Prim;
        // The other edit, as (position, bytes deleted, bytes inserted), in
        // the text after the entry being looked at.
        let (mut q, d, i) = match prim {
            Prim::Ins { pos, text } => (*pos, 0, text.len()),
            Prim::Del { pos, len } => (*pos, *len, 0),
        };
        if d == 0 && i == 0 {
            return;
        }
        self.entries.truncate(self.current_index);
        if self.saved_at_index.is_some_and(|s| s > self.current_index) {
            self.saved_at_index = None;
        }
        self.snapshots.clear();
        // A position that is not inside the other edit's deletion, moved
        // past it.
        let point = |p: usize, q: usize| -> usize {
            if p >= q + d {
                p - d + i
            } else if p > q {
                q
            } else {
                p
            }
        };
        let mut cut = None;
        for idx in (0..self.current_index).rev() {
            match &mut self.entries[idx].event {
                Event::Insert { position, text, .. } => {
                    // The inserted text is at p..p+l now.
                    let (p, l) = (*position, text.len());
                    let before = if d == 0 { q <= p } else { q + d <= p };
                    if before {
                        *position = p - d + i;
                    } else if q < p + l {
                        cut = Some(idx);
                        break;
                    } else {
                        // After it: before it was inserted, the other edit
                        // was l bytes further back.
                        q -= l;
                    }
                }
                Event::Delete { range, .. } => {
                    // The deleted text was at p; it is gone.
                    let (p, l) = (range.start, range.len());
                    let before = if d == 0 { q < p } else { q + d <= p };
                    if before {
                        let np = p - d + i;
                        *range = np..np + l;
                    } else if q < p {
                        cut = Some(idx);
                        break;
                    } else {
                        q += l;
                    }
                }
                Event::MoveCursor {
                    old_position,
                    new_position,
                    old_anchor,
                    new_anchor,
                    ..
                } => {
                    *old_position = point(*old_position, q);
                    *new_position = point(*new_position, q);
                    for a in [old_anchor, new_anchor].into_iter().flatten() {
                        *a = point(*a, q);
                    }
                }
                Event::AddCursor {
                    position, anchor, ..
                }
                | Event::RemoveCursor {
                    position, anchor, ..
                } => {
                    *position = point(*position, q);
                    if let Some(a) = anchor {
                        *a = point(*a, q);
                    }
                }
                Event::SetAnchor { position, .. } => *position = point(*position, q),
                Event::BulkEdit { .. } | Event::Batch { .. } => {
                    cut = Some(idx);
                    break;
                }
                _ => {}
            }
        }
        if let Some(idx) = cut {
            let gone = idx + 1;
            self.entries.drain(..gone);
            self.current_index -= gone;
            self.saved_at_index = self.saved_at_index.and_then(|s| s.checked_sub(gone));
        }
    }

    /// Clear all events (for testing or reset)
    pub fn clear(&mut self) {
        self.entries.clear();
        self.current_index = 0;
        self.snapshots.clear();
    }

    /// Save event log to JSON Lines format
    pub fn save_to_file(&self, path: &std::path::Path) -> std::io::Result<()> {
        use std::io::Write;
        let file = std::fs::File::create(path)?;
        let mut writer = std::io::BufWriter::new(file);

        for entry in &self.entries {
            let json = serde_json::to_string(entry)?;
            writeln!(writer, "{json}")?;
        }

        Ok(())
    }

    /// Load event log from JSON Lines format
    pub fn load_from_file(path: &std::path::Path) -> std::io::Result<Self> {
        use std::io::BufRead;
        let file = std::fs::File::open(path)?;
        let reader = std::io::BufReader::new(file);

        let mut log = Self::new();

        for line in reader.lines() {
            let line = line?;
            if line.trim().is_empty() {
                continue;
            }
            let entry: LogEntry = serde_json::from_str(&line)?;
            log.entries.push(entry);
        }

        log.current_index = log.entries.len();

        Ok(log)
    }
}

impl Default for EventLog {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // Property-based tests
    #[cfg(test)]
    mod property_tests {
        use super::*;
        use proptest::prelude::*;

        /// Helper to generate random events
        fn arb_event() -> impl Strategy<Value = Event> {
            prop_oneof![
                // Insert events
                (0usize..1000, ".{1,50}").prop_map(|(pos, text)| Event::Insert {
                    position: pos,
                    text: text.into(),
                    cursor_id: CursorId(0),
                }),
                // Delete events
                (0usize..1000, 1usize..50).prop_map(|(pos, len)| Event::Delete {
                    range: pos..pos + len,
                    deleted_text: "x".repeat(len).into(),
                    cursor_id: CursorId(0),
                }),
            ]
        }

        proptest! {
            /// Event inverse should be truly inverse
            #[test]
            fn event_inverse_property(event in arb_event()) {
                if let Some(inverse) = event.inverse() {
                    // The inverse of an inverse should be the original
                    // (for commutative operations)
                    if let Some(double_inverse) = inverse.inverse() {
                        match (&event, &double_inverse) {
                            (Event::Insert { position: p1, text: t1, .. },
                             Event::Insert { position: p2, text: t2, .. }) => {
                                assert_eq!(p1, p2);
                                assert_eq!(t1, t2);
                            }
                            (Event::Delete { range: r1, deleted_text: dt1, .. },
                             Event::Delete { range: r2, deleted_text: dt2, .. }) => {
                                assert_eq!(r1, r2);
                                assert_eq!(dt1, dt2);
                            }
                            _ => {}
                        }
                    }
                }
            }

            /// Undo then redo should restore state
            #[test]
            fn undo_redo_inverse(events in prop::collection::vec(arb_event(), 1..20)) {
                let mut log = EventLog::new();

                // Append all events
                for event in &events {
                    log.append(event.clone());
                }

                let after_append = log.current_index();

                // Undo all
                let mut undo_count = 0;
                while log.can_undo() {
                    log.undo();
                    undo_count += 1;
                }

                assert_eq!(log.current_index(), 0);
                assert_eq!(undo_count, events.len());

                // Redo all
                let mut redo_count = 0;
                while log.can_redo() {
                    log.redo();
                    redo_count += 1;
                }

                assert_eq!(log.current_index(), after_append);
                assert_eq!(redo_count, events.len());
            }

            /// Appending after undo should truncate redo history
            #[test]
            fn append_after_undo_truncates(
                initial_events in prop::collection::vec(arb_event(), 2..10),
                new_event in arb_event()
            ) {
                let mut log = EventLog::new();

                for event in &initial_events {
                    log.append(event.clone());
                }

                // Undo at least one
                log.undo();
                let index_after_undo = log.current_index();

                // Append new event
                log.append(new_event);

                // Should not be able to redo past the new event
                assert_eq!(log.current_index(), index_after_undo + 1);
                assert!(!log.can_redo());
            }
        }
    }

    #[test]
    fn test_event_log_append() {
        let mut log = EventLog::new();
        let event = Event::Insert {
            position: 0,
            text: "hello".to_string().into(),
            cursor_id: CursorId(0),
        };

        let index = log.append(event);
        assert_eq!(index, 0);
        assert_eq!(log.current_index(), 1);
        assert_eq!(log.entries().len(), 1);
    }

    /// Type `text` at `at`, one character at a time.
    fn type_into(log: &mut EventLog, at: usize, text: &str) {
        for (i, c) in text.char_indices() {
            log.append_typed(Event::Insert {
                position: at + i,
                text: c.to_string().into(),
                cursor_id: CursorId(0),
            });
        }
    }

    /// The text each undo takes away, in order, until nothing is left.
    fn undo_steps(log: &mut EventLog) -> Vec<String> {
        let mut steps = Vec::new();
        while log.can_undo() {
            let mut removed: Vec<String> = log
                .undo()
                .into_iter()
                .filter_map(|(e, _)| match e {
                    Event::Delete { deleted_text, .. } => Some(deleted_text.as_str().to_string()),
                    _ => None,
                })
                .collect();
            removed.reverse();
            steps.push(removed.concat());
        }
        steps
    }

    #[test]
    fn typing_is_undone_a_word_at_a_time() {
        let mut log = EventLog::new();
        type_into(&mut log, 0, "hello brave world");
        assert_eq!(undo_steps(&mut log), [" world", " brave", "hello"]);
    }

    #[test]
    fn a_cursor_move_ends_a_typing_run() {
        let mut log = EventLog::new();
        type_into(&mut log, 0, "ab");
        log.append(Event::MoveCursor {
            cursor_id: CursorId(0),
            old_position: 2,
            new_position: 0,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });
        type_into(&mut log, 0, "xy");
        assert_eq!(undo_steps(&mut log), ["xy", "ab"]);
    }

    #[test]
    fn typing_elsewhere_or_after_a_save_is_a_new_step() {
        let mut log = EventLog::new();
        type_into(&mut log, 0, "ab");
        type_into(&mut log, 0, "c"); // not where the run ended
        log.mark_saved();
        type_into(&mut log, 1, "de");
        assert_eq!(undo_steps(&mut log), ["de", "c", "ab"]);
    }

    /// An undo or redo is an action of its own: typing after it starts a new
    /// step, even straight after the text it put back.
    #[test]
    fn typing_after_a_redo_is_a_new_step() {
        let mut log = EventLog::new();
        type_into(&mut log, 0, "ab");
        log.undo();
        log.redo();
        type_into(&mut log, 2, "c");
        assert_eq!(undo_steps(&mut log), ["c", "ab"]);
    }

    #[test]
    fn a_typing_run_redoes_as_one_step() {
        let mut log = EventLog::new();
        type_into(&mut log, 0, "word");
        log.undo();
        assert_eq!(log.current_index(), 0);
        assert_eq!(log.redo().len(), 4);
        assert_eq!(log.current_index(), 4);
    }

    #[test]
    #[test]
    fn test_undo_redo() {
        let mut log = EventLog::new();

        log.append(Event::Insert {
            position: 0,
            text: "a".to_string().into(),
            cursor_id: CursorId(0),
        });

        log.append(Event::Insert {
            position: 1,
            text: "b".to_string().into(),
            cursor_id: CursorId(0),
        });

        assert_eq!(log.current_index(), 2);
        assert!(log.can_undo());
        assert!(!log.can_redo());

        log.undo();
        assert_eq!(log.current_index(), 1);
        assert!(log.can_undo());
        assert!(log.can_redo());

        log.undo();
        assert_eq!(log.current_index(), 0);
        assert!(!log.can_undo());
        assert!(log.can_redo());

        log.redo();
        assert_eq!(log.current_index(), 1);
    }

    #[test]
    fn test_event_inverse() {
        let insert = Event::Insert {
            position: 5,
            text: "hello".to_string().into(),
            cursor_id: CursorId(0),
        };

        let inverse = insert.inverse().unwrap();
        match inverse {
            Event::Delete {
                range,
                deleted_text,
                ..
            } => {
                assert_eq!(range, 5..10);
                assert_eq!(deleted_text, "hello");
            }
            _ => panic!("Expected Delete event"),
        }
    }

    #[test]
    fn test_truncate_on_new_event_after_undo() {
        let mut log = EventLog::new();

        log.append(Event::Insert {
            position: 0,
            text: "a".to_string().into(),
            cursor_id: CursorId(0),
        });

        log.append(Event::Insert {
            position: 1,
            text: "b".to_string().into(),
            cursor_id: CursorId(0),
        });

        log.undo();
        assert_eq!(log.entries().len(), 2);

        // Adding new event should truncate the future
        log.append(Event::Insert {
            position: 1,
            text: "c".to_string().into(),
            cursor_id: CursorId(0),
        });

        assert_eq!(log.entries().len(), 2);
        assert_eq!(log.current_index(), 2);
    }

    #[test]
    fn test_navigation_after_undo_preserves_redo() {
        // Regression test: navigation after undo should not destroy redo history.
        // Standard editors (VS Code, Sublime) allow: type, undo, move around, redo.
        let mut log = EventLog::new();

        // Type 'a' (Insert + MoveCursor)
        log.append(Event::Insert {
            position: 0,
            text: "a".to_string().into(),
            cursor_id: CursorId(0),
        });
        log.append(Event::MoveCursor {
            cursor_id: CursorId(0),
            old_position: 0,
            new_position: 1,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });
        assert_eq!(log.current_index(), 2);

        // Undo (walks back past MoveCursor and Insert)
        let undo_events = log.undo();
        assert!(!undo_events.is_empty());
        assert_eq!(log.current_index(), 0);
        assert!(log.can_redo());

        // Navigate (MoveCursor) — should NOT destroy redo
        log.append(Event::MoveCursor {
            cursor_id: CursorId(0),
            old_position: 0,
            new_position: 0,
            old_anchor: None,
            new_anchor: None,
            old_sticky_column: None,
            new_sticky_column: None,
        });
        assert!(
            log.can_redo(),
            "Navigation after undo should preserve redo history"
        );

        // Redo should still work
        let redo_events = log.redo();
        assert!(
            !redo_events.is_empty(),
            "Redo should return events after navigation"
        );
    }

    #[test]
    fn test_undo_group_reverts_and_reapplies_atomically() {
        // Three grouped inserts (e.g. a macro replay) collapse into one
        // undo/redo unit (#2062).
        let mut log = EventLog::new();

        log.begin_undo_group();
        for (i, ch) in ['a', 'b', 'c'].into_iter().enumerate() {
            log.append(Event::Insert {
                position: i,
                text: ch.to_string().into(),
                cursor_id: CursorId(0),
            });
        }
        log.end_undo_group();
        assert_eq!(log.current_index(), 3);

        // One undo reverts the whole group.
        let undo_events = log.undo();
        assert_eq!(undo_events.len(), 3, "all three inserts revert in one undo");
        assert_eq!(log.current_index(), 0);
        assert!(!log.can_undo());

        // One redo reapplies the whole group.
        let redo_events = log.redo();
        assert_eq!(
            redo_events.len(),
            3,
            "all three inserts reapply in one redo"
        );
        assert_eq!(log.current_index(), 3);
        assert!(!log.can_redo());
    }

    #[test]
    fn test_ungrouped_edit_after_group_undoes_separately() {
        // A standalone write after a group must NOT merge with it: the first
        // undo reverts only the standalone edit, the second reverts the group.
        let mut log = EventLog::new();

        log.begin_undo_group();
        log.append(Event::Insert {
            position: 0,
            text: "ab".to_string().into(),
            cursor_id: CursorId(0),
        });
        log.append(Event::Insert {
            position: 2,
            text: "cd".to_string().into(),
            cursor_id: CursorId(0),
        });
        log.end_undo_group();

        // Standalone insert (not in any group).
        log.append(Event::Insert {
            position: 4,
            text: "Z".to_string().into(),
            cursor_id: CursorId(0),
        });
        assert_eq!(log.current_index(), 3);

        // First undo: only the standalone "Z".
        let first = log.undo();
        assert_eq!(first.len(), 1);
        assert_eq!(log.current_index(), 2);

        // Second undo: the whole group ("ab" + "cd").
        let second = log.undo();
        assert_eq!(second.len(), 2);
        assert_eq!(log.current_index(), 0);
    }

    #[test]
    fn test_consecutive_groups_undo_independently() {
        // Two back-to-back groups get distinct ids and undo as separate units.
        let mut log = EventLog::new();

        for _ in 0..2 {
            log.begin_undo_group();
            log.append(Event::Insert {
                position: 0,
                text: "xy".to_string().into(),
                cursor_id: CursorId(0),
            });
            log.append(Event::Insert {
                position: 2,
                text: "zw".to_string().into(),
                cursor_id: CursorId(0),
            });
            log.end_undo_group();
        }
        assert_eq!(log.current_index(), 4);

        let first = log.undo();
        assert_eq!(first.len(), 2, "second group reverts on its own");
        assert_eq!(log.current_index(), 2);

        let second = log.undo();
        assert_eq!(second.len(), 2, "first group reverts on its own");
        assert_eq!(log.current_index(), 0);
    }

    #[test]
    fn test_write_action_after_undo_clears_redo() {
        // Write actions after undo SHOULD still clear redo history
        let mut log = EventLog::new();

        log.append(Event::Insert {
            position: 0,
            text: "a".to_string().into(),
            cursor_id: CursorId(0),
        });

        log.undo();
        assert!(log.can_redo());

        // New write action should truncate redo
        log.append(Event::Insert {
            position: 0,
            text: "b".to_string().into(),
            cursor_id: CursorId(0),
        });
        assert!(
            !log.can_redo(),
            "Write action after undo should clear redo history"
        );
    }

    /// Test for v0.1.77 panic: "range end index 148 out of range for slice of length 125"
    ///
    /// The bug occurs when:
    /// 1. Make many changes (entries grows)
    /// 2. mark_saved() sets saved_at_index to current position
    /// 3. Undo several times
    /// 4. Make new changes - this truncates entries but saved_at_index stays
    /// 5. is_at_saved_position() panics on out-of-bounds slice access
    #[test]
    fn test_is_at_saved_position_after_truncate() {
        let mut log = EventLog::new();

        // Step 1: Make many changes
        for i in 0..150 {
            log.append(Event::Insert {
                position: i,
                text: "x".to_string().into(),
                cursor_id: CursorId(0),
            });
        }

        assert_eq!(log.entries().len(), 150);
        assert_eq!(log.current_index(), 150);

        // Step 2: Save - this sets saved_at_index = 150
        log.mark_saved();

        // Step 3: Undo 30 times - current_index goes to 120, but entries stay at 150
        for _ in 0..30 {
            log.undo();
        }
        assert_eq!(log.current_index(), 120);
        assert_eq!(log.entries().len(), 150);

        // Step 4: Make new changes - this truncates entries to 120, then adds new
        log.append(Event::Insert {
            position: 0,
            text: "NEW".to_string().into(),
            cursor_id: CursorId(0),
        });

        // Now entries.len() = 121, but saved_at_index = 150
        assert_eq!(log.entries().len(), 121);
        assert_eq!(log.current_index(), 121);

        // Step 5: Call is_at_saved_position() - THIS PANICS in v0.1.77
        // The code does: self.entries[start..end] where end = saved_at_index = 150
        // but entries.len() = 121, so 150 is out of bounds
        let result = log.is_at_saved_position();

        // After fix: should return false (we're not at saved position, we branched off)
        assert!(
            !result,
            "Should not be at saved position after undo + new edit"
        );
    }

    /// A delete of bytes that are not UTF-8 inverts to an insert of those
    /// same bytes, not of their lossy rendering (#3652), and survives the
    /// event log's JSON.
    #[test]
    fn delete_of_invalid_utf8_inverts_to_the_same_bytes() {
        let delete = Event::Delete {
            range: 1..2,
            deleted_text: EditText::from_bytes(vec![0xff]),
            cursor_id: CursorId(0),
        };
        match delete.inverse() {
            Some(Event::Insert { text, .. }) => {
                assert_eq!(text.as_bytes(), &[0xff]);
                assert_eq!(text.len(), 1);
                assert_eq!(&*text, "\u{FFFD}");
            }
            other => panic!("expected an Insert, got {other:?}"),
        }

        let json = serde_json::to_string(&delete).unwrap();
        match serde_json::from_str::<Event>(&json).unwrap() {
            Event::Delete { deleted_text, .. } => assert_eq!(deleted_text.as_bytes(), &[0xff]),
            other => panic!("expected a Delete, got {other:?}"),
        }

        // UTF-8 text keeps the plain-string form logs have always used.
        let text = EditText::from("é");
        assert_eq!(serde_json::to_string(&text).unwrap(), "\"é\"");
    }
}

#[cfg(test)]
mod external_edit_tests {
    use super::*;
    use crate::model::journal::Prim;

    fn insert(position: usize, text: &str) -> Event {
        Event::Insert {
            position,
            text: text.to_string().into(),
            cursor_id: CursorId(0),
        }
    }

    fn position_of(log: &EventLog, i: usize) -> usize {
        match &log.entries()[i].event {
            Event::Insert { position, .. } => *position,
            Event::Delete { range, .. } => range.start,
            e => panic!("{e:?}"),
        }
    }

    #[test]
    fn edits_move_past_an_edit_before_them_and_stay_before_one_after() {
        let mut log = EventLog::new();
        log.append(insert(10, "abc"));
        log.append(insert(20, "x"));
        // Someone inserted 5 bytes at 0: both move.
        log.shift_for_external_edit(&Prim::Ins {
            pos: 0,
            text: "12345".into(),
        });
        assert_eq!((position_of(&log, 0), position_of(&log, 1)), (15, 25));
        // Someone deleted after both: neither moves.
        log.shift_for_external_edit(&Prim::Del { pos: 40, len: 2 });
        assert_eq!((position_of(&log, 0), position_of(&log, 1)), (15, 25));
        // An edit between them: the newer one moves, the older does not.
        log.shift_for_external_edit(&Prim::Ins {
            pos: 19,
            text: "zz".into(),
        });
        assert_eq!((position_of(&log, 0), position_of(&log, 1)), (15, 27));
    }

    #[test]
    fn history_is_cut_at_an_edit_the_other_one_overlaps() {
        let mut log = EventLog::new();
        log.append(insert(0, "hello"));
        log.append(insert(100, "x"));
        // Deleting inside "hello": that entry and everything older go.
        log.shift_for_external_edit(&Prim::Del { pos: 1, len: 2 });
        assert_eq!(log.entries().len(), 1);
        assert_eq!(position_of(&log, 0), 98);
    }
}
