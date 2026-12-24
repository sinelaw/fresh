use crate::model::event::CursorId;
use std::collections::HashMap;
use std::ops::Range;

/// Selection mode for cursors
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum SelectionMode {
    /// Normal character-wise selection (stream)
    #[default]
    Normal,
    /// Block/rectangular selection (column-wise)
    Block,
}

/// Position in 2D coordinates (for block selection)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Position2D {
    pub line: usize,
    pub column: usize,
}

/// A cursor's goal column: the column it walked to and is still aiming for,
/// measured **within a visual row** — the columns a row draws, counted from
/// its first cell.
///
/// The type exists because that coordinate space is not the only one a
/// "column" can be in. A column within the logical *line* is a different
/// number as soon as the line is soft-wrapped, or holds a tab, or holds a
/// character more than one cell wide. Both are a `usize`, so a bare
/// `Option<usize>` let one pass for the other: `goto_line_col` stored a line
/// column here, and where the two numbers happened to collide the cursor
/// read as having walked to a row column it had never been at — which drew
/// the caret on the row above the one the jump asked for.
///
/// What the type guarantees is narrow and worth stating plainly: every value
/// is built by a call that names the coordinate space, so a column from
/// another space cannot arrive by assignment and a reader of any signature
/// can see which space is meant. It cannot prove the number handed to
/// [`Self::walked`] really was measured within a row — Rust does not track
/// provenance — so that constructor is the one place to read carefully, and
/// `grep GoalColumn::walked` lists every place a goal is born.
///
/// Serialized transparently, as the bare number it wraps: the goal column
/// travels in the event journal and the collaborative wire format, and a
/// journal written before this type existed must still read back.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, serde::Serialize, serde::Deserialize,
)]
#[serde(transparent)]
pub struct GoalColumn(usize);

impl GoalColumn {
    /// A column the cursor walked to, measured within a visual row.
    ///
    /// The caller is asserting the coordinate space. A column counted within
    /// a logical line is not one of these: a placement that knows only a line
    /// column leaves no goal at all (`None`) and lets the next vertical step
    /// take the column the cursor actually landed on.
    pub const fn walked(visual_column: usize) -> Self {
        Self(visual_column)
    }

    /// The column as a number, for arithmetic and for comparing against a
    /// row's own columns.
    pub const fn column(self) -> usize {
        self.0
    }

    /// Whether the goal is at or past the end of a row's content, which is
    /// where `End` and a click past a row's text leave it.
    ///
    /// Column 0 is never past anything, whatever the row measures its content
    /// end as: it is where `Home`, a `Left` step and a click on the row below
    /// leave the cursor. Keeping that floor here rather than at each caller
    /// is the point of the method — the rule holds wherever the question is
    /// asked.
    pub const fn is_past_content_end(self, content_end_col: usize) -> bool {
        self.0 > 0 && self.0 >= content_end_col
    }
}

/// A cursor in the buffer with optional selection
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Cursor {
    /// Primary position (where edits happen) - byte offset
    pub position: usize,

    /// Selection anchor (if any) for visual selection - byte offset
    pub anchor: Option<usize>,

    /// Desired *visual* column for vertical navigation.
    /// When moving up/down, try to stay in this column. `None` means "no goal
    /// set — derive it from the current position"; `Some(c)` pins visual
    /// column `c`, including `Some(GoalColumn::walked(0))` (a real goal of
    /// column 0, which a bare `usize` with `0`-means-unset could not
    /// represent). See [`GoalColumn`] for which columns belong here.
    pub sticky_column: Option<GoalColumn>,

    /// Selection mode (normal or block)
    pub selection_mode: SelectionMode,

    /// Block selection anchor position (line, column) for rectangular selections
    /// Only used when selection_mode is Block
    pub block_anchor: Option<Position2D>,

    /// Whether regular movement should clear the selection (default: true)
    /// When false (e.g., after set_mark in Emacs mode), movement preserves the anchor
    pub deselect_on_move: bool,

    /// Virtual-space lines below the end of the buffer (vertical virtual
    /// space). Only meaningful while `position == buffer.len()`; any move to
    /// a different position clears it. Set by clicking below the last line
    /// with `editor.virtual_space = "on"`; typing there materializes the
    /// missing newlines. Not carried by MoveCursor events — transient view
    /// state like `block_anchor`.
    pub virtual_lines_below: usize,
}

impl Cursor {
    /// Create a new cursor at a position
    pub fn new(position: usize) -> Self {
        Self {
            position,
            anchor: None,
            sticky_column: None,
            selection_mode: SelectionMode::Normal,
            block_anchor: None,
            deselect_on_move: true, // Default: movement clears selection
            virtual_lines_below: 0,
        }
    }

    /// Create a cursor with a selection
    pub fn with_selection(start: usize, end: usize) -> Self {
        Self {
            position: end,
            anchor: Some(start),
            sticky_column: None,
            selection_mode: SelectionMode::Normal,
            block_anchor: None,
            deselect_on_move: true, // Default: movement clears selection
            virtual_lines_below: 0,
        }
    }

    /// Is the cursor collapsed (no selection)?
    pub fn collapsed(&self) -> bool {
        self.anchor.is_none() && self.block_anchor.is_none()
    }

    /// Get the selection range, if any (for normal selection)
    pub fn selection_range(&self) -> Option<Range<usize>> {
        self.anchor.map(|anchor| {
            if anchor < self.position {
                anchor..self.position
            } else {
                self.position..anchor
            }
        })
    }

    /// Check if this cursor has a block selection
    pub fn has_block_selection(&self) -> bool {
        self.selection_mode == SelectionMode::Block && self.block_anchor.is_some()
    }

    /// Get the start of the selection (min of position and anchor)
    pub fn selection_start(&self) -> usize {
        self.anchor.map_or(self.position, |a| a.min(self.position))
    }

    /// Get the end of the selection (max of position and anchor)
    pub fn selection_end(&self) -> usize {
        self.anchor.map_or(self.position, |a| a.max(self.position))
    }

    /// Forget where the cursor was heading: the goal column vertical motion
    /// aims for, and any virtual lines it floats on below the buffer end.
    /// For every change that puts the cursor somewhere it did not walk to —
    /// an edit it made, or an absolute placement — after which both describe
    /// a place the cursor no longer is.
    pub fn forget_goal(&mut self) {
        self.sticky_column = None;
        self.virtual_lines_below = 0;
    }

    /// Clear the selection, keeping only the position
    pub fn clear_selection(&mut self) {
        self.anchor = None;
        self.block_anchor = None;
        self.selection_mode = SelectionMode::Normal;
    }

    /// Set the selection anchor
    pub fn set_anchor(&mut self, anchor: usize) {
        self.anchor = Some(anchor);
    }

    /// Start a block selection at the given 2D position
    pub fn start_block_selection(&mut self, line: usize, column: usize) {
        self.selection_mode = SelectionMode::Block;
        self.block_anchor = Some(Position2D { line, column });
        // Also set the byte anchor for compatibility
        // (will need to be set properly by caller with buffer context)
    }

    /// Clear block selection and return to normal mode
    pub fn clear_block_selection(&mut self) {
        self.selection_mode = SelectionMode::Normal;
        self.block_anchor = None;
    }

    /// Move to a position, optionally extending selection
    pub fn move_to(&mut self, position: usize, extend_selection: bool) {
        if extend_selection {
            if self.anchor.is_none() {
                self.anchor = Some(self.position);
            }
        } else {
            self.anchor = None;
            // Also clear block selection when not extending
            if !extend_selection && self.selection_mode == SelectionMode::Block {
                self.selection_mode = SelectionMode::Normal;
                self.block_anchor = None;
            }
        }
        self.position = position;
    }

    /// Adjust cursor position after an edit
    /// If an edit happens before the cursor, adjust position accordingly
    pub fn adjust_for_edit(&mut self, edit_pos: usize, old_len: usize, new_len: usize) {
        let delta = new_len as isize - old_len as isize;

        if edit_pos <= self.position {
            if edit_pos + old_len <= self.position {
                // Edit is completely before cursor
                self.position = (self.position as isize + delta).max(0) as usize;
            } else {
                // Edit overlaps cursor position - move to end of edit
                self.position = edit_pos + new_len;
            }
        }

        // Adjust anchor similarly
        if let Some(anchor) = self.anchor {
            if edit_pos <= anchor {
                if edit_pos + old_len <= anchor {
                    self.anchor = Some((anchor as isize + delta).max(0) as usize);
                } else {
                    self.anchor = Some(edit_pos + new_len);
                }
            }
        }
    }
}

/// Cursors as they were before their buffer's text was read again from its
/// file (a revert, or the file changed on disk), with the text's length
/// then. Made by [`Cursors::before_reread`], so the length is the one the
/// cursors were in, never one measured after the read.
#[derive(Debug, Clone)]
pub struct CursorsBeforeReread {
    cursors: Cursors,
    len: usize,
}

/// What reading a text again from its file made of it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Reread {
    /// The text that was there is all still there, at its start, with text
    /// added after it (or none): a file written to at its end, as a log is.
    /// `len` long now.
    Grown { len: usize },
    /// Anything else (text changed or removed, or not known), `len` long
    /// now.
    Rewritten { len: usize },
}

impl Reread {
    pub fn text_len(self) -> usize {
        match self {
            Reread::Grown { len } | Reread::Rewritten { len } => len,
        }
    }
}

/// Where [`CursorsBeforeReread::after`] put the cursors.
#[must_use = "a cursor that follows the end must be scrolled to"]
#[derive(Debug, Clone)]
pub enum AfterReread {
    /// A lone cursor was at the end of a text that grew there
    /// ([`Reread::Grown`]): it is at the new end, as `tail -f` follows a
    /// file (a build log growing on disk shows its newest lines). Its view
    /// should scroll to it. The text was not empty: there the end is also
    /// the start, and a cursor put at the top of a file still being written
    /// (a diff streaming in) must stay there.
    FollowsEnd(Cursors),
    /// Each cursor is where it was, clamped to the new text, its selection
    /// dropped.
    Stay(Cursors),
}

impl CursorsBeforeReread {
    /// The cursors in the text `read` made. Moving the cursor off the end
    /// stops following; returning to the end resumes it.
    pub fn after(self, read: Reread) -> AfterReread {
        let Self {
            mut cursors,
            len: before,
        } = self;
        let len = read.text_len();
        let follows = matches!(read, Reread::Grown { .. })
            && before > 0
            && len > before
            && cursors.count() == 1
            && cursors.primary().position == before
            && cursors.primary().anchor.is_none();
        cursors.map(|c| {
            c.position = if follows { len } else { c.position.min(len) };
            c.clear_selection();
        });
        if follows {
            AfterReread::FollowsEnd(cursors)
        } else {
            AfterReread::Stay(cursors)
        }
    }
}

/// Collection of cursors with multi-cursor support
#[derive(Debug, Clone)]
pub struct Cursors {
    /// Map from cursor ID to cursor
    cursors: HashMap<CursorId, Cursor>,

    /// Next available cursor ID
    next_id: usize,

    /// Primary cursor ID (the most recently added/active one)
    primary_id: CursorId,
}

impl Cursors {
    /// Create a new cursor collection with one cursor at position 0
    pub fn new() -> Self {
        let primary_id = CursorId(0);
        let mut cursors = HashMap::new();
        cursors.insert(primary_id, Cursor::new(0));

        Self {
            cursors,
            next_id: 1,
            primary_id,
        }
    }

    /// Get the primary cursor
    pub fn primary(&self) -> &Cursor {
        self.cursors
            .get(&self.primary_id)
            .expect("Primary cursor should always exist")
    }

    /// Get the primary cursor mutably
    pub fn primary_mut(&mut self) -> &mut Cursor {
        self.cursors
            .get_mut(&self.primary_id)
            .expect("Primary cursor should always exist")
    }

    /// Get the primary cursor ID
    pub fn primary_id(&self) -> CursorId {
        self.primary_id
    }

    /// Get a cursor by ID
    pub fn get(&self, id: CursorId) -> Option<&Cursor> {
        self.cursors.get(&id)
    }

    /// Get a cursor by ID mutably
    pub fn get_mut(&mut self, id: CursorId) -> Option<&mut Cursor> {
        self.cursors.get_mut(&id)
    }

    /// Add a new cursor and return its ID
    pub fn add(&mut self, cursor: Cursor) -> CursorId {
        let id = CursorId(self.next_id);
        self.next_id += 1;
        self.cursors.insert(id, cursor);
        self.primary_id = id; // New cursor becomes primary
        id
    }

    /// Insert a cursor with a specific ID (for undo/redo)
    ///
    /// The cursor becomes the primary when its id is above every live one —
    /// always so for a newly added cursor, whose id comes from
    /// [`Self::next_id`]. An undo that brings back an older cursor leaves
    /// the primary where it is — unless it outranks every cursor left, as
    /// the primary it was usually did: removing the primary hands the role
    /// to the highest id left (see [`Self::remove`]), so bringing it back
    /// hands it back.
    pub fn insert_with_id(&mut self, id: CursorId, cursor: Cursor) {
        let highest = self.cursors.keys().all(|live| live.0 < id.0);
        self.cursors.insert(id, cursor);
        if highest {
            self.primary_id = id;
        }
        // Update next_id if necessary to avoid collisions
        if id.0 >= self.next_id {
            self.next_id = id.0 + 1;
        }
    }

    /// The id the next added cursor should take: one past every id this set
    /// has ever held, so it can never overwrite a live cursor. (Allocating
    /// from [`Self::count`] could, once a cursor in the middle was removed.)
    pub fn next_id(&self) -> CursorId {
        CursorId(self.next_id)
    }

    /// Ids for several cursors added at once, in order: [`Self::next_id`]
    /// and those after it.
    pub fn fresh_ids(&self) -> impl Iterator<Item = CursorId> {
        (self.next_id..).map(CursorId)
    }

    /// The cursor that survives collapsing to one — the lowest id, the
    /// oldest — and a `RemoveCursor` for each of the others, in id order so
    /// the logged events do not depend on hash order. What `Esc` and a plain
    /// click both do.
    pub fn collapse_to_oldest(&self) -> (CursorId, Vec<crate::model::event::Event>) {
        let kept = self
            .cursors
            .keys()
            .copied()
            .min_by_key(|id| id.0)
            .expect("Should have at least one cursor");
        let mut others: Vec<(CursorId, &Cursor)> = self
            .cursors
            .iter()
            .filter(|(id, _)| **id != kept)
            .map(|(id, c)| (*id, c))
            .collect();
        others.sort_by_key(|(id, _)| id.0);
        let removals = others
            .into_iter()
            .map(|(id, c)| crate::model::event::Event::remove_cursor(id, c))
            .collect();
        (kept, removals)
    }

    /// Remove a cursor by ID
    pub fn remove(&mut self, id: CursorId) -> Option<Cursor> {
        // Can't remove the last cursor
        if self.cursors.len() <= 1 {
            return None;
        }

        let cursor = self.cursors.remove(&id);

        // If we removed the primary cursor, the most recently added one
        // left takes over — deterministically, not in hash order.
        if id == self.primary_id {
            self.primary_id = *self
                .cursors
                .keys()
                .max_by_key(|id| id.0)
                .expect("Should have at least one cursor remaining");
        }

        cursor
    }

    /// Get all cursor IDs
    pub fn ids(&self) -> Vec<CursorId> {
        self.cursors.keys().copied().collect()
    }

    /// Get all cursors as a slice
    pub fn iter(&self) -> impl Iterator<Item = (CursorId, &Cursor)> {
        self.cursors.iter().map(|(id, c)| (*id, c))
    }

    /// Get number of cursors
    pub fn count(&self) -> usize {
        self.cursors.len()
    }

    /// Apply a function to all cursors
    pub fn map<F>(&mut self, mut f: F)
    where
        F: FnMut(&mut Cursor),
    {
        for cursor in self.cursors.values_mut() {
            f(cursor);
        }
    }

    /// These cursors, and the length of the text they are in, taken before
    /// that text is read again from its file. [`CursorsBeforeReread::after`]
    /// places them in the text read.
    pub fn before_reread(&self, len: usize) -> CursorsBeforeReread {
        CursorsBeforeReread {
            cursors: self.clone(),
            len,
        }
    }

    /// Adjust all cursors after an edit
    pub fn adjust_for_edit(&mut self, edit_pos: usize, old_len: usize, new_len: usize) {
        for cursor in self.cursors.values_mut() {
            cursor.adjust_for_edit(edit_pos, old_len, new_len);
        }
    }

    /// Normalize cursors: merge overlapping selections, remove duplicates
    pub fn normalize(&mut self) {
        self.normalize_with_key(|_| 0);
    }

    /// Like [`normalize`](Self::normalize), but two cursors at the same byte
    /// position only merge when `virtual_cols` also agrees. With virtual
    /// space enabled, several cursors can share a line's content-end byte
    /// while sitting at different on-screen columns (or virtual lines below
    /// the buffer end) — they are distinct cursors and must not be
    /// deduplicated.
    pub fn normalize_with_key<K: Ord>(&mut self, virtual_cols: impl Fn(&Cursor) -> K) {
        // Collect all cursors sorted by position
        let mut cursor_list: Vec<(CursorId, Cursor)> =
            self.cursors.iter().map(|(id, c)| (*id, *c)).collect();

        cursor_list.sort_by_key(|(_, c)| (c.selection_start(), virtual_cols(c)));

        // Remove exact duplicates
        cursor_list.dedup_by(|(_, a), (_, b)| {
            a.position == b.position && a.anchor == b.anchor && virtual_cols(a) == virtual_cols(b)
        });

        // Rebuild cursors map
        self.cursors.clear();
        for (id, cursor) in cursor_list {
            self.cursors.insert(id, cursor);
        }

        // Ensure primary cursor still exists: the most recently added one
        // left takes over, as in `remove` — not whichever hashes first.
        if !self.cursors.contains_key(&self.primary_id) {
            if let Some(id) = self.cursors.keys().max_by_key(|id| id.0) {
                self.primary_id = *id;
            }
        }
    }

    /// Get all cursor positions (for rendering)
    pub fn positions(&self) -> Vec<usize> {
        self.cursors.values().map(|c| c.position).collect()
    }

    /// Get all selection ranges (for rendering)
    pub fn selections(&self) -> Vec<Range<usize>> {
        self.cursors
            .values()
            .filter_map(|c| c.selection_range())
            .collect()
    }
}

impl Default for Cursors {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A newly added cursor becomes the primary; an undo that brings back
    /// an older one does not take the role from a newer primary, but one that
    /// brings back the removed primary hands it back.
    #[test]
    fn test_insert_with_id_primary_follows_highest_id() {
        let mut cursors = Cursors::new();
        cursors.insert_with_id(cursors.next_id(), Cursor::new(5));
        cursors.insert_with_id(cursors.next_id(), Cursor::new(9));
        assert_eq!(cursors.primary_id(), CursorId(2));

        // Remove and restore a secondary: the primary stays.
        let c1 = cursors.remove(CursorId(1)).unwrap();
        cursors.insert_with_id(CursorId(1), c1);
        assert_eq!(cursors.primary_id(), CursorId(2));

        // Remove the primary: the highest id left takes over; restoring it
        // gives the role back.
        let c2 = cursors.remove(CursorId(2)).unwrap();
        assert_eq!(cursors.primary_id(), CursorId(1));
        cursors.insert_with_id(CursorId(2), c2);
        assert_eq!(cursors.primary_id(), CursorId(2));

        // Ids are never reused.
        assert_eq!(cursors.next_id(), CursorId(3));
    }

    #[test]
    fn test_cursor_new() {
        let cursor = Cursor::new(5);
        assert_eq!(cursor.position, 5);
        assert!(cursor.collapsed());
        assert_eq!(cursor.selection_range(), None);
    }

    #[test]
    fn test_cursor_with_selection() {
        let cursor = Cursor::with_selection(5, 10);
        assert_eq!(cursor.position, 10);
        assert!(!cursor.collapsed());
        assert_eq!(cursor.selection_range(), Some(5..10));
    }

    #[test]
    fn test_cursor_move_to() {
        let mut cursor = Cursor::new(5);
        cursor.move_to(10, false);
        assert_eq!(cursor.position, 10);
        assert!(cursor.collapsed());

        cursor.move_to(15, true);
        assert_eq!(cursor.position, 15);
        assert_eq!(cursor.selection_range(), Some(10..15));
    }

    #[test]
    fn test_cursor_adjust_for_edit() {
        let mut cursor = Cursor::new(10);

        // Edit before cursor
        cursor.adjust_for_edit(5, 0, 3);
        assert_eq!(cursor.position, 13);

        // Edit after cursor
        cursor.adjust_for_edit(20, 5, 2);
        assert_eq!(cursor.position, 13);
    }

    #[test]
    fn test_cursors_new() {
        let cursors = Cursors::new();
        assert_eq!(cursors.count(), 1);
        assert_eq!(cursors.primary().position, 0);
    }

    #[test]
    fn test_cursors_add_remove() {
        let mut cursors = Cursors::new();
        let id = cursors.add(Cursor::new(10));
        assert_eq!(cursors.count(), 2);
        assert_eq!(cursors.get(id).unwrap().position, 10);

        cursors.remove(id);
        assert_eq!(cursors.count(), 1);
    }

    #[test]
    fn test_cursors_normalize() {
        let mut cursors = Cursors::new();
        cursors.add(Cursor::new(10));
        cursors.add(Cursor::new(10)); // Duplicate

        cursors.normalize();
        assert_eq!(cursors.count(), 2); // Duplicates removed
    }
}

#[cfg(test)]
mod reread_tests {
    use super::*;

    fn one_at(pos: usize) -> Cursors {
        let mut c = Cursors::new();
        c.primary_mut().position = pos;
        c
    }

    #[test]
    fn a_lone_cursor_at_the_end_follows_a_text_that_grew() {
        match one_at(10)
            .before_reread(10)
            .after(Reread::Grown { len: 25 })
        {
            AfterReread::FollowsEnd(c) => assert_eq!(c.primary().position, 25),
            other => panic!("expected FollowsEnd, got {other:?}"),
        }
    }

    #[test]
    fn a_cursor_elsewhere_stays_and_is_clamped() {
        match one_at(4).before_reread(10).after(Reread::Grown { len: 25 }) {
            AfterReread::Stay(c) => assert_eq!(c.primary().position, 4),
            other => panic!("expected Stay, got {other:?}"),
        }
        match one_at(10)
            .before_reread(10)
            .after(Reread::Rewritten { len: 3 })
        {
            AfterReread::Stay(c) => assert_eq!(c.primary().position, 3),
            other => panic!("expected Stay, got {other:?}"),
        }
    }

    #[test]
    fn a_cursor_at_the_end_of_a_rewritten_text_stays() {
        match one_at(3)
            .before_reread(3)
            .after(Reread::Rewritten { len: 8 })
        {
            AfterReread::Stay(c) => assert_eq!(c.primary().position, 3),
            other => panic!("expected Stay, got {other:?}"),
        }
    }

    #[test]
    fn a_cursor_in_an_empty_text_stays_at_the_top() {
        match one_at(0).before_reread(0).after(Reread::Grown { len: 25 }) {
            AfterReread::Stay(c) => assert_eq!(c.primary().position, 0),
            other => panic!("expected Stay, got {other:?}"),
        }
    }

    #[test]
    fn a_selection_at_the_end_does_not_follow() {
        let mut c = one_at(10);
        c.primary_mut().anchor = Some(2);
        assert!(matches!(
            c.before_reread(10).after(Reread::Grown { len: 25 }),
            AfterReread::Stay(_)
        ));
    }
}
