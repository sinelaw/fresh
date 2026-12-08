/// Scroll synchronization for side-by-side diff views
///
/// This module implements marker-based sync anchors for synchronized scrolling
/// between two panes showing different versions of a file (e.g., old vs new in a diff).
///
/// Key design principles:
/// - Single source of truth: `scroll_line` is the authoritative position
/// - Sync anchors mark corresponding lines between buffers (e.g., hunk boundaries)
/// - Synchronization happens at render time, not via async commands
/// - No feedback loops because only one position is tracked
use crate::model::event::SplitId;
use serde::{Deserialize, Serialize};

/// A sync anchor linking corresponding line positions in two buffers
///
/// Anchors are placed at diff hunk boundaries where both buffers
/// have a known correspondence (e.g., start of context, end of hunk).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SyncAnchor {
    /// Line number in the left (primary) buffer
    pub left_line: usize,
    /// Line number in the right (secondary) buffer
    pub right_line: usize,
}

/// A unique identifier for a scroll sync group
pub type ScrollSyncGroupId = u32;

/// A group of two splits that scroll together with anchor-based synchronization
///
/// Unlike the simple sync_group which applies the same scroll delta to all splits,
/// this uses sync anchors to correctly handle buffers with different line counts.
#[derive(Debug, Clone)]
pub struct ScrollSyncGroup {
    /// Unique ID for this sync group
    pub id: ScrollSyncGroupId,
    /// The left (primary) split - scroll position is tracked in this split's line space
    pub left_split: SplitId,
    /// The right (secondary) split - position is derived from anchors
    pub right_split: SplitId,
    /// Single source of truth: scroll position in left buffer's line space
    /// Both splits derive their viewport position from this value
    pub scroll_line: usize,
    /// Sync anchors ordered by left_line
    /// These mark corresponding positions between the two buffers
    pub anchors: Vec<SyncAnchor>,
    /// Where the last row-space sync left the panes, for a group whose two
    /// panes show the same buffer (markdown's source beside its preview).
    pub row_sync: Option<RowSyncState>,
}

impl ScrollSyncGroup {
    /// Create a new scroll sync group
    pub fn new(id: ScrollSyncGroupId, left_split: SplitId, right_split: SplitId) -> Self {
        Self {
            id,
            left_split,
            right_split,
            scroll_line: 0,
            anchors: vec![SyncAnchor {
                left_line: 0,
                right_line: 0,
            }],
            row_sync: None,
        }
    }

    /// Set the sync anchors (replacing any existing ones)
    /// Anchors should be sorted by left_line
    pub fn set_anchors(&mut self, anchors: Vec<SyncAnchor>) {
        self.anchors = anchors;
        // Ensure there's always at least the origin anchor
        if self.anchors.is_empty() {
            self.anchors.push(SyncAnchor {
                left_line: 0,
                right_line: 0,
            });
        }
    }

    /// Check if a split is part of this sync group
    pub fn contains_split(&self, split_id: SplitId) -> bool {
        self.left_split == split_id || self.right_split == split_id
    }

    /// Check if a split is the left (primary) split
    pub fn is_left_split(&self, split_id: SplitId) -> bool {
        self.left_split == split_id
    }

    /// Convert a line number from left buffer space to right buffer space
    pub fn left_to_right_line(&self, left_line: usize) -> usize {
        map_through_anchors(&self.anchors, left_line, |a| (a.left_line, a.right_line))
    }

    /// Convert a line number from right buffer space to left buffer space
    pub fn right_to_left_line(&self, right_line: usize) -> usize {
        map_through_anchors(&self.anchors, right_line, |a| (a.right_line, a.left_line))
    }

    /// Update scroll position from a scroll delta on the given split
    /// Returns true if this group handled the scroll
    pub fn apply_scroll_delta(&mut self, split_id: SplitId, delta_lines: isize) -> bool {
        if !self.contains_split(split_id) {
            return false;
        }

        // Apply delta to scroll_line (which is always in left buffer space)
        let new_scroll = if delta_lines >= 0 {
            self.scroll_line.saturating_add(delta_lines as usize)
        } else {
            self.scroll_line.saturating_sub(delta_lines.unsigned_abs())
        };

        self.scroll_line = new_scroll;
        true
    }

    /// Set scroll position directly
    /// The line number should be in left buffer space
    pub fn set_scroll_line(&mut self, line: usize) {
        self.scroll_line = line;
    }

    /// Get the scroll line for the left split
    #[cfg(test)]
    pub fn left_scroll_line(&self) -> usize {
        self.scroll_line
    }

    /// Get the scroll line for the right split (derived via anchors)
    #[cfg(test)]
    pub fn right_scroll_line(&self) -> usize {
        self.left_to_right_line(self.scroll_line)
    }
}

/// `line` on one side mapped to the other through `anchors`, read as
/// `(this side, other side)` by `sides`
/// ([`fresh_core::scroll_sync::map_through_anchors`], which the web client
/// maps by too).
pub fn map_through_anchors(
    anchors: &[SyncAnchor],
    line: usize,
    sides: impl Fn(&SyncAnchor) -> (usize, usize),
) -> usize {
    fresh_core::scroll_sync::map_through_anchors(anchors.iter().map(&sides), line)
}

/// Where the last row-space sync of a same-buffer group left both panes, and
/// which of them led.
///
/// The pane that last moved leads until the other one moves: a frame where
/// neither moved derives the partner from it again, which leaves the pair
/// where it is when nothing changed and lines it up again when the layout
/// under it did (a drawing arriving, an edit, a resize). Kept also so a sync
/// never moves the partner against the direction the user scrolled.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RowSyncState {
    /// The pane the partner was derived from: the one that last moved.
    pub driver: SplitId,
    /// Its top row then.
    pub driver_top: u32,
    /// The partner's top row the sync gave it.
    pub partner_top: u32,
}

/// A pane's wrap index as the rows [`fresh_core::scroll_sync`] lines a
/// same-buffer pair up by.
pub struct IndexRows<'a> {
    pub index: &'a crate::view::wrap_index::WrapIndex,
    pub buffer: &'a crate::model::buffer::Buffer,
}

impl fresh_core::scroll_sync::RowLayout for IndexRows<'_> {
    fn total_rows(&self) -> u32 {
        self.index.total_rows()
    }
    fn line_of_row(&self, row: u32) -> usize {
        self.index.byte_of_row(self.buffer, row).line
    }
    fn line_first_row(&self, line: usize) -> u32 {
        self.index.line_first_row(line)
    }
    fn line_rows(&self, line: usize) -> u32 {
        self.index.line_wrap(line).map_or(1, |l| l.total_rows())
    }
}

/// Manager for scroll sync groups
#[derive(Debug, Default)]
pub struct ScrollSyncManager {
    /// Active scroll sync groups
    groups: Vec<ScrollSyncGroup>,
}

impl ScrollSyncManager {
    /// Create a new scroll sync manager
    pub fn new() -> Self {
        Self { groups: Vec::new() }
    }

    /// Create a scroll sync group with a plugin-provided ID
    /// Returns true if created successfully, false if ID already exists
    pub fn create_group_with_id(
        &mut self,
        id: ScrollSyncGroupId,
        left_split: SplitId,
        right_split: SplitId,
    ) -> bool {
        // Check if ID already exists
        if self.groups.iter().any(|g| g.id == id) {
            return false;
        }

        let group = ScrollSyncGroup::new(id, left_split, right_split);
        self.groups.push(group);
        true
    }

    /// Remove a scroll sync group by ID
    pub fn remove_group(&mut self, id: ScrollSyncGroupId) -> bool {
        if let Some(pos) = self.groups.iter().position(|g| g.id == id) {
            self.groups.remove(pos);
            true
        } else {
            false
        }
    }

    /// Drop every group with a split `is_live` rejects: a group whose pane
    /// closed syncs nothing, and its id would refuse a new group.
    pub fn retain_live_groups(&mut self, is_live: impl Fn(SplitId) -> bool) {
        self.groups
            .retain(|g| is_live(g.left_split) && is_live(g.right_split));
    }

    /// Get a mutable reference to a group by ID
    pub fn get_group_mut(&mut self, id: ScrollSyncGroupId) -> Option<&mut ScrollSyncGroup> {
        self.groups.iter_mut().find(|g| g.id == id)
    }

    /// Find the group containing a specific split
    pub fn find_group_for_split(&self, split_id: SplitId) -> Option<&ScrollSyncGroup> {
        self.groups.iter().find(|g| g.contains_split(split_id))
    }

    /// Find the group containing a specific split (mutable)
    pub fn find_group_for_split_mut(&mut self, split_id: SplitId) -> Option<&mut ScrollSyncGroup> {
        self.groups.iter_mut().find(|g| g.contains_split(split_id))
    }

    /// Check if a split is in any scroll sync group
    pub fn is_split_synced(&self, split_id: SplitId) -> bool {
        self.groups.iter().any(|g| g.contains_split(split_id))
    }

    /// Get all groups (for iteration during render)
    pub fn groups(&self) -> &[ScrollSyncGroup] {
        &self.groups
    }

    /// Apply scroll delta to the group containing the split
    /// Returns true if a group handled the scroll
    pub fn apply_scroll_delta(&mut self, split_id: SplitId, delta_lines: isize) -> bool {
        if let Some(group) = self.find_group_for_split_mut(split_id) {
            group.apply_scroll_delta(split_id, delta_lines);
            true
        } else {
            false
        }
    }

    /// Set anchors for a group
    pub fn set_anchors(&mut self, group_id: ScrollSyncGroupId, anchors: Vec<SyncAnchor>) {
        if let Some(group) = self.get_group_mut(group_id) {
            group.set_anchors(anchors);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_left_to_right_line_simple() {
        let mut group = ScrollSyncGroup::new(1, SplitId(1), SplitId(2));
        group.set_anchors(vec![
            SyncAnchor {
                left_line: 0,
                right_line: 0,
            },
            SyncAnchor {
                left_line: 10,
                right_line: 10,
            },
            SyncAnchor {
                left_line: 20,
                right_line: 25,
            }, // Right has 5 extra lines
        ]);

        // Before any anchors
        assert_eq!(group.left_to_right_line(0), 0);
        assert_eq!(group.left_to_right_line(5), 5);

        // After second anchor (1:1 mapping)
        assert_eq!(group.left_to_right_line(10), 10);
        assert_eq!(group.left_to_right_line(15), 15);

        // After third anchor (offset by 5)
        assert_eq!(group.left_to_right_line(20), 25);
        assert_eq!(group.left_to_right_line(25), 30);
    }

    /// With one anchor per change, at its end, a side scrolled through a
    /// change only it has holds the other side at the change's edge; past it,
    /// the two move together again.
    #[test]
    fn a_one_sided_change_holds_the_other_side_at_its_edge() {
        let mut group = ScrollSyncGroup::new(1, SplitId(1), SplitId(2));
        // The left has 100 lines at line 10 the right doesn't.
        group.set_anchors(vec![SyncAnchor {
            left_line: 110,
            right_line: 10,
        }]);
        assert_eq!(group.left_to_right_line(5), 5);
        assert_eq!(group.left_to_right_line(10), 10);
        assert_eq!(group.left_to_right_line(60), 10);
        assert_eq!(group.left_to_right_line(110), 10);
        assert_eq!(group.left_to_right_line(115), 15);
        assert_eq!(group.right_to_left_line(5), 5);
        assert_eq!(group.right_to_left_line(10), 110);
        assert_eq!(group.right_to_left_line(15), 115);

        // And the mirror: the right has the extra lines.
        group.set_anchors(vec![SyncAnchor {
            left_line: 10,
            right_line: 110,
        }]);
        assert_eq!(group.right_to_left_line(60), 10);
        assert_eq!(group.right_to_left_line(115), 15);
        assert_eq!(group.left_to_right_line(10), 110);
    }

    #[test]
    fn test_right_to_left_line() {
        let mut group = ScrollSyncGroup::new(1, SplitId(1), SplitId(2));
        group.set_anchors(vec![
            SyncAnchor {
                left_line: 0,
                right_line: 0,
            },
            SyncAnchor {
                left_line: 10,
                right_line: 15,
            }, // Right has 5 extra lines
        ]);

        // Before anchor
        assert_eq!(group.right_to_left_line(0), 0);
        assert_eq!(group.right_to_left_line(5), 5);

        // After anchor
        assert_eq!(group.right_to_left_line(15), 10);
        assert_eq!(group.right_to_left_line(20), 15);
    }

    #[test]
    fn test_scroll_delta() {
        let mut group = ScrollSyncGroup::new(1, SplitId(1), SplitId(2));
        group.set_anchors(vec![
            SyncAnchor {
                left_line: 0,
                right_line: 0,
            },
            SyncAnchor {
                left_line: 50,
                right_line: 60,
            },
        ]);

        // Initial position
        assert_eq!(group.left_scroll_line(), 0);
        assert_eq!(group.right_scroll_line(), 0);

        // Scroll down 10 lines
        group.apply_scroll_delta(SplitId(1), 10);
        assert_eq!(group.left_scroll_line(), 10);
        assert_eq!(group.right_scroll_line(), 10);

        // Scroll to position past anchor
        group.set_scroll_line(55);
        assert_eq!(group.left_scroll_line(), 55);
        assert_eq!(group.right_scroll_line(), 65); // 60 + 5
    }
}
