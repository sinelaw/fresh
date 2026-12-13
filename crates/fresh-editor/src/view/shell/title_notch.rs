//! Room on the frame's first row for a window's integrated title bar.
//!
//! In the GUI on Windows the frame's first row is also the window's caption:
//! the window draws its logo over the row's left end and its minimize /
//! maximize / close buttons over the right end, and the row's empty stretches
//! drag the window (see `fresh_gui::titlebar`). The window asks for a number
//! of columns at each end; this module decides what on the first row gives
//! them up, and reports what was kept so the window can fall back to the
//! system frame when the right end could not be.
//!
//! What is on the first row depends on the frame:
//!
//! * the **menu bar**, while it is shown — it simply starts and ends that
//!   many columns in;
//! * otherwise the top of the **body**: the sidebar's first header row on
//!   its side, and the **tab strips** of the panes in the grid's top-left
//!   and top-right corners (one pane can be both).
//!
//! The dock, when shown, owns the row's left end and gives nothing up: the
//! logo is left out then. A corner that has no strip (the tab bar is off)
//! cannot give room either; without the right end there is no integrated
//! caption at all, and the window keeps its system title bar.

use crate::model::event::LeafId;
use crate::model::event::SplitDirection;
use crate::view::split::SplitNode;
use std::collections::HashMap;

use fresh_ui::{row, Node, Sizing};

use super::splits::PaneChrome;

/// Columns kept free at the left and right ends of a row.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct TitleNotch {
    pub left: u16,
    pub right: u16,
}

impl TitleNotch {
    pub fn is_empty(self) -> bool {
        self.left == 0 && self.right == 0
    }
}

/// The parts of the frame that decide who holds the first row's ends.
pub struct FirstRow<'a> {
    /// The menu bar's row is shown.
    pub menu_bar: bool,
    /// The dock column is shown (it is always on the left).
    pub dock: bool,
    /// The sidebar, when shown: which side it is on, and its width.
    pub sidebar: Option<(bool, u16)>,
    /// The grid, when there is one: its root, the maximized pane, and which
    /// panes have a tab strip.
    pub grid: Option<(
        &'a SplitNode,
        Option<LeafId>,
        &'a HashMap<LeafId, PaneChrome>,
    )>,
}

/// Who gives up which columns.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Placement {
    /// The menu bar's row.
    pub menu: TitleNotch,
    /// The sidebar's first header row.
    pub sidebar: TitleNotch,
    /// The tab strips of the grid's corner panes: `left` for the top-left
    /// pane's strip, `right` for the top-right one's.
    pub panes: TitleNotch,
    /// What was kept, for the window. `None` when the right end could not
    /// be, in which case nothing gives anything up.
    pub kept: Option<TitleNotch>,
}

/// The sidebar keeps at least this many columns of its own beside a notch,
/// or the notch goes elsewhere (or nowhere).
const SIDEBAR_MIN_OWN: u16 = 6;

/// Decide who gives up the columns `want` asks for.
pub fn place(want: Option<TitleNotch>, row: &FirstRow<'_>) -> Placement {
    let Some(want) = want.filter(|w| !w.is_empty()) else {
        return Placement::default();
    };
    if row.menu_bar {
        // The menu row starts right of the dock, so the dock (when shown)
        // is what is at the left end.
        let menu = TitleNotch {
            left: if row.dock { 0 } else { want.left },
            right: want.right,
        };
        return Placement {
            menu,
            kept: Some(menu),
            ..Default::default()
        };
    }
    let fits = |cols: u16, notch: u16| cols >= notch + SIDEBAR_MIN_OWN;
    let mut p = Placement::default();
    let corners = row
        .grid
        .map(|(root, maximized, chrome)| (corners(root, maximized), chrome));
    let has_strip = |leaf: LeafId| {
        corners
            .as_ref()
            .is_some_and(|(_, chrome)| chrome.get(&leaf).is_some_and(|c| c.tabs))
    };

    // The right end.
    let right_ok = match row.sidebar {
        Some((false, cols)) => {
            let ok = fits(cols, want.right);
            if ok {
                p.sidebar.right = want.right;
            }
            ok
        }
        _ => {
            let ok = corners
                .as_ref()
                .is_some_and(|((_, right), _)| has_strip(*right));
            if ok {
                p.panes.right = want.right;
            }
            ok
        }
    };
    if !right_ok {
        return Placement::default();
    }

    // The left end: optional.
    if !row.dock {
        match row.sidebar {
            Some((true, cols)) => {
                if fits(cols, want.left) {
                    p.sidebar.left = want.left;
                }
            }
            _ => {
                if corners
                    .as_ref()
                    .is_some_and(|((left, _), _)| has_strip(*left))
                {
                    p.panes.left = want.left;
                }
            }
        }
    }
    p.kept = Some(TitleNotch {
        left: p.sidebar.left + p.panes.left,
        right: want.right,
    });
    p
}

/// `content` with `notch.left` columns of ground before it and
/// `notch.right` after, in `ground`'s colors. `content` unchanged when the
/// notch is empty, so a frame without an integrated title bar builds the
/// tree it always did.
pub fn notched<M: 'static>(
    content: Node<M>,
    notch: TitleNotch,
    ground: impl AsRef<str>,
) -> Node<M> {
    if notch.is_empty() {
        return content;
    }
    row().theme(ground).children([
        row().w(Sizing::Cells(notch.left)),
        content.flex(1),
        row().w(Sizing::Cells(notch.right)),
    ])
}

/// The panes in the grid's top-left and top-right corners.
pub fn corners(root: &SplitNode, maximized: Option<LeafId>) -> (LeafId, LeafId) {
    if let Some(id) = maximized {
        return (id, id);
    }
    (corner(root, false), corner(root, true))
}

fn corner(n: &SplitNode, right: bool) -> LeafId {
    match n {
        SplitNode::Leaf { split_id, .. } => *split_id,
        SplitNode::Grouped { layout, .. } => corner(layout, right),
        SplitNode::Split {
            direction,
            first,
            second,
            ..
        } => match (direction, right) {
            // Side by side: the right corner is in the second child.
            (SplitDirection::Vertical, true) => corner(second, right),
            // Stacked, or the left corner: both are in the first child.
            _ => corner(first, right),
        },
    }
}

/// The notch a pane's own strip carries: the corners' share, for the panes
/// in the corners.
pub fn for_pane(
    id: LeafId,
    panes: TitleNotch,
    root: &SplitNode,
    maximized: Option<LeafId>,
) -> TitleNotch {
    if panes.is_empty() {
        return TitleNotch::default();
    }
    let (left, right) = corners(root, maximized);
    TitleNotch {
        left: if id == left { panes.left } else { 0 },
        right: if id == right { panes.right } else { 0 },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::event::BufferId;
    use fresh_core::SplitId;

    fn leaf(n: usize) -> SplitNode {
        SplitNode::leaf(BufferId(n), SplitId(n))
    }

    fn split(dir: SplitDirection, a: SplitNode, b: SplitNode, id: usize) -> SplitNode {
        SplitNode::split(dir, a, b, 0.5, SplitId(id))
    }

    fn id(n: usize) -> LeafId {
        LeafId(SplitId(n))
    }

    fn chrome(ids: &[usize], tabs: bool) -> HashMap<LeafId, PaneChrome> {
        ids.iter()
            .map(|&n| {
                (
                    id(n),
                    PaneChrome {
                        tabs,
                        ..Default::default()
                    },
                )
            })
            .collect()
    }

    const WANT: TitleNotch = TitleNotch { left: 4, right: 15 };

    #[test]
    fn corners_follow_the_split_directions() {
        // [1 | [2 / 3]]: 1 is top-left, 2 (the top of the right column) is
        // top-right.
        let root = split(
            SplitDirection::Vertical,
            leaf(1),
            split(SplitDirection::Horizontal, leaf(2), leaf(3), 11),
            10,
        );
        assert_eq!(corners(&root, None), (id(1), id(2)));
        // [[1 | 2] / 3]: the top row holds both corners.
        let root = split(
            SplitDirection::Horizontal,
            split(SplitDirection::Vertical, leaf(1), leaf(2), 11),
            leaf(3),
            10,
        );
        assert_eq!(corners(&root, None), (id(1), id(2)));
        // A maximized pane is both.
        assert_eq!(corners(&root, Some(id(3))), (id(3), id(3)));
    }

    #[test]
    fn the_menu_bar_takes_the_notch_when_shown() {
        let row = FirstRow {
            menu_bar: true,
            dock: false,
            sidebar: Some((true, 30)),
            grid: None,
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.menu, WANT);
        assert_eq!(p.kept, Some(WANT));
        assert!(p.panes.is_empty() && p.sidebar.is_empty());
        // With the dock at the left end, no logo.
        let row = FirstRow { dock: true, ..row };
        assert_eq!(
            place(Some(WANT), &row).kept,
            Some(TitleNotch { left: 0, right: 15 })
        );
    }

    #[test]
    fn without_the_menu_the_corner_strips_take_it() {
        let root = split(SplitDirection::Vertical, leaf(1), leaf(2), 10);
        let chrome = chrome(&[1, 2], true);
        let row = FirstRow {
            menu_bar: false,
            dock: false,
            sidebar: None,
            grid: Some((&root, None, &chrome)),
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.panes, WANT);
        assert_eq!(p.kept, Some(WANT));
        assert_eq!(
            for_pane(id(1), p.panes, &root, None),
            TitleNotch { left: 4, right: 0 }
        );
        assert_eq!(
            for_pane(id(2), p.panes, &root, None),
            TitleNotch { left: 0, right: 15 }
        );
    }

    #[test]
    fn a_left_sidebar_takes_the_logo_and_a_right_one_the_buttons() {
        let root = leaf(1);
        let chrome = chrome(&[1], true);
        let row = FirstRow {
            menu_bar: false,
            dock: false,
            sidebar: Some((true, 30)),
            grid: Some((&root, None, &chrome)),
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.sidebar, TitleNotch { left: 4, right: 0 });
        assert_eq!(p.panes, TitleNotch { left: 0, right: 15 });
        let row = FirstRow {
            sidebar: Some((false, 30)),
            ..row
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.sidebar, TitleNotch { left: 0, right: 15 });
        assert_eq!(p.panes, TitleNotch { left: 4, right: 0 });
        assert_eq!(p.kept, Some(WANT));
    }

    #[test]
    fn no_strips_no_caption() {
        // Tab bar off and no menu: nothing at the right end can make room.
        let root = leaf(1);
        let chrome = chrome(&[1], false);
        let row = FirstRow {
            menu_bar: false,
            dock: false,
            sidebar: None,
            grid: Some((&root, None, &chrome)),
        };
        assert_eq!(place(Some(WANT), &row), Placement::default());
        // A placeholder page has no grid at all.
        let row = FirstRow { grid: None, ..row };
        assert_eq!(place(Some(WANT), &row), Placement::default());
        // Nothing asked: nothing given.
        let chrome = super::tests::chrome(&[1], true);
        let row = FirstRow {
            grid: Some((&root, None, &chrome)),
            ..row
        };
        assert_eq!(place(None, &row), Placement::default());
    }

    #[test]
    fn a_narrow_sidebar_gives_no_room() {
        let root = leaf(1);
        let chrome = chrome(&[1], true);
        let row = FirstRow {
            menu_bar: false,
            dock: false,
            sidebar: Some((false, 12)),
            grid: Some((&root, None, &chrome)),
        };
        assert_eq!(place(Some(WANT), &row).kept, None);
    }
}
