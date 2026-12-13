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
pub struct TitleBarInsets {
    pub left: u16,
    pub right: u16,
}

impl TitleBarInsets {
    /// No columns kept free: the row as it always was.
    pub const NONE: Self = Self { left: 0, right: 0 };

    pub fn is_empty(self) -> bool {
        self.left == 0 && self.right == 0
    }
}

/// The parts of the frame that decide who holds the first row's ends.
#[derive(Clone, Copy)]
pub struct FirstRow<'a> {
    /// The menu bar's row is shown.
    pub menu_bar: bool,
    /// ...only for the moment (Alt, or a menu opened with the bar hidden).
    /// It takes the insets only if the row under it could have, so opening
    /// a menu never switches the window between its two frames.
    pub menu_transient: bool,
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
    /// The grid's width in columns, and the columns each strip's control
    /// cluster takes: a corner pane too narrow to hold its inset beside its
    /// cluster and a few columns of tabs gives up nothing.
    pub grid_width: u16,
    pub cluster: u16,
}

/// Who gives up which columns.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Placement {
    /// The menu bar's row.
    pub menu: TitleBarInsets,
    /// The sidebar's first header row.
    pub sidebar: TitleBarInsets,
    /// The tab strips of the grid's corner panes: `left` for the top-left
    /// pane's strip, `right` for the top-right one's.
    pub panes: TitleBarInsets,
    /// The top-left and top-right panes `panes` is for.
    pub corners: Option<(LeafId, LeafId)>,
    /// What was kept, for the window. `None` when the right end could not
    /// be, in which case nothing gives anything up.
    pub kept: Option<TitleBarInsets>,
}

/// The sidebar keeps at least this many columns of its own beside an inset,
/// or the insets goes elsewhere (or nowhere).
const SIDEBAR_MIN_OWN: u16 = 6;

/// Decide who gives up the columns `want` asks for.
pub fn place(want: Option<TitleBarInsets>, row: &FirstRow<'_>) -> Placement {
    let Some(want) = want.filter(|w| !w.is_empty()) else {
        return Placement::default();
    };
    if row.menu_bar && row.menu_transient {
        let under = place(
            Some(want),
            &FirstRow {
                menu_bar: false,
                menu_transient: false,
                ..*row
            },
        );
        if under.kept.is_none() {
            return Placement::default();
        }
    }
    if row.menu_bar {
        // The menu row starts right of the dock, so the dock (when shown)
        // is what is at the left end.
        let menu = TitleBarInsets {
            left: if row.dock { 0 } else { want.left },
            right: want.right,
        };
        return Placement {
            menu,
            kept: Some(menu),
            ..Default::default()
        };
    }
    let fits = |cols: u16, inset: u16| cols >= inset + SIDEBAR_MIN_OWN;
    let mut p = Placement::default();
    let corners = row
        .grid
        .map(|(root, maximized, chrome)| (corner_widths(root, maximized, row.grid_width), chrome));
    let has_strip = |leaf: LeafId| {
        corners
            .as_ref()
            .is_some_and(|(_, chrome)| chrome.get(&leaf).is_some_and(|c| c.tabs))
    };
    // Whether a strip `width` wide holds `inset` columns beside its
    // cluster and a few columns of tabs.
    let room = |width: u16, inset: u16| width >= inset + row.cluster + PANE_MIN_TABS;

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
            let ok = corners.as_ref().is_some_and(|((_, (right, width)), _)| {
                has_strip(*right) && room(*width, want.right)
            });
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
                // One pane in both corners holds both insets.
                let fits_left = corners.as_ref().is_some_and(|(((l, w), (r, _)), _)| {
                    let beside = if l == r { p.panes.right } else { 0 };
                    has_strip(*l) && room(*w, want.left + beside)
                });
                if fits_left {
                    p.panes.left = want.left;
                }
            }
        }
    }
    if !p.panes.is_empty() {
        p.corners = corners.map(|(((l, _), (r, _)), _)| (l, r));
    }
    p.kept = Some(TitleBarInsets {
        left: p.sidebar.left + p.panes.left,
        right: want.right,
    });
    p
}

impl Placement {
    /// The insets each corner pane's tab strip keeps: the top-left pane's
    /// at its start, the top-right one's at its end (both, for one pane in
    /// both corners).
    pub fn pane_insets(&self) -> Vec<(LeafId, TitleBarInsets)> {
        let Some((left, right)) = self.corners else {
            return Vec::new();
        };
        if left == right {
            return vec![(left, self.panes)];
        }
        [
            (
                left,
                TitleBarInsets {
                    left: self.panes.left,
                    right: 0,
                },
            ),
            (
                right,
                TitleBarInsets {
                    left: 0,
                    right: self.panes.right,
                },
            ),
        ]
        .into_iter()
        .filter(|(_, i)| !i.is_empty())
        .collect()
    }
}

/// `content` with `inset.left` columns of ground before it and
/// `inset.right` after, in `ground`'s colors. `content` unchanged when the
/// inset is empty, so a frame without an integrated title bar builds the
/// tree it always did.
pub fn with_insets<M: 'static>(
    content: Node<M>,
    inset: TitleBarInsets,
    ground: impl AsRef<str>,
) -> Node<M> {
    if inset.is_empty() {
        return content;
    }
    row().theme(ground).children([
        row().w(Sizing::Cells(inset.left)),
        content.flex(1),
        row().w(Sizing::Cells(inset.right)),
    ])
}

/// Columns of tabs a corner strip keeps beside its inset and cluster.
const PANE_MIN_TABS: u16 = 6;

/// The corner panes with their widths, for a grid `width` columns wide.
/// Widths follow the layout's own split arithmetic (`split_rect_ext`).
pub fn corner_widths(
    root: &SplitNode,
    maximized: Option<LeafId>,
    width: u16,
) -> ((LeafId, u16), (LeafId, u16)) {
    if let Some(id) = maximized {
        return ((id, width), (id, width));
    }
    (corner(root, false, width), corner(root, true, width))
}

fn corner(n: &SplitNode, right: bool, width: u16) -> (LeafId, u16) {
    match n {
        SplitNode::Leaf { split_id, .. } => (*split_id, width),
        SplitNode::Grouped { layout, .. } => corner(layout, right, width),
        SplitNode::Split {
            direction: SplitDirection::Horizontal,
            first,
            ..
        } => corner(first, right, width),
        // Side by side: the right corner is in the second child.
        SplitNode::Split {
            direction: SplitDirection::Vertical,
            first,
            second,
            ratio,
            fixed_first,
            fixed_second,
            ..
        } => {
            let whole = ratatui::layout::Rect::new(0, 0, width, 1);
            let (a, b) = crate::view::split::split_rect_ext(
                whole,
                SplitDirection::Vertical,
                *ratio,
                *fixed_first,
                *fixed_second,
            );
            match right {
                true => corner(second, right, b.width),
                false => corner(first, right, a.width),
            }
        }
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

    const WANT: TitleBarInsets = TitleBarInsets { left: 4, right: 15 };

    fn corners(root: &SplitNode, maximized: Option<LeafId>) -> (LeafId, LeafId) {
        let ((l, _), (r, _)) = corner_widths(root, maximized, 100);
        (l, r)
    }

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
    fn the_menu_bar_takes_the_inset_when_shown() {
        let row = FirstRow {
            menu_bar: true,
            menu_transient: false,
            dock: false,
            sidebar: Some((true, 30)),
            grid: None,
            grid_width: 100,
            cluster: 4,
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.menu, WANT);
        assert_eq!(p.kept, Some(WANT));
        assert!(p.panes.is_empty() && p.sidebar.is_empty());
        // With the dock at the left end, no logo.
        let row = FirstRow { dock: true, ..row };
        assert_eq!(
            place(Some(WANT), &row).kept,
            Some(TitleBarInsets { left: 0, right: 15 })
        );
    }

    #[test]
    fn without_the_menu_the_corner_strips_take_it() {
        let root = split(SplitDirection::Vertical, leaf(1), leaf(2), 10);
        let chrome = chrome(&[1, 2], true);
        let row = FirstRow {
            menu_bar: false,
            menu_transient: false,
            dock: false,
            sidebar: None,
            grid: Some((&root, None, &chrome)),
            grid_width: 100,
            cluster: 4,
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.panes, WANT);
        assert_eq!(p.kept, Some(WANT));
        assert_eq!(
            p.pane_insets(),
            vec![
                (id(1), TitleBarInsets { left: 4, right: 0 }),
                (id(2), TitleBarInsets { left: 0, right: 15 }),
            ]
        );
        // One pane is both corners and keeps both ends.
        let root = leaf(1);
        let chrome = super::tests::chrome(&[1], true);
        let p = place(
            Some(WANT),
            &FirstRow {
                grid: Some((&root, None, &chrome)),
                ..row
            },
        );
        assert_eq!(p.pane_insets(), vec![(id(1), WANT)]);
    }

    #[test]
    fn a_left_sidebar_takes_the_logo_and_a_right_one_the_buttons() {
        let root = leaf(1);
        let chrome = chrome(&[1], true);
        let row = FirstRow {
            menu_bar: false,
            menu_transient: false,
            dock: false,
            sidebar: Some((true, 30)),
            grid: Some((&root, None, &chrome)),
            grid_width: 100,
            cluster: 4,
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.sidebar, TitleBarInsets { left: 4, right: 0 });
        assert_eq!(p.panes, TitleBarInsets { left: 0, right: 15 });
        let row = FirstRow {
            sidebar: Some((false, 30)),
            ..row
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p.sidebar, TitleBarInsets { left: 0, right: 15 });
        assert_eq!(p.panes, TitleBarInsets { left: 4, right: 0 });
        assert_eq!(p.kept, Some(WANT));
    }

    #[test]
    fn no_strips_no_caption() {
        // Tab bar off and no menu: nothing at the right end can make room.
        let root = leaf(1);
        let chrome = chrome(&[1], false);
        let row = FirstRow {
            menu_bar: false,
            menu_transient: false,
            dock: false,
            sidebar: None,
            grid: Some((&root, None, &chrome)),
            grid_width: 100,
            cluster: 4,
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
    fn a_narrow_corner_pane_gives_no_room() {
        // Four panes side by side in 100 columns: halving three times leaves
        // the right one about 11 wide, short of 15 + a 4-column cluster + 6
        // columns of tabs.
        let root = split(
            SplitDirection::Vertical,
            leaf(1),
            split(
                SplitDirection::Vertical,
                leaf(2),
                split(SplitDirection::Vertical, leaf(3), leaf(4), 12),
                11,
            ),
            10,
        );
        let chrome = chrome(&[1, 2, 3, 4], true);
        let row = FirstRow {
            menu_bar: false,
            menu_transient: false,
            dock: false,
            sidebar: None,
            grid: Some((&root, None, &chrome)),
            grid_width: 100,
            cluster: 4,
        };
        let ((_, lw), (_, rw)) = corner_widths(&root, None, 100);
        assert!(rw < 15 + 4 + PANE_MIN_TABS, "right pane {rw} wide");
        assert!(lw > 40);
        assert_eq!(place(Some(WANT), &row).kept, None);
        // Three times as wide, it is about 36 and does.
        let row = FirstRow {
            grid_width: 300,
            ..row
        };
        assert_eq!(place(Some(WANT), &row).kept, Some(WANT));
    }

    #[test]
    fn a_transient_menu_takes_the_inset_only_if_the_row_under_it_could() {
        let root = leaf(1);
        let no_tabs = chrome(&[1], false);
        let row = FirstRow {
            menu_bar: true,
            menu_transient: true,
            dock: false,
            sidebar: None,
            grid: Some((&root, None, &no_tabs)),
            grid_width: 100,
            cluster: 4,
        };
        // Tab bar off: without the menu there is no caption, so the menu
        // showing for a moment must not bring one.
        assert_eq!(place(Some(WANT), &row).kept, None);
        let tabs = chrome(&[1], true);
        let row = FirstRow {
            grid: Some((&root, None, &tabs)),
            ..row
        };
        assert_eq!(place(Some(WANT), &row).menu, WANT);
    }

    #[test]
    fn a_narrow_sidebar_gives_no_room() {
        let root = leaf(1);
        let chrome = chrome(&[1], true);
        let row = FirstRow {
            menu_bar: false,
            menu_transient: false,
            dock: false,
            sidebar: Some((false, 12)),
            grid: Some((&root, None, &chrome)),
            grid_width: 100,
            cluster: 4,
        };
        assert_eq!(place(Some(WANT), &row).kept, None);
    }
}
