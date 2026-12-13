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

/// What the last frame kept free for the window's integrated title bar.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Kept {
    pub insets: TitleBarInsets,
    /// Spans of the first row, `[start, end)` in columns, whose blank cells
    /// still take clicks (the dock, the sidebar's header), so the window
    /// must not make them caption.
    pub no_drag: Vec<(u16, u16)>,
}

/// Whether the menu bar's row is up.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MenuRow {
    Hidden,
    Shown,
    /// Shown only for the moment (Alt, or a menu opened with the bar
    /// hidden). It takes the insets only if the row under it could have,
    /// so opening a menu never switches the window between its two frames.
    Transient,
}

/// A side of the frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Side {
    Left,
    Right,
}

/// The sidebar: which side it is on, and its width in columns.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SidebarAt {
    pub side: Side,
    pub cols: u16,
}

/// The pane grid.
#[derive(Clone, Copy)]
pub struct Grid<'a> {
    pub root: &'a SplitNode,
    pub maximized: Option<LeafId>,
    /// Which panes have a tab strip.
    pub chrome: &'a HashMap<LeafId, PaneChrome>,
    /// The grid's width in columns, and the columns each strip's control
    /// cluster takes: a corner pane too narrow to hold its inset beside its
    /// cluster and a few columns of tabs gives up nothing.
    pub width: u16,
    pub cluster: u16,
}

/// The parts of the frame that decide who holds the first row's ends.
#[derive(Clone, Copy)]
pub struct FirstRow<'a> {
    pub menu: MenuRow,
    /// The dock column is shown (it is always on the left).
    pub dock: bool,
    pub sidebar: Option<SidebarAt>,
    /// `None` on a placeholder page.
    pub grid: Option<Grid<'a>>,
}

/// What on the body's top gives up an end of the row.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Holder {
    /// The sidebar's first header row.
    Sidebar,
    /// The tab strip of a pane in a corner of the grid.
    Pane(LeafId),
}

/// Who gives up which columns.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Placement {
    /// Nothing was asked, or the right end could not be kept free: nothing
    /// gives anything up, and the window keeps its system title bar.
    Off,
    /// The menu bar's row starts and ends this many columns in.
    MenuBar(TitleBarInsets),
    /// The top of the body: `right` gives up `want.right` columns for the
    /// caption buttons and `left`, when something at that end can,
    /// `want.left` for the logo.
    Body {
        want: TitleBarInsets,
        left: Option<Holder>,
        right: Holder,
    },
}

/// The sidebar keeps at least this many columns of its own beside an inset,
/// or the inset goes elsewhere (or nowhere).
const SIDEBAR_MIN_OWN: u16 = 6;

/// Decide who gives up the columns `want` asks for.
pub fn place(want: Option<TitleBarInsets>, row: &FirstRow<'_>) -> Placement {
    let Some(want) = want.filter(|w| !w.is_empty()) else {
        return Placement::Off;
    };
    match row.menu {
        MenuRow::Transient if place_body(want, row) == Placement::Off => Placement::Off,
        // The menu row starts right of the dock, so the dock (when shown)
        // is what is at the left end.
        MenuRow::Shown | MenuRow::Transient => Placement::MenuBar(TitleBarInsets {
            left: if row.dock { 0 } else { want.left },
            right: want.right,
        }),
        MenuRow::Hidden => place_body(want, row),
    }
}

/// [`place`] for a first row without the menu bar.
fn place_body(want: TitleBarInsets, row: &FirstRow<'_>) -> Placement {
    let fits = |cols: u16, inset: u16| cols >= inset + SIDEBAR_MIN_OWN;
    let corners = row
        .grid
        .map(|g| (corner_widths(g.root, g.maximized, g.width), g));
    // A corner pane with a strip `width` wide that holds `inset` columns
    // beside its cluster and a few columns of tabs.
    let pane = |(leaf, width): (LeafId, u16), g: Grid<'_>, inset: u16| {
        let ok = g.chrome.get(&leaf).is_some_and(|c| c.tabs)
            && width >= inset + g.cluster + PANE_MIN_TABS;
        ok.then_some(Holder::Pane(leaf))
    };
    let sidebar_on = |side: Side, inset: u16| match row.sidebar {
        Some(s) if s.side == side => Some(fits(s.cols, inset).then_some(Holder::Sidebar)),
        _ => None,
    };

    // The right end: without it, nothing.
    let right = sidebar_on(Side::Right, want.right)
        .unwrap_or_else(|| corners.and_then(|((_, r), g)| pane(r, g, want.right)));
    let Some(right) = right else {
        return Placement::Off;
    };

    // The left end: optional, and never beside the dock.
    let left = match row.dock {
        true => None,
        false => sidebar_on(Side::Left, want.left).unwrap_or_else(|| {
            corners.and_then(|((l, _), g)| {
                // One pane in both corners holds both insets.
                let beside = match right == Holder::Pane(l.0) {
                    true => want.right,
                    false => 0,
                };
                pane(l, g, want.left + beside)
            })
        }),
    };
    Placement::Body { want, left, right }
}

impl Placement {
    /// What was kept, for the window.
    pub fn kept(&self) -> Option<TitleBarInsets> {
        match *self {
            Self::Off => None,
            Self::MenuBar(insets) => Some(insets),
            Self::Body { want, left, .. } => Some(TitleBarInsets {
                left: if left.is_some() { want.left } else { 0 },
                right: want.right,
            }),
        }
    }

    /// What the menu bar's row keeps free.
    pub fn menu_bar(&self) -> TitleBarInsets {
        match *self {
            Self::MenuBar(insets) => insets,
            _ => TitleBarInsets::NONE,
        }
    }

    /// What the sidebar's first header row keeps free.
    pub fn sidebar(&self) -> TitleBarInsets {
        self.held_by(Holder::Sidebar)
    }

    /// What each corner pane's tab strip keeps free: the top-left pane's at
    /// its start, the top-right one's at its end (both, for one pane in both
    /// corners).
    pub fn panes(&self) -> Vec<(LeafId, TitleBarInsets)> {
        let Self::Body { left, right, .. } = *self else {
            return Vec::new();
        };
        let mut out: Vec<(LeafId, TitleBarInsets)> = Vec::new();
        for h in left.into_iter().chain([right]) {
            if let Holder::Pane(leaf) = h {
                if !out.iter().any(|(l, _)| *l == leaf) {
                    out.push((leaf, self.held_by(h)));
                }
            }
        }
        out
    }

    fn held_by(&self, holder: Holder) -> TitleBarInsets {
        let Self::Body { want, left, right } = *self else {
            return TitleBarInsets::NONE;
        };
        TitleBarInsets {
            left: if left == Some(holder) { want.left } else { 0 },
            right: if right == holder { want.right } else { 0 },
        }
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

    fn grid<'a>(root: &'a SplitNode, chrome: &'a HashMap<LeafId, PaneChrome>) -> Grid<'a> {
        Grid {
            root,
            maximized: None,
            chrome,
            width: 100,
            cluster: 4,
        }
    }

    fn body<'a>(sidebar: Option<SidebarAt>, grid: Option<Grid<'a>>) -> FirstRow<'a> {
        FirstRow {
            menu: MenuRow::Hidden,
            dock: false,
            sidebar,
            grid,
        }
    }

    const LEFT_30: SidebarAt = SidebarAt {
        side: Side::Left,
        cols: 30,
    };

    #[test]
    fn the_menu_bar_takes_the_inset_when_shown() {
        let row = FirstRow {
            menu: MenuRow::Shown,
            ..body(Some(LEFT_30), None)
        };
        let p = place(Some(WANT), &row);
        assert_eq!(p, Placement::MenuBar(WANT));
        assert_eq!(p.kept(), Some(WANT));
        assert!(p.panes().is_empty() && p.sidebar().is_empty());
        // With the dock at the left end, no logo.
        let row = FirstRow { dock: true, ..row };
        assert_eq!(
            place(Some(WANT), &row).kept(),
            Some(TitleBarInsets { left: 0, right: 15 })
        );
    }

    #[test]
    fn without_the_menu_the_corner_strips_take_it() {
        let root = split(SplitDirection::Vertical, leaf(1), leaf(2), 10);
        let chrome = chrome(&[1, 2], true);
        let p = place(Some(WANT), &body(None, Some(grid(&root, &chrome))));
        assert_eq!(p.kept(), Some(WANT));
        assert_eq!(
            p.panes(),
            vec![
                (id(1), TitleBarInsets { left: 4, right: 0 }),
                (id(2), TitleBarInsets { left: 0, right: 15 }),
            ]
        );
        // One pane is both corners and keeps both ends.
        let root = leaf(1);
        let chrome = super::tests::chrome(&[1], true);
        let p = place(Some(WANT), &body(None, Some(grid(&root, &chrome))));
        assert_eq!(p.panes(), vec![(id(1), WANT)]);
    }

    #[test]
    fn a_left_sidebar_takes_the_logo_and_a_right_one_the_buttons() {
        let root = leaf(1);
        let chrome = chrome(&[1], true);
        let p = place(Some(WANT), &body(Some(LEFT_30), Some(grid(&root, &chrome))));
        assert_eq!(p.sidebar(), TitleBarInsets { left: 4, right: 0 });
        assert_eq!(
            p.panes(),
            vec![(id(1), TitleBarInsets { left: 0, right: 15 })]
        );
        let right = SidebarAt {
            side: Side::Right,
            ..LEFT_30
        };
        let p = place(Some(WANT), &body(Some(right), Some(grid(&root, &chrome))));
        assert_eq!(p.sidebar(), TitleBarInsets { left: 0, right: 15 });
        assert_eq!(
            p.panes(),
            vec![(id(1), TitleBarInsets { left: 4, right: 0 })]
        );
        assert_eq!(p.kept(), Some(WANT));
    }

    #[test]
    fn no_strips_no_caption() {
        // Tab bar off and no menu: nothing at the right end can make room.
        let root = leaf(1);
        let no_tabs = chrome(&[1], false);
        assert_eq!(
            place(Some(WANT), &body(None, Some(grid(&root, &no_tabs)))),
            Placement::Off
        );
        // A placeholder page has no grid at all.
        assert_eq!(place(Some(WANT), &body(None, None)), Placement::Off);
        // Nothing asked: nothing given.
        let tabs = chrome(&[1], true);
        assert_eq!(
            place(None, &body(None, Some(grid(&root, &tabs)))),
            Placement::Off
        );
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
        let ((_, lw), (_, rw)) = corner_widths(&root, None, 100);
        assert!(rw < 15 + 4 + PANE_MIN_TABS, "right pane {rw} wide");
        assert!(lw > 40);
        assert_eq!(
            place(Some(WANT), &body(None, Some(grid(&root, &chrome)))).kept(),
            None
        );
        // Three times as wide, it is about 36 and does.
        let wide = Grid {
            width: 300,
            ..grid(&root, &chrome)
        };
        assert_eq!(
            place(Some(WANT), &body(None, Some(wide))).kept(),
            Some(WANT)
        );
    }

    #[test]
    fn a_transient_menu_takes_the_inset_only_if_the_row_under_it_could() {
        let root = leaf(1);
        let no_tabs = chrome(&[1], false);
        let row = FirstRow {
            menu: MenuRow::Transient,
            ..body(None, Some(grid(&root, &no_tabs)))
        };
        // Tab bar off: without the menu there is no caption, so the menu
        // showing for a moment must not bring one.
        assert_eq!(place(Some(WANT), &row), Placement::Off);
        let tabs = chrome(&[1], true);
        let row = FirstRow {
            grid: Some(grid(&root, &tabs)),
            ..row
        };
        assert_eq!(place(Some(WANT), &row).menu_bar(), WANT);
    }

    #[test]
    fn a_narrow_sidebar_gives_no_room() {
        let root = leaf(1);
        let chrome = chrome(&[1], true);
        let narrow = SidebarAt {
            side: Side::Right,
            cols: 12,
        };
        assert_eq!(
            place(Some(WANT), &body(Some(narrow), Some(grid(&root, &chrome)))),
            Placement::Off
        );
    }
}
