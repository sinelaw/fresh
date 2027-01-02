//! Layout (plan phase L3). Golden rectangles, boundaries, the cache, and the
//! determinism of flex division.

use fresh_ui::{
    col, distribute, layout_reader, row, text, viewport, Align, BuildCx, Component, ComponentExt,
    Constraints, Draw, Key, Node, Rect, Size, Sizing, Ui,
};

const FRAME: Size = Size { w: 80, h: 24 };

fn ui() -> Ui<()> {
    Ui::new()
}

/// The tutorial's screen: a one-row title, then a row of a fixed sidebar and a
/// flexible body.
fn screen() -> Node<()> {
    col().children([
        text("My Tasks").h(Sizing::Cells(1)),
        row()
            .flex(1)
            .children([text("tags").w(Sizing::Cells(20)), text("body").flex(1)]),
    ])
}

#[test]
fn constraints_resolve_to_the_documented_rectangles() {
    let mut ui = ui();
    ui.frame(screen(), FRAME);

    assert_eq!(ui.rect(ui.root().unwrap()), Rect::new(0, 0, 80, 24));
    assert_eq!(
        ui.rect(ui.at(&[0]).unwrap()),
        Rect::new(0, 0, 80, 1),
        "title"
    );
    assert_eq!(
        ui.rect(ui.at(&[1]).unwrap()),
        Rect::new(0, 1, 80, 23),
        "body row"
    );
    assert_eq!(
        ui.rect(ui.at(&[1, 0]).unwrap()),
        Rect::new(0, 1, 20, 23),
        "sidebar"
    );
    assert_eq!(
        ui.rect(ui.at(&[1, 1]).unwrap()),
        Rect::new(20, 1, 60, 23),
        "body"
    );
}

#[test]
fn auto_height_inside_a_flex_column_inside_a_modal() {
    // The modal is a fixed 40x10 region; inside it a column with a flexible
    // header area and a list that takes only what its rows need.
    let mut ui = ui();
    ui.frame(
        col().w(Sizing::Cells(40)).h(Sizing::Cells(10)).children([
            text("header").flex(1),
            col().children([text("a"), text("b"), text("c")]),
        ]),
        FRAME,
    );

    let list = ui.at(&[1]).unwrap();
    assert_eq!(
        ui.size_of(list),
        Size::new(40, 3),
        "Auto is exactly the rows"
    );
    assert_eq!(
        ui.rect(ui.at(&[0]).unwrap()),
        Rect::new(0, 0, 40, 7),
        "flex takes the rest"
    );
    assert_eq!(ui.rect(list), Rect::new(0, 7, 40, 3));
}

#[test]
fn every_child_flex_in_zero_space_gives_every_child_zero() {
    let mut ui = ui();
    ui.frame(
        col().h(Sizing::Cells(0)).children([row()
            .flex(1)
            .children([text("a").flex(1), text("b").flex(1)])]),
        FRAME,
    );
    let r = ui.at(&[0]).unwrap();
    assert_eq!(ui.size_of(r).h, 0);
    assert_eq!(ui.size_of(ui.at(&[0, 0]).unwrap()).h, 0);
    assert_eq!(ui.size_of(ui.at(&[0, 1]).unwrap()).h, 0);
}

#[test]
fn text_wraps_to_a_width_a_sibling_determined() {
    let mut ui = ui();
    let spec = ui
        .frame(
            row()
                .w(Sizing::Cells(30))
                .h(Sizing::Cells(10))
                // Start, not the default Stretch, so the text keeps its own
                // height instead of filling the row.
                .align(Align::Start)
                .children([
                    text("gutter").w(Sizing::Cells(10)),
                    text("one two three four five six seven")
                        .wrap()
                        .w(Sizing::Flex(1)),
                ]),
            FRAME,
        )
        .clone();

    let wrapped = ui.at(&[1]).unwrap();
    // 20 columns are left after the gutter; the height follows from the width.
    assert_eq!(ui.rect(wrapped), Rect::new(10, 0, 20, 2));

    // The rows layout reserved are exactly the rows paint emits.
    let lines = spec
        .items
        .iter()
        .find_map(|i| match &i.draw {
            fresh_ui::Draw::Lines(l) if i.id == wrapped => Some(l.clone()),
            _ => None,
        })
        .expect("the wrapped text");
    assert_eq!(
        lines.iter().map(|l| l.to_string()).collect::<Vec<_>>(),
        vec!["one two three four", "five six seven"]
    );
}

#[test]
fn flex_remainders_are_deterministic() {
    // 10 cells over three equal children: 4, 3, 3 — the extra cell goes to the
    // earliest child, on every run.
    assert_eq!(distribute(10, &[1, 1, 1]), vec![4, 3, 3]);
    assert_eq!(distribute(10, &[1, 1, 1]), vec![4, 3, 3]);
    assert_eq!(distribute(7, &[2, 1]), vec![5, 2]);
    assert_eq!(distribute(0, &[1, 1]), vec![0, 0]);
    assert_eq!(distribute(5, &[0, 0]), vec![0, 0], "no weight, no cells");

    let mut ui = ui();
    ui.frame(
        row().w(Sizing::Cells(10)).h(Sizing::Cells(1)).children([
            text("a").w(Sizing::Flex(1)),
            text("b").w(Sizing::Flex(1)),
            text("c").w(Sizing::Flex(1)),
        ]),
        FRAME,
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()), Rect::new(0, 0, 4, 1));
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()), Rect::new(4, 0, 3, 1));
    assert_eq!(ui.rect(ui.at(&[2]).unwrap()), Rect::new(7, 0, 3, 1));
}

// -- boundaries and the cache -----------------------------------------------

struct Label(&'static str);

impl Component<()> for Label {
    type State = u32;
    fn build(&self, s: &u32, _cx: &mut BuildCx<'_, ()>) -> Node<()> {
        text(format!("{} {}", self.0, s))
    }
}

fn boxed_label() -> Node<()> {
    col().children([
        text("top").h(Sizing::Cells(1)),
        // A fixed-size box: nothing inside it can change its size.
        col()
            .w(Sizing::Cells(20))
            .h(Sizing::Cells(3))
            .child(Label("n").node()),
        text("bottom").h(Sizing::Cells(1)),
    ])
}

#[test]
fn a_dirty_node_inside_a_fixed_box_relayouts_that_box_and_nothing_above() {
    let mut ui = ui();
    ui.frame(boxed_label(), FRAME);

    let root = ui.root().unwrap();
    let fixed = ui.at(&[1]).unwrap();
    let label = ui.at(&[1, 0]).unwrap();
    let sibling = ui.at(&[0]).unwrap();

    let before_root = ui.layouts(root);
    let before_sibling = ui.layouts(sibling);
    let before_fixed = ui.layouts(fixed);

    ui.set_state::<u32>(label, |s| *s += 1);
    ui.tick();

    assert_eq!(
        ui.layouts(root),
        before_root,
        "the root was not measured again"
    );
    assert_eq!(
        ui.layouts(sibling),
        before_sibling,
        "nor an unrelated sibling"
    );
    assert!(ui.layouts(fixed) > before_fixed, "the boundary was");
}

#[test]
fn a_clean_node_handed_equal_constraints_is_not_visited() {
    let mut ui = ui();
    ui.frame(screen(), FRAME);
    let sidebar = ui.at(&[1, 0]).unwrap();
    let body = ui.at(&[1, 1]).unwrap();
    let before_sidebar = ui.layouts(sidebar);
    let before_body = ui.layouts(body);

    // Same description, same frame: layout has nothing to do.
    ui.frame(screen(), FRAME);
    assert_eq!(
        ui.layouts(sidebar),
        before_sidebar,
        "cached result returned"
    );
    assert_eq!(ui.layouts(body), before_body);

    // A narrower frame changes what the flexible child is given, so it is
    // measured again — while the fixed-width sidebar, whose constraints are
    // unchanged, still is not.
    ui.frame(screen(), Size::new(70, 24));
    assert!(ui.layouts(body) > before_body, "the flexible child");
    assert_eq!(
        ui.layouts(sidebar),
        before_sidebar,
        "the fixed one is untouched"
    );
}

// -- constraint-dependent structure ------------------------------------------

#[test]
fn a_layout_reader_receives_its_constraints_during_the_pass() {
    use std::cell::RefCell;
    use std::rc::Rc;

    let seen: Rc<RefCell<Vec<Constraints>>> = Rc::default();
    let s = seen.clone();

    let mut ui = ui();
    ui.frame(
        row().children([
            text("gutter").w(Sizing::Cells(12)),
            layout_reader(move |info| {
                s.borrow_mut().push(info.constraints);
                // How many rows fit is a function of the constraints, so the
                // structure can only be decided here.
                col().children((0..info.constraints.max_h.min(4)).map(|i| text(format!("row {i}"))))
            })
            .flex(1),
        ]),
        Size::new(40, 3),
    );

    let got = seen.borrow().clone();
    assert_eq!(got.len(), 1);
    assert_eq!(got[0].max_w, 28, "the width left after the gutter");
    assert_eq!(got[0].max_h, 3);
    assert_eq!(
        ui.children(ui.at(&[1, 0]).unwrap()).len(),
        3,
        "three rows fit"
    );
}

/// **A measured band is asked for and then stated, in the one pass.**
///
/// An item-scrolled window is addressable by index because every item is the
/// same height, and the builder has to give each item that height — so when the
/// number is a fact of layout rather than of the caller, the viewport asks
/// first and tells afterwards. Both asks happen inside a single layout, which
/// is what keeps a measured band from costing a frame of the window built
/// against the wrong number.
#[test]
fn an_item_window_asks_for_its_band_before_it_states_it() {
    use fresh_ui::{Axis, Band, Input, Mods, Point};
    use std::cell::RefCell;
    use std::rc::Rc;

    let seen: Rc<RefCell<Vec<Option<Band>>>> = Rc::default();
    let s = seen.clone();

    let mut ui = ui();
    ui.frame(
        viewport(layout_reader(move |info| {
            s.borrow_mut().push(info.band);
            match info.band {
                // The answer: one item is as tall as what comes back.
                Some(Band::Measuring) => col().children([text("a"), text("b"), text("c")]),
                band => {
                    let h = match band {
                        Some(Band::Cells(h)) => h,
                        _ => 1,
                    };
                    let win = info.scroll_window.unwrap_or_default();
                    let first = win.y.max(0) as usize;
                    col().children(
                        (first..first + win.h as usize)
                            .map(|i| text(format!("row {i}")).h(Sizing::Cells(h)).key(i)),
                    )
                }
            }
        }))
        .items(20)
        .item_rows_measured(),
        Size::new(20, 9),
    );

    assert_eq!(
        seen.borrow().first().copied().flatten(),
        Some(Band::Measuring),
        "the first thing the builder is asked is how tall an item is"
    );
    assert!(
        seen.borrow().contains(&Some(Band::Cells(3))),
        "and it is told the answer: {:?}",
        seen.borrow()
    );
    // Nine cells of window over three-cell items is a window of three items,
    // and each of them sits on the band the answer set.
    let row = |ui: &Ui<()>, i: usize| {
        ui.rect(
            ui.find_by_key(&Key::from(i))
                .unwrap_or_else(|| panic!("row {i}")),
        )
    };
    assert_eq!(row(&ui, 0), Rect::new(0, 0, 20, 3));
    assert_eq!(row(&ui, 2), Rect::new(0, 6, 20, 3));

    // And a scroll is arithmetic over that band — the band is not asked for
    // again, which is the whole of what "index addressable" buys.
    seen.borrow_mut().clear();
    ui.dispatch(Input::Wheel {
        pos: Point::new(1, 1),
        delta: 2,
        axis: Axis::Vertical,
        mods: Mods::NONE,
    });
    ui.tick();
    assert!(
        !seen.borrow().is_empty() && !seen.borrow().contains(&Some(Band::Measuring)),
        "a scroll re-ran the builder as {:?}",
        seen.borrow()
    );
    assert_eq!(
        row(&ui, 2),
        Rect::new(0, 0, 20, 3),
        "the window moved two items"
    );
}

#[test]
#[should_panic(expected = "geometry is not readable during build")]
fn geometry_is_not_readable_during_build() {
    use std::cell::RefCell;
    use std::rc::Rc;

    struct Peeker(Rc<RefCell<Option<*const Ui<()>>>>);

    // A component that reaches for geometry mid-build. The reference is
    // obtained the only way a component could: through shared state the
    // application handed it.
    impl Component<()> for Peeker {
        type State = ();
        fn build(&self, _s: &(), cx: &mut BuildCx<'_, ()>) -> Node<()> {
            let p = self.0.borrow().expect("wired");
            // SAFETY-free equivalent of an application handing a component a
            // handle it should not use here; the assert is what is under test.
            let ui: &Ui<()> = unsafe { &*p };
            let _ = ui.rect(cx.id());
            text("x")
        }
    }

    let cell: Rc<RefCell<Option<*const Ui<()>>>> = Rc::default();
    let mut ui: Ui<()> = Ui::new();
    *cell.borrow_mut() = Some(&ui as *const _);
    ui.frame(Peeker(cell).node(), FRAME);
}

#[test]
fn alignment_places_children_across_the_cross_axis() {
    let mut ui = ui();
    ui.frame(
        col()
            .w(Sizing::Cells(20))
            .h(Sizing::Cells(3))
            .align(Align::Center)
            .children([text("ab"), text("cdef")]),
        FRAME,
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()), Rect::new(9, 0, 2, 1));
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()), Rect::new(8, 1, 4, 1));
}

#[test]
fn padding_border_and_gap_come_out_of_the_content_box() {
    let mut ui = ui();
    ui.frame(
        col()
            .w(Sizing::Cells(20))
            .h(Sizing::Cells(10))
            .pad(2, 1)
            .border()
            .gap(1)
            .children([text("a").h(Sizing::Cells(1)), text("b").h(Sizing::Cells(1))]),
        FRAME,
    );
    // pad 2/1 plus a 1-cell border on each side.
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()), Rect::new(3, 2, 14, 1));
    assert_eq!(
        ui.rect(ui.at(&[1]).unwrap()),
        Rect::new(3, 4, 14, 1),
        "one row of gap"
    );
}

#[test]
fn a_viewport_clips_its_children_and_scrolls_them() {
    let mut ui = ui();
    let rows: Vec<Node<()>> = (0..20).map(|i| text(format!("row {i}"))).collect();
    ui.frame(
        viewport(col().children(rows))
            .w(Sizing::Cells(20))
            .h(Sizing::Cells(5)),
        FRAME,
    );
    let vp = ui.root().unwrap();
    assert_eq!(ui.size_of(vp), Size::new(20, 5));
    assert_eq!(
        ui.scroll(vp).1,
        Size::new(20, 20),
        "content is taller than the window"
    );
    assert_eq!(ui.rect(ui.at(&[0, 0]).unwrap()), Rect::new(0, 0, 20, 1));

    ui.scroll_to(vp, fresh_ui::Point::new(0, 6));
    ui.tick();
    assert_eq!(
        ui.rect(ui.at(&[0, 0]).unwrap()),
        Rect::new(0, -6, 20, 1),
        "scrolled above"
    );
    assert!(ui
        .rect(ui.at(&[0, 0]).unwrap())
        .intersect(ui.clip(ui.at(&[0, 0]).unwrap()))
        .is_empty());
    assert_eq!(
        ui.rect(ui.at(&[0, 6]).unwrap()),
        Rect::new(0, 0, 20, 1),
        "now at the top"
    );
}

// ---------------------------------------------------------------------------
// Floors: an extent that a shrinking container cannot take away
// ---------------------------------------------------------------------------

/// A `Flex` gap takes what is left — and what is left can be nothing.
///
/// This is the behaviour a floor exists to override, pinned first so the next
/// test means something.
#[test]
fn a_flex_gap_closes_completely_when_there_is_nothing_left() {
    let mut ui = ui();
    ui.frame(
        row().children([
            text("aaaaaaaa").w(Sizing::Cells(8)),
            row().flex(1),
            text("bb").w(Sizing::Cells(2)),
        ]),
        Size::new(10, 1),
    );
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).w, 0);
}

/// With a floor it does not close: the gap keeps its cells and the row
/// overflows, rather than the separation silently disappearing.
///
/// Overflowing is the honest outcome. A caller that writes `min_w(3)` is
/// saying three cells matter more than fitting; the alternative — quietly
/// giving zero — is the case that ships as a rendering bug nobody can see in
/// the description.
#[test]
fn a_floor_keeps_a_flex_gap_open_when_the_row_is_too_narrow() {
    let mut ui = ui();
    ui.frame(
        row().children([
            text("aaaaaaaa").w(Sizing::Cells(8)),
            row().flex(1).min_w(3),
            text("bb").w(Sizing::Cells(2)),
        ]),
        Size::new(10, 1),
    );
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).w, 3);
}

/// A floor is a floor, not a size: with room to spare the flex share wins.
#[test]
fn a_floor_does_not_cap_a_gap_that_has_room() {
    let mut ui = ui();
    ui.frame(
        row().children([
            text("aa").w(Sizing::Cells(2)),
            row().flex(1).min_w(3),
            text("bb").w(Sizing::Cells(2)),
        ]),
        Size::new(20, 1),
    );
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).w, 16);
}

/// It applies to the main axis of whichever direction the container runs, so
/// the same attribute reads correctly in a column.
#[test]
fn a_column_honours_the_height_floor() {
    let mut ui = ui();
    ui.frame(
        col().children([
            text("a").h(Sizing::Cells(8)),
            col().flex(1).min_h(3),
            text("b").h(Sizing::Cells(2)),
        ]),
        Size::new(10, 10),
    );
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).h, 3);
}

/// A floor on a node that is not flexible at all still holds: `Auto` content
/// narrower than the floor is padded out to it.
#[test]
fn a_floor_widens_content_that_would_be_narrower() {
    let mut ui = ui();
    ui.frame(
        row().children([text("ab").min_w(6), text("cd")]),
        Size::new(20, 1),
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()).w, 6);
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).x, 6);
}

/// The floor survives the compositions a real list is made of: a viewport
/// around a column of rows, each row ending in a badge pushed right by a
/// floored gap.
///
/// Isolated tests measure a `row()` whose parent hands it a definite width.
/// A list row's width arrives through a viewport and a constraint-dependent
/// builder, and that is the path a host actually uses — so it is the path the
/// floor has to hold on.
#[test]
fn a_floor_holds_inside_a_viewport() {
    let mut ui = ui();
    ui.frame(
        viewport(col().children([row().h(Sizing::Cells(1)).children([
            text("a rather long row title"),
            row().flex(1).min_w(3),
            text("#2").w(Sizing::Cells(2)),
        ])])),
        Size::new(20, 4),
    );
    let gap = ui.at(&[0, 0, 1]).expect("the gap");
    assert!(
        ui.rect(gap).w >= 3,
        "the gap collapsed to {} inside a viewport",
        ui.rect(gap).w
    );
}

/// A second frame re-measures every dirty boundary, not just the root.
///
/// The mark that a node needs layout stops at the nearest relayout boundary —
/// that is the point of boundaries. So re-measuring the *root* does not stand
/// in for the rest of the dirty list: the root walk hits each boundary's cache
/// and short-circuits above it, leaving it holding the previous frame's
/// measurement. `TextRender` shapes its rows during measure and paints from
/// them, so a boundary that was skipped paints last frame's text.
///
/// A layer is what made this reachable in practice: it dirties the root, the
/// root has no cached constraints to re-enter on, and the pass used to drop
/// the rest of the list on that account. The editor's status bar then painted
/// a stale row for every frame in which a menu was open.
#[test]
fn a_stale_boundary_is_re_measured_even_when_the_root_is_too() {
    let tree = |msg: &str, overlay: bool| {
        // `h(Cells(1))` hands the row tight constraints, which makes it a
        // relayout boundary — the marker from the text below stops there.
        // The inner `col` matters: it sits between the root and the boundary
        // and is itself clean, so a walk from the root stops there. Without
        // something in between, the root's own re-measure would reach the
        // boundary by accident and the bug would not show.
        let base = col().children([col().flex(1).children([
            row().h(Sizing::Cells(1)).children([text(msg)]),
            text("body").flex(1),
        ])]);
        if overlay {
            base.child(
                fresh_ui::layer()
                    .anchor(fresh_ui::Anchor::Screen(Align::Center))
                    .child(text("overlay")),
            )
        } else {
            base
        }
    };
    let lines = |ui: &Ui<()>| -> Vec<String> {
        ui.spec()
            .items
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => l.first().map(|s| s.to_string()),
                _ => None,
            })
            .collect()
    };

    // One `Ui` across both frames: the second frame is a reconcile, which is
    // how a host drives it.
    let mut ui = ui();
    ui.frame(tree("before", true), FRAME);
    assert!(lines(&ui).contains(&"before".to_string()));

    ui.frame(tree("after", false), FRAME);
    assert!(
        lines(&ui).contains(&"after".to_string()),
        "the boundary painted a stale row: {:?}",
        lines(&ui)
    );
}

/// A viewport given a loose extent is as big as its content, so new content
/// has to reach the box around it: a menu that swaps its rows for a longer,
/// wider menu's is that menu's size, not the last one's.
#[test]
fn a_box_around_a_loose_viewport_follows_its_content() {
    let tree = |lines: &[&str]| {
        let rows: Vec<Node<()>> = lines.iter().map(|l| text(*l)).collect();
        text("under").child(
            fresh_ui::layer()
                .anchor(fresh_ui::Anchor::Screen(Align::Start))
                .child(
                    col()
                        .border()
                        .key("box")
                        .child(fresh_ui::viewport(col().children(rows)).scrollbar()),
                ),
        )
    };
    let mut ui = ui();
    let mut size = |lines: &[&str]| {
        ui.frame(tree(lines), FRAME);
        let e = ui
            .find_by_key(&fresh_ui::Key::from("box"))
            .expect("the box");
        ui.rect(e).size()
    };
    assert_eq!(size(&["one", "two"]), Size::new(5, 4));
    assert_eq!(size(&["one", "two", "a longer row"]), Size::new(14, 5));
    assert_eq!(size(&["x"]), Size::new(3, 3));
    // Taller than the frame: the bar gets a column of its own.
    assert_eq!(size(&["four"; 30]), Size::new(7, 24));
}

/// **Priority decides who yields, declaration order decides who is placed
/// where.** The two were the same thing before: a row sizes its children
/// against the space that is left, in the order they were declared, so the
/// first-declared won every contest.
///
/// The status bar is the case this exists for. Its rule is "reserve the right
/// side, then spend what is left on the left side" — a precedence, which flex
/// cannot say, so the editor computed the answer outside layout and passed in
/// widths (`left_budget`). Here the same rule is two `priority` calls.
#[test]
fn a_higher_priority_child_is_sized_before_a_lower_one() {
    let row_of = |left_priority: u8, right_priority: u8| {
        row().children([
            text("a-very-long-left-hand-label")
                .w(Sizing::Cells(26))
                .priority(left_priority),
            text("RIGHT").w(Sizing::Cells(5)).priority(right_priority),
        ])
    };

    // Declaration order alone: the left child takes what it asked for and the
    // right one gets the remainder — three cells of a five-cell ask.
    let mut plain = ui();
    plain.frame(row_of(0, 0), Size::new(29, 1));
    assert_eq!(plain.rect(plain.at(&[0]).unwrap()).w, 26);
    assert_eq!(
        plain.rect(plain.at(&[1]).unwrap()).w,
        3,
        "the right side yielded"
    );

    // The same tree, with the right side reserved first. It keeps all five
    // cells and the left side truncates instead — and it is still drawn on
    // the right, because placement did not change.
    let mut reserved = ui();
    reserved.frame(row_of(0, 1), Size::new(29, 1));
    let left = reserved.rect(reserved.at(&[0]).unwrap());
    let right = reserved.rect(reserved.at(&[1]).unwrap());
    assert_eq!(right.w, 5, "the reserved side keeps its width");
    assert_eq!(left.w, 24, "the left side spends what is left");
    assert!(left.x < right.x, "placement is still declaration order");
}

/// **A priority changed on a live tree lays the row out again.** The same
/// row described twice into one `Ui`, the second time with the other child
/// reserved: the shares follow the new description, not the first frame's.
/// (A status bar's word count yields to a message while it is new, then ranks
/// with the rest again; a row that kept its old shares left the count cut to
/// "…" after the message was old.)
#[test]
fn a_priority_changed_on_a_live_tree_reshares_the_row() {
    let row_of = |left_priority: u8, right_priority: u8| {
        row().children([
            text("a-very-long-left-hand-label")
                .w(Sizing::Cells(26))
                .priority(left_priority),
            text("RIGHT").w(Sizing::Cells(5)).priority(right_priority),
        ])
    };
    let mut ui = ui();
    ui.frame(row_of(0, 1), Size::new(29, 1));
    assert_eq!(
        ui.rect(ui.at(&[1]).unwrap()).w,
        5,
        "first, the right is reserved"
    );
    ui.frame(row_of(1, 0), Size::new(29, 1));
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()).w, 26, "now the left is");
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).w, 3, "and the right yields");
    ui.frame(row_of(0, 1), Size::new(29, 1));
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).w, 5, "and back");
}

/// The default costs nothing: with no priority set anywhere, layout is
/// byte-identical to what it was before the concept existed.
#[test]
fn equal_priorities_keep_declaration_order() {
    let mut ui = ui();
    ui.frame(
        row().children([
            text("aaaa").w(Sizing::Cells(4)).priority(3),
            text("bbbb").w(Sizing::Cells(4)).priority(3),
            text("cccc").w(Sizing::Cells(4)).priority(3),
        ]),
        Size::new(9, 1),
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()).w, 4);
    assert_eq!(ui.rect(ui.at(&[1]).unwrap()).w, 4);
    assert_eq!(ui.rect(ui.at(&[2]).unwrap()).w, 1, "the last one yields");
}

// -- Elide -------------------------------------------------------------------

/// **A run that is given less than it measured at says so.**
///
/// Non-wrapping text is clipped by the enclosing box, which loses the fact that
/// anything was cut. That was survivable while a host truncated its own strings
/// first — but `priority` moved the decision into layout, so by the time the
/// width is known the host is no longer in the loop. The mark has to come from
/// the run.
#[test]
fn an_elided_run_marks_the_end_it_cut() {
    use fresh_ui::Elide;
    let painted = |e: Elide| {
        let mut ui: Ui<()> = Ui::new();
        let spec = ui
            .frame(
                row()
                    .w(Sizing::Cells(6))
                    .child(text("abcdefghij").elide(e).key(Key::from(1u64))),
                Size::new(6, 1),
            )
            .clone();
        spec.items
            .iter()
            .find(|i| i.key.as_ref() == Some(&Key::from(1u64)))
            .and_then(|i| match &i.draw {
                Draw::Lines(l) => l.first().map(|s| s.to_string()),
                _ => None,
            })
            .expect("the run painted")
    };
    // The head survives, and the cut is visible at the end.
    assert_eq!(painted(Elide::Tail), "abcde…");
    // The tail survives — a path keeps its filename.
    assert_eq!(painted(Elide::Head), "…fghij");
    // Unasked for, nothing changes: the box clips, exactly as before.
    assert_eq!(painted(Elide::None), "abcdefghij");
}

/// **Cells, not characters.** Counting `char`s puts the mark in the wrong place
/// for a wide glyph and can cut one in half. Four double-width glyphs in five
/// cells is two glyphs and the mark.
#[test]
fn eliding_counts_cells_and_never_splits_a_glyph() {
    use fresh_ui::Elide;
    let mut ui: Ui<()> = Ui::new();
    let spec = ui
        .frame(
            row()
                .w(Sizing::Cells(5))
                .child(text("漢字漢字").elide(Elide::Tail).key(Key::from(1u64))),
            Size::new(5, 1),
        )
        .clone();
    let painted = spec
        .items
        .iter()
        .find(|i| i.key.as_ref() == Some(&Key::from(1u64)))
        .and_then(|i| match &i.draw {
            Draw::Lines(l) => l.first().map(|s| s.to_string()),
            _ => None,
        })
        .expect("the run painted");
    assert_eq!(painted, "漢字…");
}

/// **A layer can be as wide as what it hangs off.**
///
/// A dropdown matches its button; a command palette matches the row it sits
/// above. Neither is expressible any other way: a layer measures against the
/// whole frame, so `flex` inside it reaches the frame's edge, and a cell count
/// is the caller measuring the anchor by hand — which is the arithmetic
/// anchoring exists to remove.
#[test]
fn a_stretched_layer_takes_its_anchor_width() {
    use fresh_ui::{layer, Anchor, Place};
    let build = |stretch: bool| {
        let mut ui: Ui<()> = Ui::new();
        let l = layer()
            .key(Key::from(9u64))
            .anchor(Anchor::Node(Key::from(1u64)))
            .place(Place::Above)
            .child(col().theme("x").child(text("hi")));
        let l = if stretch { l.stretch_to_anchor() } else { l };
        let spec = ui
            .frame(
                col().children([
                    row().h(Sizing::Cells(4)),
                    row()
                        .key(Key::from(1u64))
                        .w(Sizing::Cells(30))
                        .h(Sizing::Cells(1))
                        .theme("row")
                        .child(l),
                ]),
                Size::new(60, 10),
            )
            .clone();
        let r = spec
            .index
            .iter()
            .find(|(k, _)| *k == Key::from(9u64))
            .unwrap()
            .1
            .clone();
        spec.items[r.start].rect
    };
    // Left to itself, the layer is the width of its content.
    assert_eq!(build(false).w, 2, "\"hi\" is two cells");
    // Stretched, it is the width of the row it is placed above — and still
    // only as tall as it needs.
    let s = build(true);
    assert_eq!((s.w, s.h), (30, 1), "the anchor's width, its own height");
}

/// **A caret is a cell; a click position is a point.**
///
/// `Place::Below` an `Anchor::Point` lands on the point's own row, because a
/// point resolves to a zero-size rect and below a zero-height thing is itself.
/// That is right for what a point names — the context menu opens `Over` a click
/// position and wants exactly that. A caret occupies a cell, and a completion
/// popup placed below one must clear the character it is completing.
#[test]
fn below_a_cell_is_the_row_after_it_and_below_a_point_is_its_own() {
    use fresh_ui::{layer, Anchor, Place};
    let at = |a: Anchor| {
        let mut ui: Ui<()> = Ui::new();
        let spec = ui
            .frame(
                col().child(
                    layer()
                        .key(Key::from(3u64))
                        .anchor(a)
                        .place(Place::Below)
                        .child(col().theme("x").child(text("hi"))),
                ),
                Size::new(40, 12),
            )
            .clone();
        spec.index
            .iter()
            .find(|(k, _)| *k == Key::from(3u64))
            .and_then(|(_, r)| spec.items.get(r.start))
            .map(|i| i.rect.y)
            .expect("placed")
    };
    assert_eq!(
        at(Anchor::Point(5, 4)),
        4,
        "below a point is the point's row"
    );
    assert_eq!(
        at(Anchor::Cell(5, 4)),
        5,
        "below a cell is the row after it"
    );
}

/// **A layer can align within its anchor, not only match it.**
///
/// A notification hangs off the right edge of the row above it; a dropdown
/// matches its button's width. Both are relationships to the anchor, and
/// `stretch_to_anchor` was only the `Stretch` one — with no way to say the
/// others, a caller is back to measuring the anchor and subtracting.
#[test]
fn a_layer_aligns_on_the_axis_its_placement_leaves_free() {
    use fresh_ui::{layer, Align, Anchor, Place};
    let at = |align: Option<Align>| {
        let l = layer()
            .key(Key::from(4u64))
            .anchor(Anchor::Node(Key::from(1u64)))
            .place(Place::Above)
            .child(col().theme("x").child(text("hi")));
        let l = match align {
            Some(a) => l.align_to_anchor(a),
            None => l,
        };
        let mut ui: Ui<()> = Ui::new();
        let spec = ui
            .frame(
                col().children([
                    row().h(Sizing::Cells(4)),
                    row()
                        .key(Key::from(1u64))
                        .w(Sizing::Cells(30))
                        .h(Sizing::Cells(1))
                        .theme("row")
                        .child(l),
                ]),
                Size::new(60, 10),
            )
            .clone();
        let i = spec
            .index
            .iter()
            .find(|(k, _)| *k == Key::from(4u64))
            .and_then(|(_, r)| spec.items.get(r.start))
            .expect("placed");
        (i.rect.x, i.rect.w)
    };
    // Unaligned: the placement's own origin, the anchor's left edge.
    assert_eq!(at(None), (0, 2));
    assert_eq!(at(Some(Align::Start)), (0, 2));
    // "hi" is two cells; the anchor is thirty.
    assert_eq!(at(Some(Align::Center)), (14, 2));
    assert_eq!(
        at(Some(Align::End)),
        (28, 2),
        "flush with the anchor's right"
    );
    // Stretch is the case `stretch_to_anchor` already spelled, unchanged.
    assert_eq!(at(Some(Align::Stretch)), (0, 30));
}

/// **A host can say where something inside it is, and an anchor can name it.**
///
/// The tree hands a host leaf a rectangle and knows nothing about its interior,
/// so a layer anchored to a text caret names a thing the tree cannot locate.
/// The alternative is a screen coordinate in the description, which is the
/// caller doing the layout engine's job and carrying a number that goes stale.
/// So the owner of the space answers where the thing is, and the description
/// still names it.
#[test]
fn a_layer_can_anchor_to_a_rectangle_the_host_published() {
    let caret = Key::Str("caret".into());
    let popup = Key::Str("popup".into());
    let tree = || -> Node<()> {
        col().child(fresh_ui::host(1u64).flex(1)).child(
            fresh_ui::layer()
                .key(popup.clone())
                .anchor(fresh_ui::Anchor::Node(caret.clone()))
                .place(fresh_ui::Place::Below)
                .child(col().w(Sizing::Cells(10)).h(Sizing::Cells(3)).theme("p")),
        )
    };
    let rect_of = |ui: &Ui<()>| ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();

    // No element and no published rectangle: the anchor falls back, as a name
    // nobody answers always has.
    let mut ui: Ui<()> = Ui::new();
    ui.frame(tree(), FRAME);
    let fallback = rect_of(&ui);

    // The host says where its caret is; the layer lands on the row below it.
    ui.set_host_anchor(caret.clone(), Rect::new(30, 8, 1, 1));
    ui.place_layers(FRAME);
    let placed = rect_of(&ui);
    assert_eq!((placed.x, placed.y), (30, 9), "below the published cell");
    assert_ne!(placed, fallback, "publishing an anchor moved the layer");

    // It moves with the caret, without the description changing.
    ui.set_host_anchor(caret.clone(), Rect::new(12, 3, 1, 1));
    ui.place_layers(FRAME);
    assert_eq!((rect_of(&ui).x, rect_of(&ui).y), (12, 4));

    // Anchors are per-frame: a new frame with nothing published falls back
    // again rather than reusing a caret that has since moved.
    ui.frame(tree(), FRAME);
    assert_eq!(rect_of(&ui), fallback, "a stale caret is worse than none");
}

/// An element carrying the key wins: a published rectangle fills a gap, it
/// cannot shadow a real node.
#[test]
fn an_element_outranks_a_published_anchor_for_the_same_key() {
    let k = Key::Str("thing".into());
    let popup = Key::Str("popup".into());
    let mut ui: Ui<()> = Ui::new();
    ui.frame(
        col()
            .child(col().key(k.clone()).w(Sizing::Cells(4)).h(Sizing::Cells(2)))
            .child(
                fresh_ui::layer()
                    .key(popup.clone())
                    .anchor(fresh_ui::Anchor::Node(k.clone()))
                    .place(fresh_ui::Place::Below)
                    .child(col().w(Sizing::Cells(6)).h(Sizing::Cells(1)).theme("p")),
            ),
        FRAME,
    );
    let with_element = ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();
    ui.set_host_anchor(k.clone(), Rect::new(50, 20, 1, 1));
    ui.place_layers(FRAME);
    assert_eq!(
        ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap(),
        with_element,
        "the real node still answers for its own key"
    );
}

/// **A layer can be confined to a region rather than to the frame.**
///
/// A surface that floats over everything belongs to the frame. Some do not: a
/// popup hanging off a status bar must not put its right border on the
/// editor's scrollbar, and clamping to the frame lands it exactly there.
/// Shrinking the layer is not the same statement — that changes how big the
/// box is, when what is wanted is where it may go.
#[test]
fn a_layer_confined_to_a_region_clamps_to_that_region() {
    let area = Key::Str("area".into());
    let popup = Key::Str("popup".into());
    // The layer wants to sit at x=70 and is 20 wide, so it overhangs both the
    // frame (80) and the region (79) and has to be pulled back.
    let tree = |within: Option<Key>| -> Node<()> {
        let mut l = fresh_ui::layer()
            .key(popup.clone())
            .anchor(fresh_ui::Anchor::Point(70, 5))
            .place(fresh_ui::Place::Over)
            .fit(fresh_ui::Fit::CLAMP);
        if let Some(k) = within {
            l = l.within(k);
        }
        col().child(l.child(col().w(Sizing::Cells(20)).h(Sizing::Cells(2)).theme("p")))
    };
    let x_of = |ui: &Ui<()>| ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap().x;

    let mut ui: Ui<()> = Ui::new();
    ui.frame(tree(None), FRAME);
    assert_eq!(x_of(&ui), 60, "clamped to the frame's right edge");

    // The same layer, told it may only occupy the frame less its last column.
    let mut ui: Ui<()> = Ui::new();
    ui.frame(tree(Some(area.clone())), FRAME);
    ui.set_host_anchor(area.clone(), Rect::new(0, 0, FRAME.w - 1, FRAME.h));
    ui.place_layers(FRAME);
    assert_eq!(x_of(&ui), 59, "the reserved column is left alone");
}

/// **`Fit::SHRINK` gives up rows rather than covering the anchor.**
///
/// A box twelve rows tall placed above an anchor with only eight rows over it:
/// flip has nowhere to go and clamp slides it down over the anchor, which is
/// how a prompt's suggestion list came to hide the prompt (#3578). Shrink
/// measures against the room on the placed side, so the box is eight rows and
/// ends where the anchor starts.
#[test]
fn a_shrinking_layer_fits_the_room_on_its_side() {
    let anchor = Key::Str("anchor".into());
    let popup = Key::Str("popup".into());
    let tree = |fit: fresh_ui::Fit| -> Node<()> {
        col()
            .child(col().h(Sizing::Cells(8)))
            .child(col().key(anchor.clone()).h(Sizing::Cells(1)))
            .child(
                fresh_ui::layer()
                    .key(popup.clone())
                    .anchor(fresh_ui::Anchor::Node(anchor.clone()))
                    .place(fresh_ui::Place::Above)
                    .fit(fit)
                    .child(col().h(Sizing::Cells(12)).theme("p")),
            )
    };
    let size = Size::new(40, 9);
    let rect_of = |fit| {
        let mut ui: Ui<()> = Ui::new();
        ui.frame(tree(fit), size);
        ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap()
    };

    let clamped = rect_of(fresh_ui::Fit::FLIP.or(fresh_ui::Fit::CLAMP));
    assert!(
        clamped.bottom() > 8,
        "control: flip-then-clamp lands on the anchor row, got {clamped:?}"
    );

    let shrunk = rect_of(fresh_ui::Fit::SHRINK);
    assert_eq!(
        (shrunk.y, shrunk.h),
        (0, 8),
        "the box takes exactly the room above the anchor"
    );
}

/// A region also moves where a screen-anchored layer centres, and where it can
/// start: the bounds are the whole coordinate space the placement works in, not
/// just a right-hand limit.
#[test]
fn a_region_moves_the_origin_as_well_as_the_limit() {
    let area = Key::Str("area".into());
    let popup = Key::Str("popup".into());
    let mut ui: Ui<()> = Ui::new();
    ui.frame(
        col().child(
            fresh_ui::layer()
                .key(popup.clone())
                .anchor(fresh_ui::Anchor::Screen(Align::Center))
                .within(area.clone())
                .child(col().w(Sizing::Cells(10)).h(Sizing::Cells(2)).theme("p")),
        ),
        FRAME,
    );
    // A region 40 wide starting at x=20: the centre is 20 + (40-10)/2 = 35.
    ui.set_host_anchor(area.clone(), Rect::new(20, 4, 40, 10));
    ui.place_layers(FRAME);
    let r = ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();
    assert_eq!((r.x, r.y), (35, 4 + (10 - 2) / 2));
}

/// And it moves where a *point* starts, which is what lets a caller state a
/// coordinate in the space it already holds one in.
///
/// A plugin panel's dropdown anchors at a row and column inside the panel. The
/// panel's own origin is the shell's business, not the description's, so the
/// description names the region and the point — and before this, the point was
/// read as a frame coordinate and the pop-over opened in the top-left corner
/// whenever the panel was not already there.
#[test]
fn a_region_moves_where_a_point_anchor_starts() {
    let area = Key::Str("area".into());
    let popup = Key::Str("popup".into());
    let mut ui: Ui<()> = Ui::new();
    ui.frame(
        col().child(
            fresh_ui::layer()
                .key(popup.clone())
                .anchor(fresh_ui::Anchor::Point(3, 2))
                .place(fresh_ui::Place::Over)
                .within(area.clone())
                .child(col().w(Sizing::Cells(10)).h(Sizing::Cells(2)).theme("p")),
        ),
        FRAME,
    );
    ui.set_host_anchor(area.clone(), Rect::new(20, 4, 40, 10));
    ui.place_layers(FRAME);
    let r = ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();
    assert_eq!((r.x, r.y), (23, 6), "the region's origin plus the point");
}

/// A layer that names no region is unaffected: the frame's origin is `(0, 0)`,
/// so a screen coordinate stays a screen coordinate.
#[test]
fn a_point_with_no_region_is_still_a_frame_coordinate() {
    let popup = Key::Str("popup".into());
    let mut ui: Ui<()> = Ui::new();
    ui.frame(
        col().child(
            fresh_ui::layer()
                .key(popup.clone())
                .anchor(fresh_ui::Anchor::Point(12, 7))
                .place(fresh_ui::Place::Over)
                .child(col().w(Sizing::Cells(4)).h(Sizing::Cells(1)).theme("p")),
        ),
        FRAME,
    );
    let r = ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();
    assert_eq!((r.x, r.y), (12, 7));
}

/// A layer whose real anchor is inside a leaf places against *that*, not
/// against the rectangle it could name.
///
/// The dropdown case: the trigger row is a node, the `[value ▼]` button inside
/// it is not — a widget runtime laid the row's text out and the tree only
/// knows where the row is. The offset says where the button is within it, and
/// the pop-over opens under the button rather than under the row's left edge.
#[test]
fn an_offset_moves_the_anchor_the_layer_places_against() {
    let trigger = Key::Str("trigger".into());
    let popup = Key::Str("popup".into());
    let tree = |dx: i16| -> Node<()> {
        col().h(Sizing::Cells(1)).child(
            row()
                .key(trigger.clone())
                .h(Sizing::Cells(1))
                .w(Sizing::Cells(30))
                .child(
                    fresh_ui::layer()
                        .key(popup.clone())
                        .anchor(fresh_ui::Anchor::Parent)
                        .place(fresh_ui::Place::Below)
                        .offset(dx, 0)
                        .child(col().w(Sizing::Cells(8)).h(Sizing::Cells(3)).theme("p")),
                ),
        )
    };
    let at = |dx: i16| {
        let mut ui: Ui<()> = Ui::new();
        ui.frame(tree(dx), FRAME);
        let r = ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();
        (r.x, r.y)
    };
    assert_eq!(at(0), (0, 1), "the row's left edge, the row after it");
    assert_eq!(at(11), (11, 1), "the button's column, the row after it");
}

/// And the fit sees the moved anchor: a flip clears the button, not the row.
#[test]
fn an_offset_anchor_is_what_a_flip_clears() {
    let trigger = Key::Str("trigger".into());
    let popup = Key::Str("popup".into());
    let mut ui: Ui<()> = Ui::new();
    // The trigger is on the last row of the frame, so a pop-over three rows
    // tall cannot open below it and flips above.
    ui.frame(
        col().child(row().flex(1)).child(
            row()
                .key(trigger.clone())
                .h(Sizing::Cells(1))
                .w(Sizing::Cells(30))
                .child(
                    fresh_ui::layer()
                        .key(popup.clone())
                        .anchor(fresh_ui::Anchor::Parent)
                        .place(fresh_ui::Place::Below)
                        .fit(fresh_ui::Fit::FLIP.or(fresh_ui::Fit::CLAMP))
                        .offset(4, 0)
                        .child(col().w(Sizing::Cells(8)).h(Sizing::Cells(3)).theme("p")),
                ),
        ),
        FRAME,
    );
    let r = ui.find_by_key(&popup).map(|id| ui.rect_of(id)).unwrap();
    assert_eq!(
        (r.x, r.y, r.h),
        (4, FRAME.h as i32 - 1 - 3, 3),
        "above the trigger's row, still under the button's column"
    );
}

// ---------------------------------------------------------------------------
// Wrapping boxes
// ---------------------------------------------------------------------------

/// `n` fixed-width children in a wrapping row of the given width.
///
/// Nested in a column so the row's own height is free: as the root it would be
/// constrained to the frame, and the height is half of what these tests are
/// about.
fn wrapped(width: u16, gap: u16, widths: &[u16]) -> Ui<()> {
    let mut ui = ui();
    ui.frame(
        col().child(
            row()
                .wrap_children()
                .gap(gap)
                .children(
                    widths
                        .iter()
                        .map(|w| text("x").w(Sizing::Cells(*w)).h(Sizing::Cells(1)))
                        .collect::<Vec<_>>(),
                )
                .w(Sizing::Cells(width)),
        ),
        Size::new(width, 24),
    );
    ui
}

/// The wrapping row's own rectangle.
fn wrapper(ui: &Ui<()>) -> Rect {
    ui.rect(ui.at(&[0]).unwrap())
}

fn rects(ui: &Ui<()>, n: usize) -> Vec<Rect> {
    (0..n).map(|i| ui.rect(ui.at(&[0, i]).unwrap())).collect()
}

/// The same, justified to the main-axis end.
fn wrapped_end(width: u16, gap: u16, widths: &[u16]) -> Ui<()> {
    let mut ui = ui();
    ui.frame(
        col().child(
            row()
                .wrap_children()
                .justify_end()
                .gap(gap)
                .children(
                    widths
                        .iter()
                        .map(|w| text("x").w(Sizing::Cells(*w)).h(Sizing::Cells(1)))
                        .collect::<Vec<_>>(),
                )
                .w(Sizing::Cells(width)),
        ),
        Size::new(width, 24),
    );
    ui
}

/// **Flush right while they fit.** A footer's buttons settle against the end
/// of the row, which is what a caller would otherwise reach for a flex spacer
/// to get — and a flex spacer is `Auto` inside a wrapping box, by design.
#[test]
fn a_justified_wrapping_row_settles_against_the_end() {
    let ui = wrapped_end(30, 0, &[5, 5]);
    assert_eq!(
        rects(&ui, 2),
        vec![Rect::new(20, 0, 5, 1), Rect::new(25, 0, 5, 1)]
    );
}

/// **And wraps from the left when they do not.** Each line is justified on its
/// own, so the last line ends flush and the full lines are unchanged — nobody
/// measured the row to decide which of the two layouts this is.
#[test]
fn a_justified_wrapping_row_still_wraps() {
    let ui = wrapped_end(30, 0, &[10, 10, 10, 7]);
    assert_eq!(
        rects(&ui, 4),
        vec![
            Rect::new(0, 0, 10, 1),
            Rect::new(10, 0, 10, 1),
            Rect::new(20, 0, 10, 1),
            Rect::new(23, 1, 7, 1),
        ]
    );
}

/// Justification is the wrapping box's, and `Start` is what every box did
/// before the property existed.
#[test]
fn an_unjustified_wrapping_row_is_unchanged() {
    assert_eq!(
        rects(&wrapped(30, 0, &[5, 5]), 2),
        vec![Rect::new(0, 0, 5, 1), Rect::new(5, 0, 5, 1)]
    );
}

/// Children that fit are laid out exactly as a plain row lays them out — a
/// wrapping box that never wraps is not a different box.
#[test]
fn a_wrapping_row_that_fits_is_an_ordinary_row() {
    let ui = wrapped(30, 0, &[10, 10, 10]);
    assert_eq!(
        rects(&ui, 3),
        vec![
            Rect::new(0, 0, 10, 1),
            Rect::new(10, 0, 10, 1),
            Rect::new(20, 0, 10, 1)
        ]
    );
}

/// **The whole point.** The fourth child does not fit, so it starts a second
/// line and the container is two rows tall instead of one row wide and
/// overflowing.
#[test]
fn a_child_that_does_not_fit_starts_a_new_line() {
    let ui = wrapped(30, 0, &[10, 10, 10, 10]);
    assert_eq!(
        rects(&ui, 4),
        vec![
            Rect::new(0, 0, 10, 1),
            Rect::new(10, 0, 10, 1),
            Rect::new(20, 0, 10, 1),
            Rect::new(0, 1, 10, 1),
        ]
    );
    assert_eq!(wrapper(&ui).h, 2, "the row grew a line");
}

/// The gap is spent inside a line and between lines, and the fit test counts
/// it — two 10-wide children with a gap of 2 fit in 22, not in 21.
#[test]
fn the_gap_counts_toward_the_fit_and_between_the_lines() {
    let tight = wrapped(21, 2, &[10, 10]);
    assert_eq!(
        rects(&tight, 2),
        vec![Rect::new(0, 0, 10, 1), Rect::new(0, 3, 10, 1)],
        "21 is one cell short, so the second child wraps — and the line gap is          the same two cells, so the second line starts at 1 + 2"
    );

    let roomy = wrapped(22, 2, &[10, 10]);
    assert_eq!(
        rects(&roomy, 2),
        vec![Rect::new(0, 0, 10, 1), Rect::new(12, 0, 10, 1)],
        "22 is exactly enough"
    );
}

/// A child wider than the container gets a line to itself and overflows it.
/// The alternative — shrinking it — would silently contradict what it said
/// about its own width.
#[test]
fn a_child_too_wide_for_the_container_gets_its_own_line() {
    let ui = wrapped(10, 0, &[4, 20, 4]);
    let r = rects(&ui, 3);
    assert_eq!(r[0], Rect::new(0, 0, 4, 1));
    assert_eq!(r[1].y, 1, "the wide one starts a line");
    assert_eq!(r[2], Rect::new(0, 2, 4, 1), "and the next starts another");
}

/// **`Flex` is `Auto` here, and this is the test that says so.** A flexible
/// child would otherwise absorb the rest of its line, so nothing after it
/// could ever share one — wrapping and filling are opposite requests.
#[test]
fn a_flexible_child_does_not_swallow_its_line() {
    let mut ui = ui();
    ui.frame(
        col().child(
            row()
                .wrap_children()
                .children([
                    text("aaaa").flex(1).h(Sizing::Cells(1)),
                    text("bbbb").w(Sizing::Cells(4)).h(Sizing::Cells(1)),
                ])
                .w(Sizing::Cells(20)),
        ),
        Size::new(20, 24),
    );
    let r = rects(&ui, 2);
    assert_eq!(r[0].w, 4, "sized to its content, not to the line");
    assert_eq!(r[1].y, 0, "so the two share a line");
    assert_eq!(r[1].x, 4);
}

/// Within a line, a child that asked to fill the cross axis fills *that
/// line's* height — not the container's, which would put a short child on one
/// line at the height of a tall child on another.
#[test]
fn a_stretching_child_fills_its_own_line_and_not_the_container() {
    let mut ui = ui();
    ui.frame(
        col().child(
            row()
                .wrap_children()
                .align(Align::Stretch)
                .children([
                    text("a\nb\nc").w(Sizing::Cells(6)),
                    text("d").w(Sizing::Cells(6)),
                    text("e").w(Sizing::Cells(6)),
                ])
                .w(Sizing::Cells(12)),
        ),
        Size::new(12, 24),
    );
    let r = rects(&ui, 3);
    assert_eq!(r[0].h, 3, "three lines of text");
    assert_eq!(r[1].h, 3, "stretched to its line, which the tall one set");
    assert_eq!(r[2].y, 3, "the third child is on the second line");
    assert_eq!(r[2].h, 1, "whose height is its own content's");
}

/// It is a property of the box, not of rows: a wrapping column breaks into
/// columns when it runs out of rows.
#[test]
fn a_wrapping_column_breaks_into_columns() {
    let mut ui = ui();
    ui.frame(
        row().child(
            col()
                .wrap_children()
                .children(
                    (0..4)
                        .map(|_| text("x").h(Sizing::Cells(2)).w(Sizing::Cells(3)))
                        .collect::<Vec<_>>(),
                )
                .h(Sizing::Cells(4)),
        ),
        Size::new(40, 4),
    );
    assert_eq!(
        rects(&ui, 4),
        vec![
            Rect::new(0, 0, 3, 2),
            Rect::new(0, 2, 3, 2),
            Rect::new(3, 0, 3, 2),
            Rect::new(3, 2, 3, 2),
        ]
    );
}

/// A wrapping box with no children has no lines and no size, rather than one
/// empty line's worth of height.
#[test]
fn an_empty_wrapping_box_has_no_lines() {
    let ui = wrapped(10, 0, &[]);
    assert_eq!(wrapper(&ui).h, 0);
}

/// **`min_w` means the same thing in a stack as in a row.** "Never narrower
/// than this, whatever the sizing resolves to" — and a percentage that
/// resolves below the floor is exactly where the two could differ, so it is
/// exactly where an omission would hide.
///
/// A layer measures its child through the same path, which is how this was
/// found: a dialog sized `Pct(10)` with a 20-cell floor came out ten wide.
#[test]
fn a_stack_honours_its_childs_size_floor() {
    let mut ui = ui();
    ui.frame(
        fresh_ui::stack().child(text("x").w(Sizing::Pct(10)).min_w(20).h(Sizing::Cells(1))),
        Size::new(100, 24),
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()).w, 20, "the floor wins");
}

/// And the floor does not *become* the size: a percentage above it resolves
/// normally.
#[test]
fn a_stacks_floor_does_not_override_a_larger_size() {
    let mut ui = ui();
    ui.frame(
        fresh_ui::stack().child(text("x").w(Sizing::Pct(50)).min_w(20).h(Sizing::Cells(1))),
        Size::new(100, 24),
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()).w, 50);
}

/// The same on the cross axis, so `min_h` is not a second omission waiting.
#[test]
fn a_stack_honours_a_height_floor_too() {
    let mut ui = ui();
    ui.frame(
        fresh_ui::stack().child(text("x").h(Sizing::Pct(10)).min_h(6).w(Sizing::Cells(4))),
        Size::new(100, 20),
    );
    assert_eq!(ui.rect(ui.at(&[0]).unwrap()).h, 6);
}

// ---------------------------------------------------------------------------
// Pinned rows: a window whose top is spoken for
// ---------------------------------------------------------------------------

/// An index-scrolled window over `count` one-cell items in an eight-row box,
/// with the owner naming `pinned` and holding the offset at `at`. The reader
/// records what it was told and draws the pins above the run, the way a list
/// does.
fn pinned_window(
    count: u32,
    pinned: &[u32],
    at: u32,
    seen: Rc<RefCell<Option<(Rect, u16)>>>,
) -> Node<()> {
    let pins: Vec<u32> = pinned.to_vec();
    let reader = layout_reader(move |info| {
        let win = info.scroll_window.unwrap_or_default();
        *seen.borrow_mut() = Some((win, info.pinned));
        let indices = pins[..(info.pinned as usize).min(pins.len())]
            .iter()
            .copied()
            .chain(win.y.max(0) as u32..(win.y.max(0) as u32 + win.h as u32).min(count));
        col().children(indices.map(|i| text(format!("row {i}"))))
    });
    viewport(reader)
        .items(count)
        .pinned(pinned)
        .scroll(at)
        .scrollbar()
        .w(Sizing::Cells(20))
        .h(Sizing::Cells(8))
}

fn bar_of(ui: &Ui<()>) -> (u32, u32, u32, u16) {
    ui.spec()
        .items
        .iter()
        .find_map(|i| match i.draw {
            Draw::Scrollbar {
                offset,
                content,
                window,
                ..
            } => Some((offset, content, u32::from(window), i.rect.h)),
            _ => None,
        })
        .expect("a bar")
}

fn lines(ui: &Ui<()>) -> Vec<String> {
    ui.spec()
        .items
        .iter()
        .filter_map(|i| match &i.draw {
            Draw::Lines(l) => Some(l.iter().map(|s| s.to_string()).collect::<Vec<_>>().join("")),
            _ => None,
        })
        .collect()
}

use std::cell::RefCell;
use std::rc::Rc;

/// **The window the reader is handed is the run under the pins**, and the
/// ceiling is the smallest offset whose run reaches the end — past
/// `count - rows` by exactly the rows the pins took. A bar drawn against the
/// naive ceiling parked its thumb at the end of the track while the tree
/// still had rows below; this is the case that motivated pinning being the
/// window's business rather than a parallel column beside it.
#[test]
fn a_pinned_window_publishes_the_run_and_a_ceiling_that_accounts_for_the_pins() {
    let seen = Rc::new(RefCell::new(None));
    let mut ui = ui();
    // 40 items, 8 rows, two pinned: the run is 6 tall and the ceiling is 34.
    ui.frame(pinned_window(40, &[0, 1], 10, seen.clone()), FRAME);
    assert_eq!(
        *seen.borrow(),
        Some((Rect::new(0, 10, 19, 6), 2)),
        "the run starts at the offset, six tall under the two pins, in the \
         width the gutter leaves"
    );
    assert_eq!(
        lines(&ui),
        ["row 0", "row 1", "row 10", "row 11", "row 12", "row 13", "row 14", "row 15"]
    );

    // At the naive ceiling the tree still has rows below: the thumb is short
    // of the end. At the pinned ceiling it is flush.
    ui.frame(pinned_window(40, &[0, 1], 32, seen.clone()), FRAME);
    let (offset, content, window, track) = bar_of(&ui);
    assert_eq!((offset, content, window), (32, 40, 6));
    let (top, len) = Draw::scrollbar_thumb(offset, content, window, track);
    assert!(
        top + len < track,
        "not at the end at 32: {top}+{len} of {track}"
    );
    assert_eq!(lines(&ui).last().map(String::as_str), Some("row 37"));

    ui.frame(pinned_window(40, &[0, 1], 34, seen.clone()), FRAME);
    let (offset, content, window, track) = bar_of(&ui);
    let (top, len) = Draw::scrollbar_thumb(offset, content, window, track);
    assert_eq!(top + len, track, "flush at 34");
    assert_eq!(lines(&ui).last().map(String::as_str), Some("row 39"));
}

/// Pins never take the whole window: one row of the run always shows, so the
/// offset still names something, and the reader is told how many were kept.
#[test]
fn pins_never_take_the_whole_window() {
    let seen = Rc::new(RefCell::new(None));
    let mut ui = ui();
    ui.frame(
        pinned_window(40, &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9], 20, seen.clone()),
        FRAME,
    );
    let (win, pins) = seen.borrow().expect("read");
    assert_eq!(
        (win.y, win.h, pins),
        (20, 1, 7),
        "seven pins, one row of run"
    );
    assert_eq!(lines(&ui).len(), 8);
    assert_eq!(lines(&ui)[7], "row 20");
}

/// A framework-owned window with pins clamps the wheel at the pinned ceiling,
/// which is the same number the bar is drawn against.
#[test]
fn an_owned_pinned_window_scrolls_to_the_pinned_ceiling() {
    let seen = Rc::new(RefCell::new(None));
    let mut ui = ui();
    let reader = {
        let seen = seen.clone();
        move || {
            let n = pinned_window(40, &[0, 1], 0, seen.clone());
            // The same window, with the offset left to the framework.
            n.scroll_at(0, 0)
        }
    };
    ui.frame(reader(), FRAME);
    let vp = ui.root().unwrap();
    ui.dispatch(fresh_ui::Input::Wheel {
        pos: fresh_ui::Point::new(2, 2),
        delta: 1_000,
        axis: fresh_ui::Axis::Vertical,
        mods: fresh_ui::Mods::NONE,
    });
    ui.tick();
    assert_eq!(ui.scroll(vp).0.y, 34, "count - (rows - pinned)");
    assert_eq!(lines(&ui).last().map(String::as_str), Some("row 39"));
}

// -- columns -----------------------------------------------------------------

/// **Too wide, the widest column gives first**, a cell at a time, and none
/// goes below the floor — so a long path is cut before a short name is.
#[test]
fn columns_fit_by_taking_from_the_widest() {
    let c = fresh_ui::Columns::new(vec![10, 40, 8], 6);
    assert_eq!(c.fit(58), vec![10, 40, 8], "room enough: natural widths");
    assert_eq!(c.fit(46), vec![10, 28, 8], "the widest gives");
    assert_eq!(
        c.fit(20),
        vec![6, 7, 7],
        "until it fits, ties from the left"
    );
    assert_eq!(c.fit(10), vec![6, 6, 6], "and never below the floor");
    assert_eq!(
        fresh_ui::Columns::new(vec![4, 30], 6).fit(12),
        vec![4, 8],
        "a column narrower than the floor is left as it is"
    );
}

/// **Rows that share columns line their cells up**, whatever each cell's own
/// text is, and a cell too wide for its column is cut the way its text says.
#[test]
fn rows_sharing_columns_line_their_cells_up() {
    use fresh_ui::{Columns, Elide};
    use std::rc::Rc;
    let cols = Rc::new(Columns::new(vec![6, 12], 3));
    let r = |a: (&'static str, &'static str), b: (&'static str, &'static str)| {
        row()
            .h(Sizing::Cells(1))
            .gap(2)
            .columns(cols.clone())
            .children([text(a.1).key(a.0), text(b.1).elide(Elide::Head).key(b.0)])
    };
    let mut ui = ui();
    ui.frame(
        col().w(Sizing::Cells(16)).children([
            r(("xa", "ab"), ("xb", "/p")),
            r(("ya", "abcdef"), ("yb", "/src/project")),
        ]),
        FRAME,
    );
    let rect = |k: &'static str| ui.rect_of(ui.find_by_key(&Key::from(k)).unwrap());
    // 16 cells less one gap of 2 is 14 for 6 + 12: the path column gives 4.
    assert_eq!((rect("xa").x, rect("xa").w), (0, 6));
    assert_eq!((rect("xb").x, rect("xb").w), (8, 8));
    assert_eq!(
        (rect("ya").x, rect("ya").w),
        (0, 6),
        "the same column on every row"
    );
    assert_eq!((rect("yb").x, rect("yb").w), (8, 8));
    let painted = format!("{:?}", ui.spec().items);
    assert!(
        painted.contains("…project"),
        "a path keeps its tail: {painted}"
    );
}
