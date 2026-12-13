//! The settings dialog's box.
//!
//! Eleven modules and twenty thousand lines behind it; what moves here is the
//! outermost of the twenty-odd rectangles its painter records, which is the
//! one every other one is measured from. Same order as C.6 and the keybinding
//! editor: the frame first, the interior after.
//!
//! Ninety percent of the area, capped at 160 columns, centred with `area.x`
//! and `area.y` added back — the comment beside that addition says what it was
//! for: "centring with bare `area.width / 2` placed the modal at the FRAME
//! origin, where the dock then over-drew its left edge — hiding the title bar
//! and clipping the rounded top-left corner". Naming the region the layer may
//! occupy is that, said where the placing happens.
//!
//! **A surface, all the way down.** Every part of the dialog is a node that
//! answers its own press, the box included: its rounded ring, its ground,
//! the caption on its top edge and the divider between its two columns were
//! the last cells `render_settings` painted under the tree's overlay band,
//! and they are the layer's own now — as is the dim over everything behind
//! it (`Scrim::Dim`), and the claim that nothing behind it is interactive
//! (`Modality::Exclusive`). The modal pointer slot that used to sit under the
//! box to catch the presses no node answered is gone with the painter it was
//! routing to; a press on the box's slack stops at the box.

use std::rc::Rc;

use fresh_ui::{
    col, gesture, layout_reader, row, stack, text, viewport, Align, Anchor, BorderStyle, Event,
    GestureKind, LayoutInfo, Modality, MouseButton, Node, Place, PointerMode, Scrim, Sizing,
};

use crate::app::shell_host::shell_theme::{attrs, pair};

use super::msg::UiFact;

use super::msg::UiMsg;

/// Below this many columns *inside* the box, the dialog lays itself out
/// narrow: its categories become a horizontal strip and its five footer
/// buttons stack. `inner_area.width < 60` is where the painter's two
/// renderers parted, and it is the same number here.
pub const NARROW_BELOW: u16 = 60;

/// Never wider than this, however wide the area is.
pub const MAX_WIDTH: u16 = 160;
/// Below this the dialog does not open at all — the painter writes
/// "[Terminal too small for settings]" instead.
pub const MIN_AREA: (u16, u16) = (40, 10);

pub fn key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_modal".into())
}

/// The box's size in an area of `info`'s extent, or `None` when the area is
/// too small for the dialog to open.
pub fn fit(info: LayoutInfo) -> Option<(u16, u16)> {
    let (w, h) = (info.constraints.max_w, info.constraints.max_h);
    if w < MIN_AREA.0 || h < MIN_AREA.1 {
        return None;
    }
    Some(((w * 90 / 100).min(MAX_WIDTH), h * 90 / 100))
}

/// The dialog as a layer: centred on the frame, dimming everything behind
/// it, exclusive, and drawn by the tree from the ring in.
///
/// While there is no chrome — the box is empty, which is how it started — the
/// layer is `PointerMode::Ignore` instead: a rectangle and nothing else.
pub fn layer(c: Option<&Chrome>) -> Node<UiMsg> {
    let c = c.cloned();
    // **Centred on the frame, not on the chrome beside the dock.** The
    // painter was explicit about it — "`area` is the whole frame — these are
    // full-screen modals, so the dim pass covers the dock column too and each
    // dialog centres in the full window" — and it is the better reading
    // anyway: a dialog squeezed into whatever is left of the width next to a
    // wide dock is a dialog the dock has taken half of. `within` here confused
    // this modal with the *floating plugin panel*, which really does lay into
    // `chrome_area`. Layers fold in the overlay band, after every legacy
    // painter, so covering the dock column is safe now in a way it was not
    // when this was painted by hand.
    let has_chrome = c.is_some();
    let l = fresh_ui::layer()
        .anchor(Anchor::Screen(Align::Center))
        .place(Place::Over);
    let body = layout_reader(move |info: LayoutInfo| {
        let Some((w, h)) = fit(info) else {
            // The painter wrote "[Terminal too small for settings]" over the
            // editor, centred, and placed no box. The layer is centred
            // already; this is the message where the box would be.
            return match &c {
                None => col().key(key()).pointer_mode(PointerMode::Ignore),
                Some(_) => text(too_small())
                    .theme(pair("diagnostic.warning_fg", "editor.bg"))
                    .key(too_small_key()),
            };
        };
        // **Which layout is a question about this box, and it is answered
        // where the box is measured.** It used to be answered by asking the
        // *previous* frame's tree for this node's rectangle — so on the frame
        // that opened the dialog there was no node, the answer was "narrow",
        // and the dialog opened with a horizontal category strip and a
        // stacked footer at any terminal size, correcting itself only once
        // some later input rebuilt the description. `fit` has just derived
        // the width from the same constraints, so the question is already
        // answered here, one frame earlier and without a layout read.
        let wide = w.saturating_sub(2) >= NARROW_BELOW;
        let n = col().w(Sizing::Cells(w)).h(Sizing::Cells(h));
        match &c {
            None => n.key(key()).pointer_mode(PointerMode::Ignore),
            // One row of border, the search row, a blank gap, and then the
            // painter's body — `search_header_height + search_gap` in the
            // renderer, which is where it puts everything else.
            Some(c) => {
                // The body band: the category tree down its left, the
                // painter's panel to the right of the divider between them.
                // `Layout::horizontal([Length(24), Length(1), Min(40)])` is
                // where those three numbers come from — the tree's rectangle
                // was `chunks[0]` and the panel's `chunks[2]`, and the
                // painter reads the second back rather than splitting again.
                // The page: its header, then its cards in the window that
                // scrolls them. Both are the tree's in either layout.
                let page = || {
                    // A running search replaces the whole band with its
                    // results; otherwise it is the page's header and cards.
                    if let Some(r) = &c.results {
                        return col()
                            .w(Sizing::Flex(1))
                            .child(results(r).h(Sizing::Flex(1)));
                    }
                    let mut kids: Vec<Node<UiMsg>> = Vec::with_capacity(2);
                    if let Some(p) = &c.page {
                        kids.push(page_header(p));
                    }
                    kids.push(match &c.items {
                        Some(it) => items(it).h(Sizing::Flex(1)),
                        None => row().h(Sizing::Flex(1)).key(items_key()),
                    });
                    col().w(Sizing::Flex(1)).children(kids)
                };
                // **Which layout, not which parts are described.** The two
                // arrange the page differently — beside the category column,
                // or under the horizontal strip — and a search takes the tree
                // away without changing that. Reading `categories.is_none()`
                // as "narrow" put the wide layout's search results at the
                // box's left edge, straight over the divider.
                let body = match wide {
                    true => row().flex(1).children([
                        col()
                            .w(Sizing::Cells(CATEGORY_COLS))
                            .children(c.categories.iter().map(categories).collect::<Vec<_>>()),
                        divider(),
                        page().key(panel_key()),
                    ]),
                    // The narrow layout's categories are a horizontal strip:
                    // three rows with a rule under them, and the page below.
                    false => col().flex(1).children([
                        match &c.strip {
                            Some(s) => strip_band(s).h(Sizing::Cells(4)),
                            None => row().h(Sizing::Cells(4)),
                        },
                        page().h(Sizing::Flex(1)).key(panel_key()),
                    ]),
                };
                // Inside the ring — a bordered box holds its children inside
                // it by construction, so the rows the painter's border used
                // to occupy are not reserved here any more.
                let mut rows: Vec<Node<UiMsg>> = vec![
                    row().h(Sizing::Cells(1)).child(search_row(&c.search)),
                    // The blank row under the search bar —
                    // `search_header_height + search_gap` in the painter,
                    // which is where it measures its content band from.
                    row().h(Sizing::Cells(1)),
                    body.flex(1),
                ];
                if let Some(f) = &c.footer {
                    // The separator the painter drew one row above the
                    // buttons, then the buttons. The rule runs from ring to
                    // ring, as the painter's did once it was inset from the
                    // border it drew over.
                    rows.push(rule());
                    // One row across, five rows down — `footer_height` was 2
                    // and 7, and the extra cell of indent is the narrow
                    // footer's `modal_area.x + 2`.
                    rows.push(
                        row()
                            .h(Sizing::Cells(match wide {
                                false => 5,
                                true => 1,
                            }))
                            .children([
                                row().w(Sizing::Cells(!wide as u16)),
                                match wide {
                                    false => footer_column(f).flex(1),
                                    true => footer_row(f).flex(1),
                                },
                            ]),
                    );
                }
                // The box: `Block::default().borders(ALL).border_type(Rounded)
                // .border_style(popup_border_fg).style(bg(popup_bg))`, with
                // its title stacked on the top edge as every described box
                // carries one (`modal::title_strip`).
                let ring = pair("ui.popup_border_fg", "ui.popup_bg");
                let boxed = stack().children([
                    col()
                        .theme(ring.clone())
                        .border_style(BorderStyle::Rounded)
                        // **The rows fill the box, and now they say so.** The
                        // band between the search row and the footer is a flex
                        // child, and flex divides what is *left* — so a column
                        // that only asked for its natural height gave it
                        // nothing to divide (rule L15) and the dialog collapsed
                        // to its header. It fills its parent, which is the box
                        // whose height `fit` chose.
                        .child(col().h(Sizing::Flex(1)).children(rows)),
                    super::modal::title_strip(
                        c.title.clone(),
                        attrs("ui.popup_border_fg", "ui.popup_bg", &["bold"]),
                    ),
                ]);
                // **The box is the dialog's focus scope, and its rest.** The
                // layer names it (`scope_at`), so the ring is what is inside
                // it — the category list, the cards, the footer's buttons —
                // and nothing outside. Off the ring, so Tab never stops on
                // it; and marked itself when the fact names no node inside
                // it (the body has the keyboard over a page with no cards),
                // so that focus rests here rather than on whichever stop is
                // first — the same rule `panel::interior` applies when a
                // panel's focus key is empty. Its keys reach the seam.
                let n = fresh_ui::focusable(absorb(boxed))
                    .w(Sizing::Cells(w))
                    .h(Sizing::Cells(h))
                    .key(key())
                    .skip_traversal();
                match marks_inside(c) {
                    true => n,
                    false => n.autofocus(),
                }
            }
        }
    });
    match has_chrome {
        // **The dialog is exclusive, and the box is its focus scope.** The
        // keyboard is confined to the box (`scope_at`): the ring is what is
        // inside it, and a key nothing inside answers reaches the seam
        // (`keys`). The pointer is the layer's too — nothing behind it is
        // interactive while it is up, which is what the modal slot's
        // full-frame surface used to say from underneath — and the dim over
        // everything behind it is the scrim `apply_dimming` painted by hand.
        true => l
            .modality(Modality::Exclusive)
            .scrim(Some(Scrim::Dim))
            .scope_at(key())
            .child(keys(body)),
        false => l.pointer_mode(PointerMode::Ignore).child(body),
    }
}

/// Whether the chrome marks any stop inside the box — see [`layer`].
fn marks_inside(c: &Chrome) -> bool {
    matches!(c.search, Search::Active { .. })
        || c.categories.as_ref().is_some_and(|x| x.focused)
        || c.strip.as_ref().is_some_and(|x| x.focused)
        || c.items
            .as_ref()
            .is_some_and(|it| it.cards.iter().any(|k| k.selected))
        || c.footer.as_ref().is_some_and(|f| f.focused.is_some())
}

/// Where the dialog's keyboard is: the one fact `SettingsState` keeps as
/// `focus_panel`, `selected_item` and `footer_button_index`, said as the node
/// that holds it.
///
/// The description marks the node the fact names (`autofocus`), so the tree's
/// focus follows the host's decisions — Up/Down on the cards, Left/Right on
/// the footer, a click — and the tree's own moves (Tab, a press) come back as
/// [`UiFact::SettingsFocus`] naming the node they landed on, which
/// `SettingsState::focus_on` writes. One fact, one writer, the tree its
/// projection: the same shape a plugin panel's `focus_key` has.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Focus {
    /// The category tree, or the narrow layout's strip.
    Categories,
    /// A card of the page, by item index.
    Card(usize),
    /// A footer button.
    Button(Button),
}

/// Report a landing on `f`, for a node the ring can stop on.
fn lands(n: Node<UiMsg>, f: Focus) -> Node<UiMsg> {
    n.on_focus_change(move |e: &Event| match e.kind == GestureKind::FocusGained {
        // Only the gain names a holder; the loss is paired with one.
        false => None,
        true => Some(UiMsg::Ui(UiFact::SettingsFocus(f))),
    })
}

/// The dialog's keyboard seam: the node every key the dialog's own controls
/// declined ends at, and the one that hands it to the dispatcher.
///
/// The same shape as [`super::modal::keys`], and for the same reason —
/// listeners run from the focused element outward, so a control that answers
/// its own key stops it before this sees it. It is outside the box that is
/// the layer's scope and off the ring, so it never holds focus itself: when
/// nothing inside the box is marked, focus rests on the box.
///
/// **Tab is the ring's.** Declined here, `fresh-ui` resolves it to the next
/// stop in the scope — the category list, each card, the footer's buttons, in
/// reading order — and the landing comes back as [`UiFact::SettingsFocus`].
/// A card whose control is live (editing) claims its own keys before they get
/// here, Tab included, because the edit is the host's to commit.
fn keys(content: Node<UiMsg>) -> Node<UiMsg> {
    fresh_ui::focusable(content)
        .skip_traversal()
        .on_key(|e: &Event| {
            if matches!(
                e.key?.code,
                fresh_ui::KeyCode::Tab | fresh_ui::KeyCode::BackTab
            ) {
                return None;
            }
            e.stop();
            Some(UiMsg::Ui(UiFact::ModalKey(super::modal::KeySlot::Settings)))
        })
}

/// A press on the box that nothing inside it answered stops at the box.
///
/// The parts the tree owns stop their own presses before it gets here; what
/// reaches this is the ring, the header's slack, the blank rows under a
/// short page. It used to be sent to the modal slot for `handle_settings_mouse`
/// to swallow, which is the same statement made one layer lower.
///
/// **The wheel is never this node's.** Scroll chaining runs only for a notch
/// nothing claimed, so a catch-all that stops the wheel stops it for every
/// viewport underneath — and all three of the dialog's scrolling regions are
/// viewports: the category tree, the cards, and the search results. A notch
/// none of them wants is contained by the layer, as every floating surface's
/// is.
fn absorb(n: Node<UiMsg>) -> Node<UiMsg> {
    gesture(n).on(
        GestureKind::Press,
        Rc::new(|e: &Event| {
            e.stop();
            None
        }),
    )
}

/// The painter's message where the box would be, when the area is under
/// `MIN_AREA`.
pub fn too_small() -> String {
    fresh_i18n::t!("settings.terminal_too_small").to_string()
}

pub fn too_small_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_too_small".into())
}

/// The column between the category tree and the page, in the wide layout.
///
/// `Layout::horizontal([Length(24), Length(1), Min(40)])`'s middle column,
/// which `render_settings` filled with `│` from the body band's top row to
/// its bottom one. The band is the tree's, so the column is as tall as it.
fn divider() -> Node<UiMsg> {
    let ink = pair("ui.split_separator_fg", "ui.popup_bg");
    layout_reader(move |info: LayoutInfo| {
        let h = info.constraints.max_h as usize;
        col().children(
            (0..h)
                .map(|_| text("│").theme(ink.clone()))
                .collect::<Vec<_>>(),
        )
    })
    .w(Sizing::Cells(1))
}

/// The width the painter's `Constraint::Length(24)` gave the tree.
pub const CATEGORY_COLS: u16 = 24;

pub fn categories_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_categories".into())
}

/// The settings panel's rectangle — the body band right of the divider.
///
/// The painter split the content area into `[Length(24), Length(1), Min(40)]`
/// and kept `chunks[2]`; the tree lays the same three out, so this is the
/// answer rather than a second split of the same row.
pub fn panel_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_panel".into())
}

/// The category tree as a `widgets::List` in the window it scrolls in.
///
/// **It is on the focus ring now.** The `focusable(false)` that used to be
/// here said the keyboard was somewhere else — and it was, in the strongest
/// sense: the settings box was not the focus scope at all, because the
/// topmost keyboard-owning layer was the full-frame modal slot and
/// `focus_scope` retains only what is inside *that*. A focusable here could
/// not be reached, so declining the ring cost nothing and said nothing. The
/// box claims the keyboard itself now (see [`layer`]), and what the ring buys
/// is the click: a press on a row asks for focus, so the pointer and the
/// keyboard agree on which control is live.
///
/// **What it does not buy is the arrows.** The list's own `Intent::Up` and
/// `Intent::Down` move its selection and call `on_select`, and `on_select`
/// here is the *click's* meaning — pick this category, auto-expand it, put
/// the body back at the top. A keyboard step is `tree_step` over the display
/// rows, categories and sections alike, and stops on rows `on_select` would
/// treat as a jump. So the arrows are claimed by [`categories_keys`] before
/// they are ever resolved to an intent — raw key listeners run first, which
/// is the mechanism that lets a host override a widget's own keyboard without
/// forking the widget.
///
/// **The rows answer their own presses and the list owns its window**, which
/// is the whole of what the painter recorded here: `layout.categories`,
/// `layout.sections`, `layout.disclosures`, `categories_scrollbar_area` and
/// `categories_panel_area` were five families of rectangle so a chain of
/// `point_in_rect` could turn a cell back into a row — and, for the
/// disclosure, back into a *column of* a row. A row knows its own index and a
/// chevron is a node beside the label.
///
/// The cursor is revealed by the list rather than by
/// `categories_scroll.ensure_visible`: the window is the element's, so the
/// wheel moves it without moving the selection and a keyboard move brings the
/// selection back into view. That is the behaviour the two of them had
/// between them, said once.
pub fn categories(c: &Categories) -> Node<UiMsg> {
    let rows = Rc::new(c.rows.clone());
    let focused = c.focused;
    let n = rows.len();
    // Stateful rows: a highlighted or hovered row paints every one of its
    // cells in the band's ink, the icon and dirty dot included — a stamped
    // row theme only shows through the cells that name no ink of their own.
    let list = fresh_ui::List::windowed_stateful(
        n,
        // By page and section, never by position: expanding a category
        // inserts its sections, and the rows below must move, not be
        // rewritten.
        {
            let rows = rows.clone();
            move |i| rows[i].key()
        },
        {
            let rows = rows.clone();
            let selected = c.selected;
            move |i, st| cat_row(&rows[i], selected == Some(i), focused, st)
        },
    )
    .scrollbar()
    .row_theme(move |_, st| tree_band(st, focused).unwrap_or_else(ink))
    .on_select({
        let rows = rows.clone();
        move |i| match &rows[i] {
            CatRow::Category { idx, .. } => UiMsg::Ui(UiFact::SettingsCategory(*idx)),
            CatRow::Section { cat, section, .. } => {
                UiMsg::Ui(UiFact::SettingsCategorySection(*cat, *section))
            }
        }
    });
    let list = match (n, c.selected) {
        (0, _) | (_, None) => list,
        (_, Some(i)) => list.selected(i.min(n - 1)),
    };
    // The list's own ring stop is declined: the tree is one stop, and its
    // cursor is the host's (`SettingsState::tree_key`), not the list's.
    let list = list.focusable(false).pager(c.pager.clone());
    categories_keys(fresh_ui::ComponentExt::node(list), c.focused)
}

/// The category tree's stop on the ring — the wide layout's list or the
/// narrow layout's strip — with its keys.
///
/// Marked while the fact says the tree has the keyboard, so focus entering
/// the dialog, or coming back to it, lands here. The eight keys are the
/// tree's whenever it holds focus: they arrive as what they mean
/// (`UiFact::SettingsTree`), resolved by the node rather than by a
/// dispatcher working out whose panel it was.
fn categories_keys(n: Node<UiMsg>, focused: bool) -> Node<UiMsg> {
    let (w, h) = (n.w, n.h);
    let n = fresh_ui::focusable(n)
        .w(w)
        .h(h)
        .key(categories_key())
        .on_key(|e: &Event| {
            let k = e.key?;
            // Modifiers deliberately unread: `handle_categories_input` matches
            // on `event.code` alone, so Shift+Down is a step there and has to
            // stay one here.
            let t = match k.code {
                fresh_ui::KeyCode::Up => TreeKey::Prev,
                fresh_ui::KeyCode::Down => TreeKey::Next,
                fresh_ui::KeyCode::PageUp => TreeKey::PageUp,
                fresh_ui::KeyCode::PageDown => TreeKey::PageDown,
                fresh_ui::KeyCode::Home => TreeKey::First,
                fresh_ui::KeyCode::End => TreeKey::Last,
                fresh_ui::KeyCode::Right => TreeKey::Expand,
                fresh_ui::KeyCode::Left => TreeKey::Collapse,
                _ => return None,
            };
            e.stop();
            Some(UiMsg::Ui(UiFact::SettingsTree(t)))
        });
    let n = match focused {
        true => n.autofocus(),
        false => n,
    };
    lands(n, Focus::Categories)
}

/// A key the category tree answers for itself.
///
/// One fact rather than eight, because the eight arms it replaces are eight
/// arms of one `match` on one panel's `KeyEvent` and they share a receiver:
/// [`crate::view::settings::state::SettingsState::tree_key`] is the single
/// implementation, and `handle_categories_input` calls it too.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TreeKey {
    Prev,
    Next,
    PageUp,
    PageDown,
    First,
    Last,
    /// `Right` — opens an expandable category. It does *not* move focus into
    /// the body; that is Tab's, and the painter's handler said so in a
    /// comment before this did.
    Expand,
    /// `Left` — closes an expanded one, and pulls the cursor back onto the
    /// category row so the next `Down` walks to the next category rather than
    /// into sections that are no longer drawn.
    Collapse,
}

pub fn clear_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_clear_category".into())
}

/// One entry dialog's field window, re-exported so the host reads both
/// windows through one module.
pub fn entry_items_key(level: usize) -> fresh_ui::Key {
    super::entry::items_key(level)
}

/// The band the settings themselves are painted into.
///
/// The painter derived it by counting the header rows it had just drawn
/// (`header_height = y - header_start_y`, then
/// `available_height = area.height - header_height`). The header is a
/// description now, so the band under it is layout's answer and this is the
/// key to read it back by.
pub fn items_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_items".into())
}

pub fn results_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_results".into())
}

/// Three rows a result: its name, its breadcrumb and its category. The list
/// is the one place that says so — the count row reads its window back rather
/// than dividing a band by it.
pub const RESULT_ROWS: u16 = 3;

/// The search's results: a card list, three rows to a card.
///
/// **A `List` is the window, the bar, the wheel and the drag at once.** The
/// painter windowed the results by hand (`skip(scroll_offset)`, break at
/// `height - 3`), drew its own scrollbar beside them, and filed a rectangle
/// per *visible* card — which is why the hit had to carry the absolute index
/// separately (#2860: the position in the filed list is a viewport slot, and
/// once scrolled it is not the result's index).
pub fn results(r: &Results) -> Node<UiMsg> {
    let rows: std::rc::Rc<Vec<ResultRow>> = std::rc::Rc::new(r.rows.clone());
    let n = rows.len();
    // **The marker is the model's, not the row state's.** `row_theme` says
    // what a selected row *looks* like, and a card list's selection reads as a
    // band; the painter also wrote a `▸ ` in front of the name, which is the
    // only thing that survives a theme whose selection colour is close to its
    // ground. The selection is controlled here, so the builder can be told.
    let sel = r.selected;
    let list = fresh_ui::List::windowed(
        n,
        // By what the result is, never by its rank: the results re-rank
        // under every keystroke of the query.
        {
            let rows = rows.clone();
            move |i| fresh_ui::Key::Str(format!("settings_result:{}", rows[i].id).into())
        },
        move |i| result_card(&rows[i], i == sel),
    )
    .row_rows(RESULT_ROWS)
    // **Not focusable, and the reason still holds.** While a search is
    // running the keyboard is the query field's — every key goes to
    // `handle_search_input` — and this list is *controlled*: its selection is
    // `selected_search_result`, moved by `search_prev`/`search_next`, not by
    // the list's own `Intent::Up`. Its cursor keys are answered by the search
    // row's seam ([`search_keys`]), which is where focus is.
    .focusable(false)
    .scrollbar()
    .scrollbar_theme(pair("ui.split_separator_fg", "ui.popup_bg"))
    .row_theme(|_, st| match st {
        fresh_ui::widgets::RowState::Selected | fresh_ui::widgets::RowState::SelectedBlur => {
            pair("ui.settings_selected_fg", "ui.settings_selected_bg")
        }
        fresh_ui::widgets::RowState::Hover => pair("ui.menu_hover_fg", "ui.menu_hover_bg"),
        _ => pair("ui.popup_text_fg", "ui.popup_bg"),
    })
    .on_select(|i| UiMsg::Ui(UiFact::SettingsSearchResult(i)))
    .on_activate(|i| UiMsg::Ui(UiFact::SettingsSearchResult(i)));
    let list = match n {
        0 => list,
        _ => list.selected(r.selected.min(n - 1)),
    };
    fresh_ui::ComponentExt::node(list).key(results_key())
}

/// One result's three rows. The `▸` marks the cursor; the row's own theme
/// says whether it is the selected one, so the marker is the only thing here
/// that has to know.
fn result_card(r: &ResultRow, selected: bool) -> Node<UiMsg> {
    let dim = pair("editor.line_number_fg", "ui.popup_bg");
    let marker = match selected {
        true => "\u{25b8} ",
        false => "  ",
    };
    let mut name: Vec<Node<UiMsg>> = vec![match selected {
        true => text(marker).theme(attrs(
            "ui.settings_selected_fg",
            "ui.settings_selected_bg",
            &["bold"],
        )),
        false => text(marker),
    }];
    name.extend(
        r.name
            .iter()
            .map(|s| text(s.text.clone()).theme(s.theme.clone())),
    );
    col().children([
        row().h(Sizing::Cells(1)).children(name),
        line(
            format!("  {}", r.breadcrumb),
            attrs("editor.line_number_fg", "ui.popup_bg", &["italic"]),
        ),
        match &r.desc {
            Some(d) => line(format!("  {d}"), dim).elide(fresh_ui::Elide::Tail),
            None => row().h(Sizing::Cells(1)),
        },
    ])
}

/// The narrow layout's category band: the names, the key hint, a blank row
/// and the rule under them — the painter's three-row strip plus its
/// separator.
///
/// **Each name answers its own press.** The painter tracked a rectangle per
/// category as it laid the row out and called the result "approximate" in its
/// own comment, which it was: it advanced by `name.len()`, so a category with
/// a non-ASCII name put every rectangle after it out by the difference
/// between its bytes and its columns.
fn strip_band(s: &Strip) -> Node<UiMsg> {
    let mut kids: Vec<Node<UiMsg>> = Vec::with_capacity(s.cats.len() * 2);
    for (n, c) in s.cats.iter().enumerate() {
        if n > 0 {
            kids.push(text(" │ ").theme(pair("ui.split_separator_fg", "ui.popup_bg")));
        }
        let label = match (c.selected, s.focused) {
            (true, true) => attrs("ui.menu_highlight_fg", "ui.menu_highlight_bg", &["bold"]),
            (true, false) => attrs("ui.menu_highlight_fg", "ui.popup_bg", &["bold"]),
            (false, _) => pair("ui.popup_text_fg", "ui.popup_bg"),
        };
        // The dot takes the highlight's colour whatever the name is doing.
        let dot = match c.dirty {
            true => pair("ui.menu_highlight_fg", "ui.popup_bg"),
            false => label.clone(),
        };
        let idx = c.idx;
        kids.push(
            gesture(
                row().children([
                    text(match c.dirty {
                        true => "● ",
                        false => "  ",
                    })
                    .theme(dot),
                    text(c.label.clone()).theme(label),
                ]),
            )
            .on(
                GestureKind::Press,
                Rc::new(move |e: &Event| {
                    if e.button != MouseButton::Left {
                        return None;
                    }
                    e.stop();
                    Some(UiMsg::Ui(UiFact::SettingsStripCategory(idx)))
                }),
            ),
        );
    }
    let band = col().children([
        row().h(Sizing::Cells(1)).children(kids),
        line(s.hint.clone(), pair("editor.line_number_fg", "ui.popup_bg")),
        row().h(Sizing::Cells(1)),
        rule(),
    ]);
    categories_keys(band, s.focused)
}

/// The settings panel's header, and the band under it the painter still owns.
///
/// **The `[Clear …]` button answers its own press.** It was
/// `layout.clear_category_button` — a rectangle filed as the painter drew it,
/// for `hit_test` to compare a cell against.
fn page_header(p: &Page) -> Node<UiMsg> {
    let mut rows: Vec<Node<UiMsg>> = vec![line(
        p.title.clone(),
        attrs("editor.fg", "ui.popup_bg", &["bold"]),
    )];
    if let Some(label) = &p.clear {
        let theme = match p.clear_hovered {
            true => pair("ui.menu_hover_fg", "ui.menu_hover_bg"),
            false => pair("editor.line_number_fg", "ui.popup_bg"),
        };
        rows.push(
            row().h(Sizing::Cells(1)).children([
                gesture(text(label.clone()).theme(theme))
                    .key(clear_key())
                    .on(
                        GestureKind::Press,
                        Rc::new(|e: &Event| {
                            if e.button != MouseButton::Left {
                                return None;
                            }
                            e.stop();
                            Some(UiMsg::Ui(UiFact::SettingsClearCategory))
                        }),
                    ),
                row().flex(1),
            ]),
        );
    }
    // The painter's blank row between the header and the first card.
    rows.push(row().h(Sizing::Cells(1)));
    col().children(rows)
}

/// One card's band, so the host can ask where it is — which is how the window
/// is moved to it (`Anchor::reveal_key`) and how "which card is at the top of
/// the window" is answered without a second measurement of every height.
pub fn card_key(i: usize) -> fresh_ui::Key {
    fresh_ui::Key::Pair("settings_card".into(), i as u64)
}

/// The card a [`card_key`] names.
pub fn card_index(key: &fresh_ui::Key) -> Option<usize> {
    match key {
        fresh_ui::Key::Pair(name, i) if &**name == "settings_card" => usize::try_from(*i).ok(),
        _ => None,
    }
}

/// The page's cards, in the window that scrolls them.
///
/// **This is what `ItemBox` was.** The painter planned each item as five row
/// counts and five `_y()` accessors — section header, top border, control,
/// description, bottom border — computed by `SettingItem::layout_box`,
/// re-derived by `ScrollablePanel` to find the content's height, and clipped
/// band by band against a `BandViewport` while it drew. All three were the
/// same arithmetic in three places, which is the second layout tree goal 5
/// forbids. A `col` of cards in a `viewport` is one: the column measures each
/// card once, and the window is the thing that scrolls rather than an offset
/// every band subtracts for itself.
pub fn items(it: &Items) -> Node<UiMsg> {
    let body = col().children(it.cards.iter().map(card).collect::<Vec<_>>());
    let v = viewport(body)
        .key(items_key())
        .scrollbar()
        .scrollbar_theme(pair("ui.split_separator_fg", "ui.popup_bg"));
    let v = match &it.anchor {
        Some(a) => v.anchor_to(a.clone()),
        None => v,
    };
    // **The body is entered at its cursor.** The cards are a list with a
    // selection the arrows move, so Tab from the tree or Shift+Tab from the
    // footer lands on the selected card, not on whichever card is first in
    // its direction — and steps card to card once inside.
    fresh_ui::focusable(v)
        .skip_traversal()
        .enters_at(card_key(it.entry))
}

/// One setting: its section heading when it starts one, and its card.
fn card(c: &Card) -> Node<UiMsg> {
    let mut rows: Vec<Node<UiMsg>> = Vec::new();
    if let Some(name) = &c.section {
        // The blank row goes *above* the heading, so the title reads as
        // "belongs to what is below" rather than to the card it follows. That
        // is what the painter's two-row `section_header_rows` band was.
        rows.push(row().h(Sizing::Cells(1)));
        rows.push(line(
            name.clone(),
            attrs("editor.fg", "ui.popup_bg", &["bold"]),
        ));
    }
    rows.push(card_box(c));
    let idx = c.index;
    let mut g = gesture(col().children(rows)).on(
        GestureKind::Press,
        Rc::new(move |e: &Event| {
            if e.button != MouseButton::Left {
                return None;
            }
            e.stop();
            Some(UiMsg::Ui(UiFact::SettingsItem(idx)))
        }),
    );
    // Hover is what the card's highlight reads, and the painter learned it by
    // hit-testing the pointer's cell against every item's rectangle on every
    // move. Entering and leaving are the two things that actually happen.
    g = g.on_enter(Rc::new(move |_: &Event| {
        Some(UiMsg::Ui(UiFact::SettingsItemHover(Some(idx))))
    }));
    let g = g.on_leave(Rc::new(move |_: &Event| {
        Some(UiMsg::Ui(UiFact::SettingsItemHover(None)))
    }));
    // **The card is the ring's stop, not the control in it.** The dialog's
    // unit of navigation is the card — `selected_item` is the cursor, Up and
    // Down move it — and the control becomes live (editing) by the host's
    // decision, Enter. So the card is marked when it is the selected one and
    // the body has the keyboard, and the control inside is described off the
    // ring (`Slot::widgets_on_ring`). §3.6 makes the control the stop when
    // the edit-mode model goes.
    //
    // While the control is live its keys are the host's, Tab included: the
    // edit has to be committed before focus can move, and the commit is
    // `dispatch_settings_key`'s.
    let live = c.live;
    let n = fresh_ui::focusable(g)
        .key(card_key(idx))
        .on_key(move |e: &Event| {
            if !live {
                return None;
            }
            e.stop();
            Some(UiMsg::Ui(UiFact::ModalKey(super::modal::KeySlot::Settings)))
        });
    let n = match c.selected {
        true => n.autofocus(),
        false => n,
    };
    lands(n, Focus::Card(idx))
}

/// The bordered box: the three-column indicator gutter down its left, the
/// control, and the wrapped description under it.
fn card_box(c: &Card) -> Node<UiMsg> {
    let band = band_bg(c);
    let mut content: Vec<Node<UiMsg>> = vec![control(c, &band)];
    if let Some(d) = description(c) {
        content.push(d);
    }
    let mut body = col().w(Sizing::Flex(1)).children(content);
    // The `(Inherited)` badge and the `[Inherit]` button sit at the right end
    // of the control's *first* row — over a control that may be many rows
    // tall, so they are a one-row layer over the top of the column rather
    // than a sibling in it. Last in the stack, which is first at a point.
    if let Some(i) = &c.inherit {
        body = stack()
            .w(Sizing::Flex(1))
            .children([body, inherit(c.index, i, &band)]);
    }
    let inner = row().children([gutter(c, &band), body]);
    match c.bordered {
        // Rounded, as `render_setting_item_pure` drew it: "subdued colour for
        // the card chrome — distinct from the panel/popup border around the
        // modal so the cards read as secondary structure, not nested popups".
        // Half of that distinction is the corner set, and the fold's border
        // was plain for everything until `BorderStyle` existed.
        true => col()
            .border_style(fresh_ui::BorderStyle::Rounded)
            .theme(pair("ui.split_separator_fg", "ui.popup_bg"))
            .child(inner),
        false => inner,
    }
}

/// The background the card's first row is painted on: the selection band, the
/// hover band, or the dialog's own ground.
///
/// **The band is the control's, not a wash under it.** The painter drew an
/// empty highlighted row and then painted the control's cells over it, and
/// the cells whose background was *unset* let the band through. Every run of
/// a description carries both halves, so the band has to be the background the
/// control's own rows are built from — which is what [`super::widgets::Ctx`]'s
/// surface is for.
fn band_bg(c: &Card) -> String {
    match (c.selected, c.hovered) {
        (true, _) => "ui.settings_selected_bg".to_string(),
        (_, true) => "ui.menu_hover_bg".to_string(),
        _ => "ui.popup_bg".to_string(),
    }
}

/// The `>` cursor and the `●` pending-change dot, in the three columns the
/// painter reserved for them.
fn gutter(c: &Card, band: &str) -> Node<UiMsg> {
    let mark = match c.selected {
        true => ">",
        false => " ",
    };
    let dot = match c.dirty {
        true => "●",
        false => " ",
    };
    // One row tall, and no filler under it: the card's height comes from the
    // control beside it, and a flexible filler inside a `viewport` — whose
    // children are measured against an unbounded main axis — asks for every
    // row there could ever be.
    col()
        .w(Sizing::Cells(3))
        .child(row().h(Sizing::Cells(1)).children([
            text(mark).theme(attrs("ui.settings_selected_fg", band, &["bold"])),
            text(dot).theme(pair("ui.settings_selected_fg", band)),
            text(" ").theme(pair("ui.popup_text_fg", band)),
        ]))
}

/// The control itself — the same `WidgetSpec` the widget mapping produced,
/// described by the same adapter a plugin's panel goes through.
fn control(c: &Card, band: &str) -> Node<UiMsg> {
    let mut spec = c.spec.clone();
    // The key hint under a dual list's columns is the page's word — what
    // the control can do from here depends on whether it is selected or
    // live, which the card knows and the widget mapping does not.
    if let fresh_core::api::WidgetSpec::DualList { hint, .. } = &mut spec {
        *hint = crate::view::settings::widget_map::dual_list_hint(c.live, c.selected);
    }
    let focus_key = c.focus_key.clone();
    let states = c.states.clone();
    let hovered_popup_row = c.hovered_popup_row.clone();
    use crate::app::shell_host::shell_theme::Ink;
    let banded = Ink::keys("ui.popup_text_fg", band.to_string());
    let ground = Ink::keys("ui.popup_text_fg", "ui.popup_bg".to_string());
    layout_reader(move |info: LayoutInfo| {
        let w = info.constraints.max_w.max(1);
        let cx = |surface: &Ink| super::widgets::Ctx {
            slot: super::widgets::Slot::Settings,
            states: &states,
            h_pan: super::widgets::no_pan(),
            projections: super::widgets::no_projections(),
            focus_key: focus_key.clone(),
            keyboard: true,
            hovered_key: None,
            marker_gutter: false,
            label_align: Default::default(),
            hovered_item_key: String::new(),
            hovered_popup_row: hovered_popup_row.clone(),
            reveal: fresh_ui::behavior::anchor::Anchor::new(),
            avail_height: None,
            fill: false,
            hugs: false,
            scrollbar_reveal: None,
            surface: surface.clone(),
            // As in `entry.rs`: a settings control is never a markdown
            // document. See `Ctx::markdown`.
            markdown: None,
        };
        // **The band is a row, not a run.** `Ctx::surface` gives the
        // control's own glyphs their ground, which stops where the text does;
        // the painter filled the whole row first and drew over it. A themed
        // node emits its own `Draw::Fill`, so a full-width wrapper around the
        // banded row is that fill, said by the row that owns it.
        //
        // Only ever wrapped around something one row tall — the wrapper pins
        // that height, and a `DualList` given it came out as a single row with
        // its two columns clipped away.
        let strip = |n: Node<UiMsg>| {
            row()
                .w(Sizing::Flex(1))
                .h(Sizing::Cells(1))
                .theme(banded.to_string())
                .children([n, row().flex(1)])
        };
        use fresh_core::api::WidgetSpec as W;
        match &spec {
            // **The band is the label row's ground, not the whole card's.**
            // The painter said so outright — "limited to the label row so
            // chip / description text below stays on popup_bg and remains
            // legible regardless of how saturated the theme's highlight bg
            // is" — and a composite control is where it shows: a selected
            // Detectors card came out as one solid block of the selection
            // colour, and the *row* highlight inside its list, which is the
            // only thing that says which entry the arrows are on, was the
            // same colour as the block it sat in and so was invisible.
            //
            // Split here rather than in the widget adapter: the band belongs
            // to the settings card, and a `Col`'s first child is its label by
            // the same construction that builds it (`widget_map`'s composite
            // arms all open with `raw_row("{label}:")`). Every other surface
            // that renders a `WidgetSpec` keeps one ground for the whole of
            // it, which is what `Ctx::surface` means everywhere else.
            W::Col { children, .. } if children.len() > 1 => col().children(
                children
                    .iter()
                    .enumerate()
                    .map(|(i, ch)| match i {
                        0 => strip(super::widgets::node(ch, w, &cx(&banded))),
                        _ => super::widgets::node(ch, w, &cx(&ground)),
                    })
                    .collect::<Vec<_>>(),
            ),
            // **A `DualList` is split the same way.** Its label is the row
            // the band belongs on; its columns, header and key hint are many
            // rows that stay on the dialog's ground. Banding the whole of it
            // painted one block of the selection colour that stopped at the
            // columns' width rather than the card's, hid the cursor row's
            // highlight inside it (same colour) and sank the dim header and
            // hint below legibility. The label is lifted out into a full-width
            // strip and the rest is the same spec with no label. An unlabelled
            // one has no row to band, and still keeps its columns on the
            // ground: its cursor row is painted in the band's own colour.
            W::DualList { label, .. } => {
                let mut columns = spec.clone();
                if let W::DualList { label, .. } = &mut columns {
                    label.clear();
                }
                let body = super::widgets::node(&columns, w, &cx(&ground));
                match label.is_empty() {
                    true => body,
                    false => {
                        col().children([strip(text(label.clone()).theme(banded.to_string())), body])
                    }
                }
            }
            // A scalar control *is* its label row, so the band is the whole
            // of it.
            W::Toggle { .. } | W::Number { .. } | W::Dropdown { .. } => {
                strip(super::widgets::node(&spec, w, &cx(&banded)))
            }
            W::Text { rows, .. } if *rows <= 1 => {
                strip(super::widgets::node(&spec, w, &cx(&banded)))
            }
            _ => super::widgets::node(&spec, w, &cx(&banded)),
        }
    })
}

/// The wrapped description, with the layer the value came from after it.
///
/// The painter wrapped the text itself and then pushed ` (user)` onto the last
/// line it had produced — so on a narrow card the label ran off the end. Here
/// it is part of the text and wraps with it.
fn description(c: &Card) -> Option<Node<UiMsg>> {
    // **Reflowed, not re-broken.** A schema description is written with
    // newlines for the sake of the JSON file it lives in, not as layout, and
    // the painter's `wrap_text` split on whitespace — which threw them away.
    // Keeping them costs a row per paragraph in a card whose height is the
    // reason the page scrolls at all.
    let mut body = c
        .description
        .as_deref()
        .map(|d| d.split_whitespace().collect::<Vec<_>>().join(" "))
        .unwrap_or_default();
    if let Some(l) = &c.layer {
        match body.is_empty() {
            true => body = format!("({l})"),
            false => body.push_str(&format!(" ({l})")),
        }
    }
    if body.is_empty() {
        return None;
    }
    Some(
        row().children([
            text(body)
                .theme(pair("editor.line_number_fg", "ui.popup_bg"))
                .wrap()
                .w(Sizing::Flex(1)),
            // The painter's `description_right_padding_cols`, so wrapped text does
            // not butt against the card's right border.
            row().w(Sizing::Cells(2)),
        ]),
    )
}

/// `(Inherited)` or `[Inherit]`, flush right on the control's first row.
fn inherit(idx: usize, i: &Inherit, band: &str) -> Node<UiMsg> {
    let node = match i {
        Inherit::Badge(label) => {
            text(label.clone()).theme(attrs("editor.line_number_fg", band, &["italic"]))
        }
        Inherit::Button { label, hovered } => {
            let theme = match hovered {
                true => pair("ui.menu_hover_fg", "ui.menu_hover_bg"),
                false => pair("editor.line_number_fg", band),
            };
            gesture(text(label.clone()).theme(theme))
                .on(
                    GestureKind::Press,
                    Rc::new(move |e: &Event| {
                        if e.button != MouseButton::Left {
                            return None;
                        }
                        e.stop();
                        Some(UiMsg::Ui(UiFact::SettingsInherit(idx)))
                    }),
                )
                .on_enter(Rc::new(move |_: &Event| {
                    Some(UiMsg::Ui(UiFact::SettingsInheritHover(idx)))
                }))
        }
    };
    row().h(Sizing::Cells(1)).children([
        row().w(Sizing::Flex(1)).pointer_mode(PointerMode::Ignore),
        node,
        // The painter's trailing column, so the affordance is not flush
        // against the border — and it carries the band's own background,
        // because it lies *over* the control. Left transparent it showed one
        // column of whatever the control had painted there, which on a narrow
        // card is the middle of a value: "Default Language  (Inherited))".
        text(" ")
            .theme(pair("editor.line_number_fg", band))
            .pointer_mode(PointerMode::Ignore),
    ])
}

/// The ink a selected tree row is banded in (muted when the tree does not
/// have the keyboard), or `None` for any other row. The tree shows one band
/// at a time: a hovered row is marked on its label instead (see `cat_row`).
fn tree_band(st: fresh_ui::widgets::RowState, focused: bool) -> Option<String> {
    use fresh_ui::widgets::RowState;
    match (st, focused) {
        (RowState::Selected | RowState::SelectedBlur, true) => {
            Some(pair("ui.menu_highlight_fg", "ui.menu_highlight_bg"))
        }
        (RowState::Selected | RowState::SelectedBlur, false) => {
            Some(pair("ui.menu_fg", "editor.selection_bg"))
        }
        (RowState::Hover | RowState::Normal | RowState::Pinned, _) => None,
    }
}

/// One row: the cursor's `>`, the indent, the chevron, the dirty dot, the
/// icon and the label — the painter's own span order. A selected row's band
/// covers every cell in place of its own ink; a hovered row's label is bold,
/// on the plain ground.
fn cat_row(
    r: &CatRow,
    selected: bool,
    focused: bool,
    st: fresh_ui::widgets::RowState,
) -> Node<UiMsg> {
    let band = tree_band(st, focused);
    let label_ink = (st == fresh_ui::widgets::RowState::Hover)
        .then(|| attrs("ui.popup_text_fg", "ui.popup_bg", &["bold"]));
    let paint = |n: Node<UiMsg>, own: Option<String>| match (&band, own) {
        (Some(b), _) => n.theme(b.clone()),
        (None, Some(t)) => n.theme(t),
        (None, None) => n,
    };
    // The row's own theme comes from `row_theme`; a run that differs from it
    // says so, and only two do.
    let marker = match selected && focused {
        true => ">",
        false => " ",
    };
    match r {
        // The whole row is one target — the list's click, which selects the
        // category or, on the one already selected, opens or shuts it. The
        // chevron is only a picture of that state.
        CatRow::Category {
            chevron,
            dirty,
            icon,
            label,
            nested,
            ..
        } => {
            let mut kids: Vec<Node<UiMsg>> = vec![paint(text(marker), None)];
            kids.push(paint(
                match nested {
                    // Indented past the parent's chevron, dot and icon, so the
                    // label lines up with the parent's section rows.
                    true => text("    "),
                    false => text(chevron),
                },
                None,
            ));
            kids.push(match dirty {
                true => paint(text("●"), Some(pair("ui.menu_highlight_fg", "ui.popup_bg"))),
                false => paint(text(" "), None),
            });
            kids.push(match nested {
                true => paint(text(" "), None),
                false => paint(text(icon), Some(pair("ui.popup_border_fg", "ui.popup_bg"))),
            });
            // A name longer than the tree is wide is clipped: `Sizing::Flex`
            // gives the label the rest of the row and the fold clips it.
            kids.push(paint(text(label.clone()), label_ink.clone()).flex(1));
            row().h(Sizing::Cells(1)).children(kids)
        }
        // Indented two columns past the category labels (which start after
        // the chevron, the dirty dot and the two-column icon), so a section
        // reads as the category's child without spending the tree's narrow
        // width on blank columns.
        CatRow::Section { label, .. } => row().h(Sizing::Cells(1)).children([
            paint(text(marker), None),
            paint(text("      "), None),
            paint(text(label.clone()), label_ink.clone()).flex(1),
        ]),
    }
}

fn search_row(s: &Search) -> Node<UiMsg> {
    let mut kids: Vec<Node<UiMsg>> = Vec::new();
    match s {
        Search::Hint(v) => kids.extend(
            v.iter()
                .map(|s| text(s.text.clone()).theme(s.theme.clone())),
        ),
        Search::Active { field, suffix } => {
            // Through the same adapter a plugin's field goes through. The
            // width it is given is the row's, which is what
            // `render_spec_no_autofocus(.., area.width)` was handed.
            kids.push(layout_reader({
                let field = field.clone();
                move |info: LayoutInfo| {
                    super::widgets::node(
                        &field,
                        info.constraints.max_w,
                        &super::widgets::Ctx::plain(super::widgets::Slot::Settings),
                    )
                }
            }));
            kids.extend(
                suffix
                    .iter()
                    .map(|s| text(s.text.clone()).theme(s.theme.clone())),
            );
        }
    }
    let row = row().h(Sizing::Cells(1)).children(kids);
    match s {
        Search::Hint(_) => row.key(search_key()),
        Search::Active { .. } => search_keys(row),
    }
}

/// The query field's keyboard while a search is running.
///
/// **The whole dialog is the query field's then**, which is why this is the
/// stop on the ring and the results list below it is not: `handle_search_input`
/// consumes every key, the results are a *controlled* list whose selection is
/// `selected_search_result`, and Up/Down there move that selection rather
/// than the list's own.
///
/// Only Up and Down are the node's own. Enter, Escape, Left/Right/Home/End,
/// Tab and every printable character edit, commit or leave the query, and
/// that is one text field's behaviour that has not migrated — the field is a
/// `WidgetSpec` rendered through the widget adapter, not a node, so there is
/// nothing here to give them to. They go to `handle_search_input` from here,
/// Tab included: a search is not a form to step out of with Tab, it is left
/// with Escape or Enter.
///
/// Marked whenever it is built, because it is built only while a search is
/// running, and that is the fact that says the keyboard is the query's.
fn search_keys(n: Node<UiMsg>) -> Node<UiMsg> {
    let (w, h) = (n.w, n.h);
    fresh_ui::focusable(n)
        .w(w)
        .h(h)
        .key(search_key())
        .autofocus()
        .on_key(|e: &Event| {
            let k = e.key?;
            e.stop();
            let forward = match k.code {
                fresh_ui::KeyCode::Up => false,
                fresh_ui::KeyCode::Down => true,
                _ => return Some(UiMsg::Ui(UiFact::ModalKey(super::modal::KeySlot::Settings))),
            };
            Some(UiMsg::Ui(UiFact::SettingsSearchStep(forward)))
        })
}

/// One styled run of the modal's chrome.
#[derive(Clone, Debug, PartialEq)]
pub struct Span {
    pub text: String,
    pub theme: String,
}

impl Span {
    pub fn new(text: impl Into<String>, theme: impl Into<String>) -> Self {
        Span {
            text: text.into(),
            theme: theme.into(),
        }
    }
}

/// The modal's top row: a live query field, or the hint that opens one.
#[derive(Clone, Debug)]
pub enum Search {
    Hint(Vec<Span>),
    /// **The query is a `WidgetSpec::Text`**, which is how it was already
    /// painted — "the same `WidgetSpec` path every settings
    /// field now uses, instead of hand-rolled cursor spans". It is a *node*
    /// now, through the same adapter a plugin's field goes through, which is
    /// what "there is no privileged internal surface" means.
    Active {
        field: std::rc::Rc<fresh_core::api::WidgetSpec>,
        /// The result count and scroll arrows, painted after the field at its
        /// rendered width.
        suffix: Vec<Span>,
    },
}

/// The settings modal's chrome: what the tree draws around a body the painter
/// still owns.
#[derive(Clone, Debug)]
pub struct Chrome {
    pub title: String,
    pub search: Search,
    /// The footer's buttons. `None` in the narrow layout, whose footer is
    /// seven rows rather than two and has not crossed.
    pub footer: Option<Footer>,
    /// The category tree down the left of the box. `None` in the narrow
    /// layout, whose categories are a horizontal strip, and while a search is
    /// running, when the painter replaces the whole body with its results.
    pub categories: Option<Categories>,
    /// That strip, in the narrow layout — the other half of the same choice.
    pub strip: Option<Strip>,
    /// The page's own header, above the settings. `None` while a search is
    /// running or the entry-dialog stack is up.
    pub page: Option<Page>,
    /// The search's results, in place of the page. `Some` exactly when the
    /// page is `None` for a running search — the two are the same band.
    pub results: Option<Results>,
    /// The page's settings, as cards.
    ///
    /// `None` under the same two conditions as the header: a search replaces
    /// the body with its results, and the entry-dialog stack is still the
    /// painter's — the tree is folded after every painter, so a described
    /// body would be drawn over the dialog covering it.
    pub items: Option<Items>,
}

/// The settings panel's header: the page's title, the button that clears a
/// nullable category, and the cards under both.
#[derive(Clone, Debug)]
pub struct Page {
    pub title: String,
    /// `[Clear …]`, offered on a nullable category that has values.
    pub clear: Option<String>,
    /// True while the pointer is on that button.
    pub clear_hovered: bool,
}

/// The page's cards and the handle its window is addressed by.
#[derive(Clone)]
pub struct Items {
    pub cards: Vec<Card>,
    /// The card the body is entered at: the dialog's `selected_item`.
    pub entry: usize,
    /// The window's handle, so the host can move it to a card — which is the
    /// whole of what `ScrollablePanel::ensure_focused_visible` did, minus its
    /// copy of every item's height.
    pub anchor: Option<Rc<fresh_ui::behavior::Anchor>>,
}

impl std::fmt::Debug for Items {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Items")
            .field("cards", &self.cards)
            .finish_non_exhaustive()
    }
}

/// One setting, as the card that shows it.
#[derive(Clone, Debug)]
pub struct Card {
    /// The item's position on the page — the number every settings hit
    /// carries, and what `card_key` is built from.
    pub index: usize,
    /// The heading above this card, when it is the first of its section.
    pub section: Option<String>,
    /// The control, exactly as `widget_map` produced it.
    pub spec: fresh_core::api::WidgetSpec,
    /// The widget key the runtime should treat as focused: the control's own
    /// key while it is being edited, empty otherwise. It is what makes a text
    /// field paint its caret.
    pub focus_key: String,
    /// The control is live — editing, typing a number, a dropdown open —
    /// and its keys are the host's until it is left.
    pub live: bool,
    /// The page's widget instance state, by key: what the kinds wrote
    /// (a field's editor, a number's draft, a dropdown's list), read by
    /// the description the control is painted from.
    pub states: std::rc::Rc<std::collections::HashMap<String, crate::widgets::WidgetInstanceState>>,
    /// The open dropdown pop-over's hovered option, as a decimal index, or
    /// empty. The pop-over's rows report their own hover, because a settings
    /// control has no panel behind it for the runtime's probe to walk.
    pub hovered_popup_row: String,
    pub description: Option<String>,
    /// `user`, `project` or `session` — the layer the value came from, shown
    /// after the description. `None` for a schema default.
    pub layer: Option<String>,
    /// The keyboard cursor is on this card and the body has the keyboard.
    pub selected: bool,
    /// The pointer is on it.
    pub hovered: bool,
    /// It has an unsaved change.
    pub dirty: bool,
    pub inherit: Option<Inherit>,
    /// Whether the card draws its box. The flat style drops it.
    pub bordered: bool,
}

/// What a nullable setting offers at the right of its first row.
#[derive(Clone, Debug, PartialEq)]
pub enum Inherit {
    /// `(Inherited)` — a label on a value that is already unset.
    Badge(String),
    /// `[Inherit]` — unsets it.
    Button { label: String, hovered: bool },
}

/// The category tree: the rows, the keyboard cursor, and whether that cursor
/// is the one with the keyboard.
#[derive(Clone, Debug, PartialEq)]
pub struct Categories {
    pub rows: Vec<CatRow>,
    /// The display index the cursor is on. The painter derived it from
    /// `selected_category` and `tree_cursor_section` at every row; it is one
    /// number here, and the row that matches it is the selected one.
    pub selected: Option<usize>,
    /// Whether the categories panel has the keyboard. It decides both the
    /// highlight's colour and whether the `>` is drawn, exactly as it did.
    pub focused: bool,
    /// The dialog's page handle for the tree: the list records the window
    /// its layout gave it, and the tree's PageUp/PageDown ask it for the row
    /// a page away.
    pub pager: Rc<fresh_ui::behavior::Pager>,
}

/// The search's results, which replace the page while a search is running.
#[derive(Clone, Debug, PartialEq)]
pub struct Results {
    pub rows: Vec<ResultRow>,
    pub selected: usize,
}

/// One result: three rows — its name with the query's matches picked out, the
/// breadcrumb that says where it lives, and its description.
#[derive(Clone, Debug, PartialEq)]
pub struct ResultRow {
    /// What the result is (`SearchResult::id`); the row is keyed by it.
    pub id: String,
    /// Already split at the match positions by the search, which is domain
    /// knowledge: what a fuzzy match *is* belongs to the matcher.
    pub name: Vec<Span>,
    pub breadcrumb: String,
    pub desc: Option<String>,
}

/// The narrow layout's categories: one row of names across the top, in place
/// of the column the wide layout puts down its left.
#[derive(Clone, Debug, PartialEq)]
pub struct Strip {
    pub cats: Vec<StripCat>,
    /// Whether the strip has the keyboard, which decides whether the selected
    /// name is banded or merely bright.
    pub focused: bool,
    /// The `←→: Switch category` line under it.
    pub hint: String,
}

#[derive(Clone, Debug, PartialEq)]
pub struct StripCat {
    pub idx: usize,
    pub label: String,
    /// A dot before a category with unsaved changes in it.
    pub dirty: bool,
    pub selected: bool,
}

/// One row of the category tree.
#[derive(Clone, Debug, PartialEq)]
pub enum CatRow {
    Category {
        /// The page's path: what the row is. The row is keyed by it.
        id: String,
        idx: usize,
        /// `▼`, `▶` or a space — the painter's own three states.
        chevron: &'static str,
        /// A dot beside a category with unsaved changes in it.
        dirty: bool,
        icon: &'static str,
        label: String,
        /// A page nested under another category's row (a plugin's page
        /// under "Plugins"): indented like a section, with no icon.
        nested: bool,
    },
    Section {
        /// The page's path and the section's first setting: what the row
        /// is. A section's name is not unique; its first setting is.
        id: String,
        cat: usize,
        section: usize,
        label: String,
    },
}

impl CatRow {
    /// The row's key: its id, namespaced.
    fn key(&self) -> fresh_ui::Key {
        match self {
            CatRow::Category { id, .. } | CatRow::Section { id, .. } => {
                fresh_ui::Key::Str(format!("settings_cat:{id}").into())
            }
        }
    }
}

pub fn search_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_search".into())
}

/// One of the modal's footer buttons.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Button {
    /// Cycles which config layer the dialog writes to.
    Layer,
    /// Resets the selected setting — labelled "Inherit" when it can be.
    Reset,
    Save,
    Cancel,
    /// Opens the layer's config file in the editor.
    Edit,
}

impl Button {
    /// The footer's own order, which is `SettingsState::footer_button_index`:
    /// `[Layer] [Reset] [Save] [Cancel]` and then `[Edit]` on the left.
    pub fn index(self) -> usize {
        match self {
            Button::Layer => 0,
            Button::Reset => 1,
            Button::Save => 2,
            Button::Cancel => 3,
            Button::Edit => 4,
        }
    }

    pub fn from_index(i: usize) -> Button {
        match i {
            0 => Button::Layer,
            1 => Button::Reset,
            2 => Button::Save,
            3 => Button::Cancel,
            _ => Button::Edit,
        }
    }
}

/// The footer's five buttons, with the labels and states already resolved.
#[derive(Clone, Debug, PartialEq)]
pub struct Footer {
    /// In the order the painter placed them: Edit is left-aligned and the
    /// rest are flush right, so the list is `[Edit, Layer, Reset, Save,
    /// Cancel]` and the row does the aligning.
    pub layer: String,
    pub reset: String,
    pub save: String,
    pub cancel: String,
    pub edit: String,
    /// Which one the keyboard is on, when the footer holds focus.
    pub focused: Option<Button>,
    pub hovered: Option<Button>,
    /// The key hints between `[ Edit ]` and the right-hand group, in the
    /// painter's own `Key:Action  Key:Action` form.
    pub help: String,
}

pub fn footer_key(b: Button) -> fresh_ui::Key {
    fresh_ui::Key::Pair(
        "settings_footer".into(),
        match b {
            Button::Layer => 0,
            Button::Reset => 1,
            Button::Save => 2,
            Button::Cancel => 3,
            Button::Edit => 4,
        },
    )
}

/// The footer row: `[ Edit ]` at the left, the rest flush right, and the
/// separator above it.
///
/// **Which buttons fit is a rule, not a measurement.** The painter summed the
/// widths and dropped Edit, then Layer, then Reset as the room ran out; that
/// stays, resolved against the width layout gives rather than against a
/// rectangle passed in. What goes is the five recorded rectangles and the
/// `hit_test` that compared a cell against each.
/// The narrow layout's footer: the same five buttons, one per row.
///
/// The painter's own order and its one dimmed button. Nothing about which
/// buttons fit is decided here — below sixty columns all five are shown and
/// the hints are not.
fn footer_column(f: &Footer) -> Node<UiMsg> {
    col().children(
        [
            (Button::Layer, &f.layer),
            (Button::Save, &f.save),
            (Button::Reset, &f.reset),
            (Button::Cancel, &f.cancel),
            (Button::Edit, &f.edit),
        ]
        .into_iter()
        .map(|(b, label)| {
            row()
                .h(Sizing::Cells(1))
                .children([button(f, b, label), row().flex(1)])
        })
        .collect::<Vec<_>>(),
    )
}

fn footer_row(f: &Footer) -> Node<UiMsg> {
    let f = f.clone();
    layout_reader(move |info: LayoutInfo| {
        let w = info.constraints.max_w;
        let width = |s: &str, b: Button| {
            crate::primitives::display_width::str_width(s) as u16 + u16::from(f.focused == Some(b))
        };
        let (save_w, cancel_w) = (
            width(&f.save, Button::Save),
            width(&f.cancel, Button::Cancel),
        );
        let (reset_w, layer_w, edit_w) = (
            width(&f.reset, Button::Reset),
            width(&f.layer, Button::Layer),
            width(&f.edit, Button::Edit),
        );
        let gap = 2u16;
        let min = save_w + gap + cancel_w;
        let show_reset = w >= reset_w + gap + min;
        let show_layer = w >= layer_w + gap + reset_w + gap + min;
        let show_edit = w >= edit_w + gap + layer_w + gap + reset_w + gap + min;

        let mut kids: Vec<Node<UiMsg>> = Vec::new();
        if show_edit {
            kids.push(button(&f, Button::Edit, &f.edit));
            kids.push(text("  ").theme(ink()));
        }
        // The hints, between `[ Edit ]` and the right-hand group, **inside**
        // the flexible child rather than beside it. The painter worked out the
        // gap's start and end from whichever buttons it had decided to show
        // and clipped the text to it; a flexible child *containing* them is
        // that gap, and the hints are clipped to it. Laid beside a bare
        // spacer they are fixed-width instead, so a help string longer than
        // the slack pushed the right-hand group off the box's edge and the
        // last button came out cut in half.
        kids.push(row().flex(1).children(keyhints(&f.help)));
        // The hints are clipped to that flexible child, so at a narrow width
        // they run right up against the first button and read as one word:
        // "↑↓ Naviga[ User ]". The same two columns that separate the buttons
        // separate them from the hints.
        kids.push(text("  ").theme(ink()));
        for (on, b, label) in [
            (show_layer, Button::Layer, &f.layer),
            (show_reset, Button::Reset, &f.reset),
            (true, Button::Save, &f.save),
            (true, Button::Cancel, &f.cancel),
        ] {
            if on {
                kids.push(button(&f, b, label));
                if b != Button::Cancel {
                    kids.push(text("  ").theme(ink()));
                }
            }
        }
        row().h(Sizing::Cells(1)).children(kids)
    })
    .h(Sizing::Cells(1))
}

/// `Key:Action  Key:Action` as runs: the key reverse-videoed, the action dim.
fn keyhints(text_: &str) -> Vec<Node<UiMsg>> {
    let key = pair("ui.popup_text_fg", "ui.split_separator_fg");
    let desc = pair("editor.line_number_fg", "ui.popup_bg");
    let mut out: Vec<Node<UiMsg>> = Vec::new();
    for (i, seg) in text_.split("  ").enumerate() {
        let seg = seg.trim();
        if seg.is_empty() {
            continue;
        }
        if i > 0 {
            out.push(text(" ").theme(desc.clone()));
        }
        match seg.find(':') {
            Some(at) => {
                out.push(text(format!(" {} ", &seg[..at])).theme(key.clone()));
                out.push(text(&seg[at + 1..]).theme(desc.clone()));
            }
            None => out.push(text(seg).theme(desc.clone())),
        }
    }
    out
}

fn button(f: &Footer, b: Button, label: &str) -> Node<UiMsg> {
    let focused = f.focused == Some(b);
    let theme = match (focused, f.hovered == Some(b)) {
        (true, _) => attrs("ui.menu_highlight_fg", "ui.menu_highlight_bg", &["bold"]),
        (false, true) => pair("ui.menu_hover_fg", "ui.menu_hover_bg"),
        (false, false) => ink(),
    };
    let marker = match focused {
        true => ">",
        false => "",
    };
    let g = gesture(text(format!("{marker}{label}")).theme(theme))
        .on(
            GestureKind::Press,
            Rc::new(move |e: &Event| {
                if e.button != MouseButton::Left {
                    return None;
                }
                e.stop();
                Some(UiMsg::Ui(UiFact::SettingsButton(b)))
            }),
        )
        .on_enter(Rc::new(move |_: &Event| {
            Some(UiMsg::Ui(UiFact::SettingsButtonHover(Some(b))))
        }))
        .on_leave(Rc::new(move |_: &Event| {
            Some(UiMsg::Ui(UiFact::SettingsButtonHover(None)))
        }));
    // A stop on the ring, marked while the fact names it. Its keys — Enter,
    // Left and Right — are the dispatcher's footer arm's, reached through the
    // seam.
    let n = fresh_ui::focusable(g).key(footer_key(b));
    let n = match focused {
        true => n.autofocus(),
        false => n,
    };
    lands(n, Focus::Button(b))
}

/// What a press on one of the settings dialogs asks for.
///
/// **These were computed twice.** The painter laid each dialog out, and the
/// mouse handler laid it out *again* to find the button — `get_confirm_dialog_
/// button_at` carries the comment "same as in `render_confirm_dialog`" and
/// "must match `render_confirm_dialog`", which is the duplication stated
/// outright. The nodes are the buttons now, and the fact says which.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Target {
    /// The unsaved-changes prompt: save, discard, cancel.
    Confirm(usize),
    /// The reset prompt: reset, cancel.
    Reset(usize),
    /// An entry dialog's "discard your edits?" prompt: keep editing, discard.
    EntryDiscard(usize),
    /// Its "delete this entry?" prompt: cancel, delete.
    EntryDelete(usize),
}

/// One `label   description` pair of the help overlay. An empty `desc` is a
/// section heading.
#[derive(Clone, Debug, PartialEq)]
pub struct HelpLine {
    pub key: String,
    pub desc: String,
    pub heading: bool,
}

/// A choice prompt: a question, the changes it is about, and the buttons.
#[derive(Clone, Debug, PartialEq)]
pub struct Choice {
    pub title: String,
    pub prompt: String,
    /// One line per pending change, listed under the prompt.
    pub changes: Vec<String>,
    pub buttons: Vec<String>,
    pub selected: usize,
    pub hovered: Option<usize>,
    pub help: String,
    /// The button that throws something away (Discard, Reset), if any.
    pub destructive: Option<usize>,
    /// The button Esc answers with (Cancel).
    pub cancel: usize,
}

/// A two-button prompt where one of them destroys something.
///
/// **These had no mouse at all** — the painter drew them and only the keyboard
/// answered — which in a dialog where every other button is clickable reads as
/// a gap rather than a design. They answer a press now.
#[derive(Clone, Debug, PartialEq)]
pub struct Destructive {
    pub title: String,
    pub message: String,
    pub buttons: Vec<String>,
    pub selected: usize,
    /// Which button is the destructive one, tinted apart from the rest.
    pub destructive: usize,
    pub help: String,
    /// Whether the box's ring reads as an error rather than a warning.
    pub grave: bool,
    pub width: u16,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Dialog {
    Confirm(Choice),
    Reset(Choice),
    Help { title: String, lines: Vec<HelpLine> },
    EntryDiscard(Destructive),
    EntryDelete(Destructive),
}

pub fn dialog_key() -> fresh_ui::Key {
    fresh_ui::Key::Str("settings_dialog".into())
}

pub fn button_key(i: usize) -> fresh_ui::Key {
    fresh_ui::Key::Pair("settings_dialog_button".into(), i as u64)
}

/// A dialog as a layer over the settings box.
///
/// `apply_dimming(frame, modal_area)` before each is the scrim; `within` the
/// box is what "centre it in the modal, not the frame" means, and it is the
/// same `parent_area` every one of these was handed.
pub fn dialog_layer(d: &Dialog) -> Node<UiMsg> {
    let d = d.clone();
    fresh_ui::layer()
        .within(key())
        .anchor(Anchor::Screen(Align::Center))
        .place(Place::Over)
        .modality(Modality::Exclusive)
        .scrim(Some(Scrim::Dim))
        // **The topmost exclusive layer is where focus is**, so the claim has
        // to be on each of them, not only on the modal band underneath: with
        // a dialog up, the band is no longer on the focus path. They all name
        // the same slot because they are all the same interior — the settings
        // dispatcher answers its own sub-dialogs by priority.
        .child(super::modal::keys(
            super::modal::KeySlot::Settings,
            layout_reader(move |info: LayoutInfo| {
                // 50 wide, and as tall as it needs within 20 — the painter's own
                // two lines, with its `saturating_sub(4)` margin.
                let want_w = match &d {
                    Dialog::EntryDiscard(k) | Dialog::EntryDelete(k) => k.width,
                    _ => 50,
                };
                let w = want_w.min(info.constraints.max_w.saturating_sub(4));
                let want = match &d {
                    Dialog::Help { .. } => 20,
                    // Two borders, the title, the prompt, the blank under it,
                    // the rule, the buttons and the help line — then a row per
                    // change. The painter's own figure was seven, because it hung
                    // its title *in* the top border and this box gives it a row of
                    // its own; at seven the changes list was squeezed to nothing
                    // and the prompt promised a list that was not there.
                    Dialog::Confirm(c) | Dialog::Reset(c) => (8 + c.changes.len() as u16).min(20),
                    Dialog::EntryDiscard(_) | Dialog::EntryDelete(_) => 7,
                };
                let h = want.min(info.constraints.max_h.saturating_sub(4));
                let warn = pair("diagnostic.warning_fg", "ui.popup_bg");
                let (ring, node) = match &d {
                    Dialog::Help { title, lines } => (
                        pair("ui.menu_highlight_fg", "ui.popup_bg"),
                        help_box(title, lines),
                    ),
                    Dialog::Confirm(c) => (warn.clone(), choice_box(c, Target::Confirm)),
                    Dialog::Reset(c) => (warn.clone(), choice_box(c, Target::Reset)),
                    Dialog::EntryDiscard(k) => (ring_of(k), grave_box(k, Target::EntryDiscard)),
                    Dialog::EntryDelete(k) => (ring_of(k), grave_box(k, Target::EntryDelete)),
                };
                col()
                    .theme(ring)
                    // `centered_dialog_frame` and `render_help_overlay` both
                    // drew `BorderType::Rounded`; every dialog stacked here is
                    // one of the two.
                    .border_style(fresh_ui::BorderStyle::Rounded)
                    .w(Sizing::Cells(w))
                    .h(Sizing::Cells(h))
                    .key(dialog_key())
                    .children([node])
            }),
        ))
}

fn ink() -> String {
    pair("ui.popup_text_fg", "ui.popup_bg")
}

fn line(s: String, theme: String) -> Node<UiMsg> {
    text(s).theme(theme).h(Sizing::Cells(1))
}

fn rule() -> Node<UiMsg> {
    layout_reader(|info: LayoutInfo| {
        text("─".repeat(info.constraints.max_w.max(1) as usize))
            .theme(pair("ui.split_separator_fg", "ui.popup_bg"))
    })
    .h(Sizing::Cells(1))
}

fn help_box(title: &str, lines: &[HelpLine]) -> Node<UiMsg> {
    let mut rows: Vec<Node<UiMsg>> = vec![line(
        format!(" {title} "),
        attrs("ui.menu_highlight_fg", "ui.popup_bg", &["bold"]),
    )];
    for l in lines {
        rows.push(match l.heading {
            true => line(
                l.key.clone(),
                attrs("ui.popup_text_fg", "ui.popup_bg", &["bold"]),
            ),
            false => row().h(Sizing::Cells(1)).children([
                text(format!("  {:14}", l.key)).theme(attrs(
                    "ui.help_key_fg",
                    "ui.popup_bg",
                    &["bold"],
                )),
                text(l.desc.clone()).theme(ink()),
            ]),
        });
    }
    // The list can be taller than the box on a short frame, and the painter
    // clipped it; a viewport says there is more.
    fresh_ui::viewport(col().children(rows)).scrollbar().flex(1)
}

fn choice_box(c: &Choice, target: impl Fn(usize) -> Target + 'static) -> Node<UiMsg> {
    let mut rows: Vec<Node<UiMsg>> = vec![
        line(
            format!(" {} ", c.title),
            attrs("diagnostic.warning_fg", "ui.popup_bg", &["bold"]),
        ),
        line(c.prompt.clone(), ink()),
        blank(),
    ];
    // The changes, in a window: the painter clipped the list at the dialog's
    // height, which is capped at twenty however many there are.
    rows.push(
        fresh_ui::viewport(
            col().children(
                c.changes
                    .iter()
                    .map(|d| line(format!("  {d}"), ink()))
                    .collect::<Vec<_>>(),
            ),
        )
        .scrollbar()
        .flex(1),
    );
    rows.push(rule());
    rows.push(buttons(c, target));
    rows.push(line(
        c.help.clone(),
        pair("editor.line_number_fg", "ui.popup_bg"),
    ));
    col().flex(1).children(rows)
}

fn ring_of(k: &Destructive) -> String {
    match k.grave {
        true => pair("diagnostic.error_fg", "ui.popup_bg"),
        false => pair("diagnostic.warning_fg", "ui.popup_bg"),
    }
}

fn grave_box(k: &Destructive, target: impl Fn(usize) -> Target + 'static) -> Node<UiMsg> {
    let target = Rc::new(target);
    let mut kids: Vec<Node<UiMsg>> = vec![row().flex(1)];
    for (i, label) in k.buttons.iter().enumerate() {
        let theme = match (i == k.selected, i == k.destructive) {
            (true, true) => attrs("diagnostic.error_fg", "ui.popup_selection_bg", &["bold"]),
            (true, false) => attrs("ui.popup_selection_fg", "ui.popup_selection_bg", &["bold"]),
            (false, true) => attrs("diagnostic.error_fg", "ui.popup_bg", &["bold"]),
            (false, false) => ink(),
        };
        let marker = match i == k.selected {
            true => ">",
            false => " ",
        };
        let t = target.clone();
        kids.push(
            gesture(text(format!("{marker}[ {label} ]")).theme(theme))
                .key(button_key(i))
                .on(
                    GestureKind::Press,
                    Rc::new(move |e: &Event| {
                        if e.button != MouseButton::Left {
                            return None;
                        }
                        e.stop();
                        Some(UiMsg::Ui(UiFact::SettingsDialog(t(i))))
                    }),
                ),
        );
        kids.push(text("  ").theme(ink()));
    }
    kids.push(row().flex(1));
    col().flex(1).children([
        line(
            format!(" {} ", k.title),
            attrs(
                match k.grave {
                    true => "diagnostic.error_fg",
                    false => "diagnostic.warning_fg",
                },
                "ui.popup_bg",
                &["bold"],
            ),
        ),
        line(k.message.clone(), ink()),
        row().flex(1),
        row().h(Sizing::Cells(1)).children(kids),
        line(k.help.clone(), pair("editor.line_number_fg", "ui.popup_bg")),
    ])
}

fn blank() -> Node<UiMsg> {
    row().h(Sizing::Cells(1))
}

/// The centred `[ label ]` row. The painter summed the labels' widths and
/// divided; a row of naturally-sized children between two flexible gaps is
/// the same centring, and each button is where its own press lands.
fn buttons(c: &Choice, target: impl Fn(usize) -> Target + 'static) -> Node<UiMsg> {
    let target = Rc::new(target);
    let mut kids: Vec<Node<UiMsg>> = vec![row().flex(1)];
    for (i, label) in c.buttons.iter().enumerate() {
        let theme = match (i == c.selected, c.hovered == Some(i)) {
            (true, _) => attrs("ui.menu_highlight_fg", "ui.menu_highlight_bg", &["bold"]),
            (false, true) => pair("ui.menu_hover_fg", "ui.menu_hover_bg"),
            (false, false) => ink(),
        };
        let marker = match i == c.selected {
            true => ">",
            false => " ",
        };
        let t = target.clone();
        kids.push(
            gesture(text(format!("{marker}[ {label} ]")).theme(theme))
                .key(button_key(i))
                .on(
                    GestureKind::Press,
                    Rc::new(move |e: &Event| {
                        if e.button != MouseButton::Left {
                            return None;
                        }
                        e.stop();
                        Some(UiMsg::Ui(UiFact::SettingsDialog(t(i))))
                    }),
                )
                .on_enter({
                    let t = target.clone();
                    Rc::new(move |_: &Event| {
                        Some(UiMsg::Ui(UiFact::SettingsDialogHover(Some(t(i)))))
                    })
                })
                .on_leave(Rc::new(move |_: &Event| {
                    Some(UiMsg::Ui(UiFact::SettingsDialogHover(None)))
                })),
        );
        kids.push(text("  ").theme(ink()));
    }
    kids.push(row().flex(1));
    row().h(Sizing::Cells(1)).children(kids)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::view::shell::frame::{frame_tree, Frame};
    use crate::view::shell::msg::UiFact;
    use fresh_ui::{Size, Ui};

    fn chrome() -> Chrome {
        let dim = pair("editor.line_number_fg", "ui.popup_bg");
        Chrome {
            title: " Settings [user] ".into(),
            search: Search::Hint(vec![Span::new("Press / to search settings...", dim)]),
            footer: Some(footer()),
            categories: Some(tree()),
            strip: None,
            results: None,
            items: None,
            page: Some(Page {
                title: "General".into(),
                clear: Some("[Clear]".into()),
                clear_hovered: false,
            }),
        }
    }

    /// A category tree with one expandable page, its two sections, and a
    /// second page under them.
    fn tree() -> Categories {
        Categories {
            rows: vec![
                CatRow::Category {
                    id: "/general".into(),
                    idx: 0,
                    chevron: "▼",
                    dirty: true,
                    icon: "⚙",
                    label: "General".into(),
                    nested: false,
                },
                CatRow::Section {
                    id: "/general#/general/a".into(),
                    cat: 0,
                    section: 0,
                    label: "Startup".into(),
                },
                CatRow::Section {
                    id: "/general#/general/b".into(),
                    cat: 0,
                    section: 1,
                    label: "Appearance".into(),
                },
                CatRow::Category {
                    id: "/clipboard".into(),
                    idx: 1,
                    chevron: " ",
                    dirty: false,
                    icon: "✂",
                    label: "Clipboard".into(),
                    nested: false,
                },
            ],
            selected: Some(0),
            focused: true,
            pager: fresh_ui::behavior::Pager::new(),
        }
    }

    fn searching(query: &str) -> Chrome {
        Chrome {
            page: None,
            title: " Settings [user] ".into(),
            search: Search::Active {
                field: std::rc::Rc::new(fresh_core::api::WidgetSpec::Text {
                    value: query.into(),
                    cursor_byte: query.len() as i32,
                    focused: true,
                    label: String::new(),
                    placeholder: None,
                    rows: 1,
                    field_width: 0,
                    max_visible_chars: 0,
                    full_width: false,
                    completions: Vec::new(),
                    completions_visible_rows: 0,
                    min_rows: 0,
                    max_rows: 0,
                    block_caret: true,
                    sel_start: -1,
                    sel_end: -1,
                    label_width: 0,
                    read_only: false,
                    markdown: false,
                    combo: false,
                    key: None,
                }),
                suffix: vec![Span::new(
                    " (3 results)",
                    pair("editor.line_number_fg", "ui.popup_bg"),
                )],
            },
            // A search replaces the body, so neither the tree nor the page
            // header is described.
            footer: Some(footer()),
            categories: None,
            strip: None,
            results: None,
            items: None,
        }
    }

    fn footer() -> Footer {
        Footer {
            layer: "[ user ]".into(),
            reset: "[ Reset ]".into(),
            save: "[ Save ]".into(),
            cancel: "[ Cancel ]".into(),
            edit: "[ Edit ]".into(),
            focused: None,
            hovered: None,
            help: "Enter:Edit  Esc:Close".into(),
        }
    }

    fn laid_out(w: u16, h: u16, dock: Option<u16>) -> Ui<UiMsg> {
        with_chrome(chrome(), w, h, dock)
    }

    fn with_chrome(c: Chrome, w: u16, h: u16, dock: Option<u16>) -> Ui<UiMsg> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                title_notch: Default::default(),
                settings: Some(c),
                dock,
                menu_bar: false,
                status_bar: false,
                ..Frame::default()
            }),
            Size::new(w, h),
        );
        // The frame's own settle queued its landing; the editor takes those
        // before routing, and so does this.
        let _ = ui.take_messages();
        ui
    }

    /// A page of `n` one-line toggles, with a handle on its window.
    fn paged(n: usize, anchor: &Rc<fresh_ui::behavior::Anchor>) -> Chrome {
        let mut c = chrome();
        c.items = Some(Items {
            anchor: Some(anchor.clone()),
            entry: 0,
            cards: (0..n)
                .map(|index| Card {
                    index,
                    section: None,
                    spec: fresh_core::api::WidgetSpec::Raw {
                        entries: vec![fresh_core::text_property::TextPropertyEntry::text(format!(
                            "setting {index}"
                        ))],
                        key: None,
                    },
                    focus_key: String::new(),
                    live: false,
                    states: Default::default(),
                    hovered_popup_row: String::new(),
                    description: None,
                    layer: None,
                    selected: index == 0,
                    hovered: false,
                    dirty: false,
                    inherit: None,
                    bordered: true,
                })
                .collect(),
        });
        c
    }

    /// **A page of the body is a window's height of cards**, named by the
    /// window that measured them: the body's paged anchor records the cards
    /// (through whatever wraps them) and answers the one a page away — the
    /// last card starting within a window's height of the selected one's
    /// top. `select_next_page` stepped one card per row of that height.
    #[test]
    fn a_body_page_is_the_card_a_window_below() {
        let anchor = fresh_ui::behavior::Anchor::paged();
        let ui = with_chrome(paged(60, &anchor), 200, 40, None);
        let window = ui
            .rect_of(ui.find_by_key(&items_key()).expect("the body"))
            .h as i32;
        let top = |i: usize| ui.rect_of(ui.find_by_key(&card_key(i)).expect("a card")).y;
        let want = (0..60).rposition(|i| top(i) - top(0) <= window).unwrap();
        assert!(want > 1, "a window holds more than one card: {want}");
        assert_eq!(anchor.page_key(&card_key(0), 1), Some(card_key(want)));
        assert_eq!(anchor.page_key(&card_key(want), -1), Some(card_key(0)));
    }

    /// The rows the body's window is showing, in order.
    fn body_rows(ui: &Ui<UiMsg>) -> Vec<String> {
        let vp = ui.find_by_key(&items_key()).expect("the body window");
        let band = ui.rect_of(vp);
        let mut rows: Vec<(i32, String)> = ui
            .spec()
            .visible()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => {
                    let t = l.first()?.trim().to_string();
                    (!t.is_empty() && i.rect.y >= band.y && i.rect.y < band.y + band.h as i32)
                        .then_some((i.rect.y, t))
                }
                _ => None,
            })
            .collect();
        rows.sort_by_key(|(y, _)| *y);
        rows.into_iter().map(|(_, t)| t).collect()
    }

    /// **The window is moved to a card, not to a row.** The painter kept the
    /// offset itself and found the row to put it at by walking every item's
    /// `ScrollItem::height` — a second copy of the heights it drew the cards
    /// with. The cards are measured once now, and "show me this one" is a
    /// message to the window that measured them.
    #[test]
    fn the_body_window_moves_to_the_card_it_is_asked_for() {
        let anchor = fresh_ui::behavior::Anchor::new();
        let mut ui: Ui<UiMsg> = Ui::new();
        let frame = |c: Chrome| {
            frame_tree(Frame {
                title_notch: Default::default(),
                settings: Some(c),
                dock: None,
                menu_bar: false,
                status_bar: false,
                ..Frame::default()
            })
        };
        ui.frame(frame(paged(40, &anchor)), Size::new(100, 40));
        let first = body_rows(&ui);
        assert!(
            first.iter().any(|r| r.contains("setting 0")),
            "the window starts at the top: {first:?}"
        );
        assert!(
            !first.iter().any(|r| r.contains("setting 30")),
            "and does not reach the thirtieth card: {first:?}"
        );

        anchor.reveal_key(card_key(30));
        ui.frame(frame(paged(40, &anchor)), Size::new(100, 40));
        let after = body_rows(&ui);
        assert!(
            after.iter().any(|r| r.contains("setting 30")),
            "the window moved to the card it was asked for: {after:?}"
        );
    }

    /// **The results' window follows the selection**, and what it ended up at
    /// is readable — which is the two halves of what `search_scroll_offset`
    /// used to be. The painter windowed the list by hand
    /// (`skip(scroll_offset)`, break at `height - 3`) and the state nudged the
    /// offset by `max_visible` whenever the selection left it; the count row
    /// then read that offset back to say "(4-6 of 12)".
    #[test]
    fn the_results_window_follows_the_selected_result() {
        let results = |selected: usize| {
            let mut c = chrome();
            c.results = Some(Results {
                selected,
                rows: (0..12)
                    .map(|i| ResultRow {
                        id: format!("/general/setting_{i}"),
                        name: vec![Span::new(
                            format!("result {i}"),
                            pair("ui.popup_text_fg", "ui.popup_bg"),
                        )],
                        breadcrumb: format!("General > setting_{i}"),
                        desc: None,
                    })
                    .collect(),
            });
            c
        };
        let shown = |ui: &Ui<UiMsg>| -> Vec<String> {
            ui.spec()
                .visible()
                .filter_map(|i| match &i.draw {
                    fresh_ui::Draw::Lines(l) => {
                        let t = l.first()?.trim().to_string();
                        t.starts_with("result ").then_some(t)
                    }
                    _ => None,
                })
                .collect()
        };
        // The band is short enough that twelve results cannot all fit.
        let mut ui: Ui<UiMsg> = Ui::new();
        let frame = |c: Chrome| {
            frame_tree(Frame {
                title_notch: Default::default(),
                settings: Some(c),
                dock: None,
                menu_bar: false,
                status_bar: false,
                ..Frame::default()
            })
        };
        ui.frame(frame(results(0)), Size::new(100, 24));
        let first = shown(&ui);
        assert!(
            first.iter().any(|r| r == "result 0"),
            "the window starts at the top: {first:?}"
        );
        assert!(
            !first.iter().any(|r| r == "result 11"),
            "and does not reach the last result: {first:?}"
        );

        ui.frame(frame(results(11)), Size::new(100, 24));
        let after = shown(&ui);
        assert!(
            after.iter().any(|r| r == "result 11"),
            "selecting the last result brought it into the window: {after:?}"
        );
        // And what the count row reports — the first result in the window,
        // and how many of them fit — is the window's own answer rather than a
        // pair of numbers kept beside it. Both are in *results*: an
        // index-scrolled window counts in the items it holds.
        let el = ui.find_by_key(&results_key()).expect("the results list");
        let (scroll, window) = ui.scroll(el);
        let offset = scroll.y.max(0) as usize;
        assert_eq!(
            window.h as usize,
            after.len(),
            "the window reports as many results as are on screen"
        );
        assert!(
            offset > 0,
            "the window moved, so the count row starts past the first result"
        );
        assert!(
            !after.iter().any(|r| *r == format!("result {}", offset - 1)),
            "and the result above the window is not on screen: {after:?}"
        );
    }

    /// An open dropdown's options float over the cards below it.
    ///
    /// The settings painter reserved inline rows for them and grew the item;
    /// the widget adapter surfaces the same list as the screen-level pop-over
    /// every other dropdown in the editor opens. One dropdown, everywhere.
    #[test]
    fn an_open_dropdown_shows_its_options() {
        let anchor = fresh_ui::behavior::Anchor::new();
        let mut c = paged(6, &anchor);
        if let Some(it) = c.items.as_mut() {
            it.cards[1].spec = fresh_core::api::WidgetSpec::Dropdown {
                options: vec!["lf".into(), "crlf".into()],
                selected_index: 0,
                label: "Default Line Ending".into(),
                focused: false,
                label_width: 24,
                open: true,
                scroll_offset: 0,
                placeholder: String::new(),
                key: Some("/editor/default_line_ending".into()),
            };
        }
        let ui = with_chrome(c, 120, 40, None);
        let painted: Vec<String> = ui
            .spec()
            .visible()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => l.first().map(|s| s.trim().to_string()),
                _ => None,
            })
            .collect();
        assert!(
            painted.iter().any(|r| r == "crlf"),
            "the option list is on screen: {painted:?}"
        );
    }

    fn boxed(ui: &Ui<UiMsg>) -> fresh_ui::Rect {
        ui.rect_of(ui.find_by_key(&key()).expect("the box"))
    }

    /// Ninety percent, capped at 160, centred.
    #[test]
    fn the_box_is_ninety_percent_capped_and_centred() {
        let ui = laid_out(200, 60, None);
        let r = boxed(&ui);
        assert_eq!(r.w, MAX_WIDTH, "capped however wide the frame is");
        assert_eq!(r.h, 54);
        assert_eq!(r.x, (200 - MAX_WIDTH as i32) / 2);
    }

    /// **Over the dock, not beside it.** The painter's own words: "`area` is
    /// the whole frame — these are full-screen modals, so the dim pass covers
    /// the dock column too and each dialog centres in the full window."
    ///
    /// It said that *and* nudged the box right by `area.x`, because it drew
    /// the dock after the modal and a left edge under the dock came out
    /// over-drawn — its title bar back on top, its rounded corner clipped. The
    /// tree has no such ordering problem: a layer folds in the overlay band,
    /// after every legacy painter, so the box keeps the whole frame's centre
    /// and the dock dims behind it.
    #[test]
    fn the_box_centres_on_the_frame_over_a_dock() {
        let ui = laid_out(200, 60, Some(40));
        let r = boxed(&ui);
        assert_eq!(
            r.x,
            (200 - MAX_WIDTH as i32) / 2,
            "the dock does not move the box"
        );
        assert!(r.x < 40, "and its left edge is inside the dock column");
    }

    /// An area below the guard has no dialog in it — the message that it is
    /// too small stands where the box would.
    #[test]
    fn an_area_below_the_guard_has_no_box() {
        let ui = laid_out(30, 8, None);
        assert!(ui.find_by_key(&key()).is_none(), "nothing to place");
        let msg = ui.rect_of(ui.find_by_key(&too_small_key()).expect("the message"));
        assert_eq!(
            msg.w as usize,
            too_small().len().min(30),
            "clipped to the frame"
        );
    }

    /// **A surface, not a rectangle**: a press on the box that no node inside
    /// it answers stops at the box, and nothing behind the dialog is asked.
    #[test]
    fn a_press_inside_the_box_stops_at_the_box() {
        let mut ui = laid_out(200, 60, None);
        let r = boxed(&ui);
        let got = ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(r.x + 4, r.y + 4),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ));
        assert!(got.claimed, "the dialog takes it");
        assert!(
            got.msgs.is_empty(),
            "and nothing behind it is asked: {:?}",
            got.msgs
        );
    }

    fn choice(n: usize, selected: usize, hovered: Option<usize>) -> Choice {
        Choice {
            title: "Unsaved changes".into(),
            prompt: "Save before closing?".into(),
            changes: (0..n).map(|i| format!("editor.setting{i} → {i}")).collect(),
            buttons: vec!["Save".into(), "Discard".into(), "Abandon".into()],
            selected,
            hovered,
            help: "←/→/Tab: Select".into(),
            destructive: Some(1),
            cancel: 2,
        }
    }

    fn with_dialog(d: Dialog, w: u16, h: u16) -> Ui<UiMsg> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                title_notch: Default::default(),
                settings: Some(chrome()),
                settings_dialog: Some(d),
                menu_bar: false,
                status_bar: false,
                ..Frame::default()
            }),
            Size::new(w, h),
        );
        ui
    }

    fn facts(got: fresh_ui::Dispatch<UiMsg>) -> Vec<UiFact> {
        got.msgs
            .into_iter()
            .filter_map(|m| match m {
                UiMsg::Ui(f) => Some(f),
                _ => None,
            })
            .collect()
    }

    /// The key's own facts, then the ones a focus move it caused queued —
    /// a landing's `SettingsFocus` is framework-initiated and arrives through
    /// `Ui::take_messages`, which is where `Editor::shell_dispatch` reads it.
    fn press_key(ui: &mut Ui<UiMsg>, code: fresh_ui::KeyCode) -> Vec<UiFact> {
        let mut got = facts(ui.dispatch(fresh_ui::Input::Key(fresh_ui::KeyPress::with(
            code,
            fresh_ui::Mods::NONE,
        ))));
        got.extend(ui.take_messages().into_iter().filter_map(|m| match m {
            UiMsg::Ui(f) => Some(f),
            _ => None,
        }));
        got
    }

    /// **The category tree answers its own keys.** Not `ModalKey` — the key
    /// arrives as what it means, resolved by the node that holds focus rather
    /// than by a dispatcher working out whose panel it was.
    ///
    /// The seam is only reachable because the box claims the keyboard itself:
    /// while the full-frame modal slot was the topmost keyboard-owning layer,
    /// `focus_scope` retained only what was inside *it*, and every node here
    /// is in a different layer.
    #[test]
    fn the_category_tree_answers_its_own_keys() {
        let mut ui = laid_out(100, 30, None);
        for (code, want) in [
            (fresh_ui::KeyCode::Down, TreeKey::Next),
            (fresh_ui::KeyCode::Up, TreeKey::Prev),
            (fresh_ui::KeyCode::PageDown, TreeKey::PageDown),
            (fresh_ui::KeyCode::PageUp, TreeKey::PageUp),
            (fresh_ui::KeyCode::Home, TreeKey::First),
            (fresh_ui::KeyCode::End, TreeKey::Last),
            (fresh_ui::KeyCode::Right, TreeKey::Expand),
            (fresh_ui::KeyCode::Left, TreeKey::Collapse),
        ] {
            assert_eq!(
                press_key(&mut ui, code),
                vec![UiFact::SettingsTree(want)],
                "{code:?} is the tree's"
            );
        }
    }

    /// And only while it holds focus, which is while the fact marks it. With
    /// the body named as the panel with the keyboard and no card selected
    /// (a page with nothing on it), nothing inside the box is marked, and
    /// focus rests on the box itself rather than on the first stop: the
    /// tree does not steer a cursor the fact says is elsewhere, and the key
    /// is the dispatcher's.
    #[test]
    fn the_tree_declines_the_arrows_once_the_body_has_the_keyboard() {
        let mut c = chrome();
        c.categories.as_mut().expect("wide layout").focused = false;
        let mut ui = with_chrome(c, 100, 30, None);
        assert_eq!(
            ui.focused(),
            ui.find_by_key(&key()),
            "focus rests on the box"
        );
        assert_eq!(
            press_key(&mut ui, fresh_ui::KeyCode::Down),
            vec![UiFact::ModalKey(
                crate::view::shell::modal::KeySlot::Settings
            )],
        );
    }

    /// **Tab is the ring's.** [`keys`] declines it, and `fresh-ui` walks the
    /// stops inside the box in reading order — the category tree, each card,
    /// the footer's buttons as they are laid out (`[Edit]` on the left first)
    /// — reporting each landing as [`UiFact::SettingsFocus`], which is how
    /// the dialog's focus fact learns of a move the tree made. Nothing here is
    /// `ModalKey`: the dispatcher has no Tab arm any more.
    #[test]
    fn tab_walks_the_dialogs_ring() {
        let anchor = Rc::new(fresh_ui::behavior::Anchor::default());
        let mut c = paged(2, &anchor);
        c.categories.as_mut().expect("wide layout").focused = true;
        c.items.as_mut().expect("cards").cards[0].selected = false;
        let mut ui = with_chrome(c, 100, 30, None);
        assert_eq!(ui.focused(), ui.find_by_key(&categories_key()));
        let mut walk = Vec::new();
        for _ in 0..8 {
            walk.extend(press_key(&mut ui, fresh_ui::KeyCode::Tab));
        }
        assert_eq!(
            walk,
            vec![
                UiFact::SettingsFocus(Focus::Card(0)),
                UiFact::SettingsFocus(Focus::Card(1)),
                UiFact::SettingsFocus(Focus::Button(Button::Edit)),
                UiFact::SettingsFocus(Focus::Button(Button::Layer)),
                UiFact::SettingsFocus(Focus::Button(Button::Reset)),
                UiFact::SettingsFocus(Focus::Button(Button::Save)),
                UiFact::SettingsFocus(Focus::Button(Button::Cancel)),
                UiFact::SettingsFocus(Focus::Categories),
            ],
            "the ring, in reading order, wrapping"
        );
        assert_eq!(
            press_key(&mut ui, fresh_ui::KeyCode::BackTab),
            vec![UiFact::SettingsFocus(Focus::Button(Button::Cancel))],
            "and back"
        );
    }

    /// The description marks the stop the fact names, so a fact that moved
    /// by the host's decision — Down on the cards, a click, Right on the
    /// footer — is where the tree's focus is on the frame that carries it.
    #[test]
    fn the_tree_follows_the_marked_stop() {
        let anchor = Rc::new(fresh_ui::behavior::Anchor::default());
        let mut c = paged(3, &anchor);
        c.categories.as_mut().expect("wide layout").focused = false;
        c.items.as_mut().expect("cards").cards[0].selected = false;
        c.items.as_mut().expect("cards").cards[2].selected = true;
        let mut ui = with_chrome(c, 100, 30, None);
        assert_eq!(ui.focused(), ui.find_by_key(&card_key(2)));
        let mut c = paged(3, &anchor);
        c.categories.as_mut().expect("wide layout").focused = false;
        c.items.as_mut().expect("cards").cards[0].selected = false;
        c.footer.as_mut().expect("footer").focused = Some(Button::Save);
        ui.frame(
            frame_tree(Frame {
                title_notch: Default::default(),
                settings: Some(c),
                menu_bar: false,
                status_bar: false,
                ..Frame::default()
            }),
            Size::new(100, 30),
        );
        assert_eq!(ui.focused(), ui.find_by_key(&footer_key(Button::Save)));
    }

    /// A running search moves the seam to the query row, which is where the
    /// keyboard is then. Up and Down walk the results; everything else edits
    /// or commits the query and is still the dispatcher's.
    #[test]
    fn a_running_search_takes_the_seam_to_the_query_row() {
        let mut ui = with_chrome(searching("tab"), 100, 30, None);
        assert_eq!(
            press_key(&mut ui, fresh_ui::KeyCode::Down),
            vec![UiFact::SettingsSearchStep(true)],
        );
        assert_eq!(
            press_key(&mut ui, fresh_ui::KeyCode::Up),
            vec![UiFact::SettingsSearchStep(false)],
        );
        assert_eq!(
            press_key(&mut ui, fresh_ui::KeyCode::Home),
            vec![UiFact::ModalKey(
                crate::view::shell::modal::KeySlot::Settings
            )],
            "Home is the query's cursor, not the list's"
        );
    }

    /// **Focus never leaves the dialog, even where nothing in it is a
    /// control.** With neither the wide layout's category list nor the narrow
    /// layout's strip described, and no cards, the ring inside the box holds
    /// only the footer's buttons, and the fact marks none of them; focus
    /// rests on the box itself, which marks itself for exactly this, and
    /// every key becomes `ModalKey` through [`keys`]. With focus nowhere
    /// `Ui::keyboard_owned` would be false and the modal's keys would reach
    /// the buffer underneath.
    #[test]
    fn a_key_never_escapes_a_layout_with_no_focusable_control() {
        let mut c = chrome();
        c.categories = None;
        c.strip = None;
        let mut ui = with_chrome(c, 100, 30, None);
        assert_eq!(
            press_key(&mut ui, fresh_ui::KeyCode::Down),
            vec![UiFact::ModalKey(
                crate::view::shell::modal::KeySlot::Settings
            )],
        );
        assert!(ui.keyboard_owned(), "the dialog still owns the keyboard");
    }

    /// **The `[Clear …]` answers its own press**, where the painter filed a
    /// rectangle for it as it drew, and the band under the header is layout's
    /// answer rather than a height counted back from the rows just painted.
    #[test]
    fn the_page_header_sits_above_the_band_the_painter_fills() {
        let mut ui = laid_out(200, 60, None);
        let panel = ui.rect_of(ui.find_by_key(&panel_key()).expect("the panel"));
        let items = ui.rect_of(ui.find_by_key(&items_key()).expect("the item band"));
        assert_eq!(items.x, panel.x, "the band is the panel's width");
        assert_eq!(
            items.y,
            panel.y + 3,
            "title, clear button, blank — then the band"
        );
        assert!(items.h > 0, "and it has room to fill");

        let at = ui.rect_of(ui.find_by_key(&clear_key()).expect("the clear button"));
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(at.x, at.y),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        assert!(
            got.contains(&UiFact::SettingsClearCategory),
            "the button is its own target, got {got:?}"
        );
    }

    /// **Below sixty columns the five buttons stack**, which is the whole of
    /// what `render_footer_vertical` was: the same five, one per row, in the
    /// painter's own order, with the hints dropped. Two painters differing in
    /// a direction are one description and a width.
    ///
    /// The width is what decides it — nothing sets a flag here. A 60-column
    /// frame gives a 54-column box, whose 52-column interior is under
    /// [`NARROW_BELOW`].
    #[test]
    fn the_narrow_footer_stacks_its_five_buttons() {
        let ui = with_chrome(chrome(), 60, 40, None);
        let ys: Vec<i32> = [
            Button::Layer,
            Button::Save,
            Button::Reset,
            Button::Cancel,
            Button::Edit,
        ]
        .into_iter()
        .map(|b| {
            ui.rect_of(
                ui.find_by_key(&footer_key(b))
                    .unwrap_or_else(|| panic!("{b:?} is on screen")),
            )
            .y
        })
        .collect();
        let mut sorted = ys.clone();
        sorted.sort();
        sorted.dedup();
        assert_eq!(sorted, ys, "one per row, in the painter's order: {ys:?}");
        assert_eq!(ys[4] - ys[0], 4, "five consecutive rows, not a row of five");
    }

    /// The category tree sits down the left of the body band, twenty-four
    /// columns wide, with the painter's panel to the right of the divider —
    /// `Layout::horizontal([Length(24), Length(1), Min(40)])`, which the
    /// painter now *reads* rather than splits a second time.
    #[test]
    fn the_tree_and_the_panel_share_the_body_band() {
        let ui = laid_out(200, 60, None);
        let boxed = ui.rect_of(ui.find_by_key(&key()).expect("the box"));
        let tree = ui.rect_of(ui.find_by_key(&categories_key()).expect("the tree"));
        let panel = ui.rect_of(ui.find_by_key(&panel_key()).expect("the panel"));
        assert_eq!(tree.w, CATEGORY_COLS, "the tree's width is the painter's");
        assert_eq!(
            tree.x,
            boxed.x + 1,
            "inside the box's border, where the painter measures its content \
             band from"
        );
        assert_eq!(
            panel.x,
            tree.x + tree.w as i32 + 1,
            "the panel starts one divider column right of the tree"
        );
        assert!(panel.h > 0 && tree.h > 0, "both have a band to fill");
    }

    /// **The tree's page is the window its list was laid out with**, not the
    /// height of the box it sits in, read back after the frame
    /// (`tree_page_rows`). A shorter dialog is a shorter page, and the
    /// narrow layout, which draws a strip instead of this list, has none.
    #[test]
    fn the_trees_page_is_its_lists_window() {
        // A tree taller than any box: a hundred pages.
        let long = || {
            let mut c = chrome();
            let cats = c.categories.as_mut().unwrap();
            let first = cats.rows[0].clone();
            cats.rows = (0..100)
                .map(|i| match first.clone() {
                    CatRow::Category {
                        chevron,
                        dirty,
                        icon,
                        nested,
                        ..
                    } => CatRow::Category {
                        id: format!("/page{i}"),
                        idx: i,
                        chevron,
                        dirty,
                        icon,
                        label: format!("Page {i}"),
                        nested,
                    },
                    other => other,
                })
                .collect();
            c
        };
        let c = long();
        let pager = c.categories.as_ref().unwrap().pager.clone();
        let ui = with_chrome(c, 200, 60, None);
        let tree = ui.rect_of(ui.find_by_key(&categories_key()).expect("the tree"));
        let rows = pager.target(0, 1, 1000).expect("laid out, so a page");
        assert!(
            rows > 0 && rows <= tree.h as usize,
            "{rows} rows in {}",
            tree.h
        );

        let c = long();
        let pager = c.categories.as_ref().unwrap().pager.clone();
        let _ui = with_chrome(c, 200, 30, None);
        let short = pager.target(0, 1, 1000).unwrap();
        assert!(short < rows, "{short} < {rows}");
    }

    /// **A press on a row is that row's identity**, which is what the four
    /// families of rectangle the painter filed were reconstructing.
    #[test]
    fn a_press_on_a_row_names_it() {
        for (row, want) in [
            (0usize, UiFact::SettingsCategory(0)),
            (1, UiFact::SettingsCategorySection(0, 0)),
            (2, UiFact::SettingsCategorySection(0, 1)),
            (3, UiFact::SettingsCategory(1)),
        ] {
            let mut ui = laid_out(200, 60, None);
            let at = ui.rect_of(ui.find_by_key(&tree().rows[row].key()).expect("a row"));
            // A `List` selects on the click, not on the press.
            let p = fresh_ui::Point::new(at.x + 6, at.y);
            let _ = ui.dispatch(fresh_ui::Input::press(
                p,
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ));
            let got = facts(ui.dispatch(fresh_ui::Input::release(
                p,
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )));
            assert!(
                got.contains(&want),
                "row {row} should be {want:?}, got {got:?}"
            );
        }
    }

    /// **The chevron is part of its row.** A click on it is the row's click
    /// — the host toggles an already-selected category — rather than a
    /// target of its own that fired on the press while the row's selection
    /// fired on the release and undid it.
    #[test]
    fn a_click_on_the_chevron_is_the_rows_click() {
        let mut ui = laid_out(200, 60, None);
        let at = ui.rect_of(
            ui.find_by_key(&tree().rows[0].key())
                .expect("the first row"),
        );
        // Column 0 is the cursor marker; the chevron is the one after it.
        let p = fresh_ui::Point::new(at.x + 1, at.y);
        let mut got = facts(ui.dispatch(fresh_ui::Input::press(
            p,
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        got.extend(facts(ui.dispatch(fresh_ui::Input::release(
            p,
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ))));
        assert_eq!(
            got.iter()
                .filter(|f| matches!(f, UiFact::SettingsCategory(_)))
                .collect::<Vec<_>>(),
            vec![&UiFact::SettingsCategory(0)],
            "one click, one category fact, got {got:?}"
        );
    }

    /// **The cursor wears a `>` when the tree has the keyboard**, and only
    /// then: the painter drew the marker on `is_selected && focus_panel ==
    /// Categories` and the highlight on `is_selected` alone.
    #[test]
    fn the_cursor_wears_its_marker_only_while_the_tree_has_the_keyboard() {
        let marks = |focused: bool| {
            let mut c = chrome();
            if let Some(t) = c.categories.as_mut() {
                t.focused = focused;
            }
            let ui = with_chrome(c, 200, 60, None);
            ui.spec()
                .layers()
                .iter()
                .filter(|i| match &i.draw {
                    fresh_ui::Draw::Lines(l) => l.iter().any(|s| &**s == ">"),
                    _ => false,
                })
                .count()
        };
        assert_eq!(marks(true), 1, "one marked row while focused");
        assert_eq!(marks(false), 0, "and none while the body has the keyboard");
    }

    /// **Fifty wide, as tall as it needs within twenty, centred in the box** —
    /// the painter's own two lines, and the same `parent_area` it was handed.
    #[test]
    fn a_prompt_is_centred_in_the_box_at_its_documented_size() {
        let ui = with_dialog(Dialog::Confirm(choice(3, 0, None)), 200, 60);
        let d = ui.rect_of(ui.find_by_key(&dialog_key()).expect("the dialog"));
        let b = ui.rect_of(ui.find_by_key(&key()).expect("the box"));
        assert_eq!(d.w, 50);
        // Two borders, the title, the prompt, the blank under it, the rule,
        // the buttons and the help line — then one row per change. The
        // painter's figure was seven because its title rode *in* the top
        // border; this box gives it a row.
        assert_eq!(d.h, 11, "eight plus one per change");
        assert_eq!(d.x, b.x + (b.w as i32 - 50) / 2, "centred in the box");
    }

    /// A long change list does not make the dialog grow past twenty — the
    /// painter's `.min(20)` — and the list scrolls inside it instead of being
    /// drawn past the bottom edge.
    #[test]
    fn a_long_change_list_is_capped_and_scrolls() {
        let ui = with_dialog(Dialog::Confirm(choice(40, 0, None)), 200, 60);
        let d = ui.rect_of(ui.find_by_key(&dialog_key()).expect("the dialog"));
        assert_eq!(d.h, 20);
        assert!(
            ui.spec()
                .items
                .iter()
                .any(|i| matches!(i.draw, fresh_ui::Draw::Scrollbar { .. })),
            "forty changes in a dialog of twenty scroll"
        );
    }

    /// **Each button answers its own press.** The arm behind them re-derived
    /// the painter's layout — "must match `render_confirm_dialog`" — to work
    /// out which one a cell was on.
    #[test]
    fn each_button_answers_its_own_press() {
        for i in 0..3 {
            let mut ui = with_dialog(Dialog::Confirm(choice(2, 0, None)), 200, 60);
            let r = ui.rect_of(ui.find_by_key(&button_key(i)).expect("a button"));
            let got = facts(ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(r.x + 1, r.y),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )));
            assert!(
                got.contains(&UiFact::SettingsDialog(Target::Confirm(i))),
                "button {i}: {got:?}"
            );
        }
    }

    /// The reset prompt's two say `Reset`, not `Confirm` — the same buttons,
    /// a different question.
    #[test]
    fn the_reset_prompts_buttons_are_its_own() {
        let mut c = choice(1, 0, None);
        c.buttons = vec!["Reset".into(), "Cancel".into()];
        let mut ui = with_dialog(Dialog::Reset(c), 200, 60);
        let r = ui.rect_of(ui.find_by_key(&button_key(0)).expect("reset"));
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(r.x + 1, r.y),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        assert!(
            got.contains(&UiFact::SettingsDialog(Target::Reset(0))),
            "{got:?}"
        );
    }

    /// The buttons are centred as a group, which is what summing their widths
    /// and dividing did — said as two flexible gaps.
    #[test]
    fn the_buttons_are_centred_as_a_group() {
        let ui = with_dialog(Dialog::Confirm(choice(2, 0, None)), 200, 60);
        let d = ui.rect_of(ui.find_by_key(&dialog_key()).expect("the dialog"));
        let first = ui.rect_of(ui.find_by_key(&button_key(0)).expect("first"));
        let last = ui.rect_of(ui.find_by_key(&button_key(2)).expect("last"));
        let left = first.x - d.x;
        let right = (d.x + d.w as i32) - (last.x + last.w as i32);
        assert!(
            (left - right).abs() <= 3,
            "left {left} right {right} in a dialog {} wide",
            d.w
        );
    }

    /// **Nothing behind it is interactive**, which is what dimming the modal
    /// and swallowing every event meant.
    #[test]
    fn a_press_on_the_backdrop_does_nothing() {
        let mut ui = with_dialog(Dialog::Confirm(choice(2, 0, None)), 200, 60);
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(1, 1),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        assert!(
            !got.iter().any(|f| matches!(f, UiFact::SettingsDialog(_))),
            "{got:?}"
        );
    }

    /// The help overlay lists its shortcuts, and scrolls when the box is too
    /// short for all fifteen lines.
    #[test]
    fn the_help_overlay_lists_its_shortcuts() {
        let help = || Dialog::Help {
            title: "Keyboard Shortcuts".into(),
            lines: (0..15)
                .map(|i| HelpLine {
                    key: format!("k{i}"),
                    desc: format!("does {i}"),
                    heading: i % 5 == 0,
                })
                .collect(),
        };
        let ui = with_dialog(help(), 200, 60);
        let painted: Vec<String> = ui
            .spec()
            .layers()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => {
                    Some(l.iter().map(|s| s.to_string()).collect::<Vec<_>>())
                }
                _ => None,
            })
            .flatten()
            .collect();
        assert!(painted.iter().any(|r| r.contains("does 1")), "{painted:?}");
    }

    fn grave(selected: usize) -> Destructive {
        Destructive {
            title: "Delete \"rust\"?".into(),
            message: "This will permanently remove \"rust\".".into(),
            buttons: vec!["Cancel".into(), "Delete".into()],
            selected,
            destructive: 1,
            help: "Tab/←→: Select".into(),
            grave: true,
            width: 60,
        }
    }

    /// **The two entry prompts answer a press**, which they never did: the
    /// painter drew them and only the keyboard replied, in a dialog where
    /// every other button is clickable.
    #[test]
    fn the_entry_prompts_buttons_answer_a_press() {
        for (i, want) in [(0, Target::EntryDelete(0)), (1, Target::EntryDelete(1))] {
            let mut ui = with_dialog(Dialog::EntryDelete(grave(0)), 200, 60);
            let r = ui.rect_of(ui.find_by_key(&button_key(i)).expect("a button"));
            let got = facts(ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(r.x + 1, r.y),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )));
            assert!(got.contains(&UiFact::SettingsDialog(want)), "{i}: {got:?}");
        }
    }

    /// The delete prompt is sixty wide and the discard prompt fifty — the
    /// painter's two numbers, and the only thing that differed between them
    /// besides the words.
    #[test]
    fn the_two_entry_prompts_keep_their_widths() {
        let ui = with_dialog(Dialog::EntryDelete(grave(0)), 200, 60);
        assert_eq!(ui.rect_of(ui.find_by_key(&dialog_key()).unwrap()).w, 60);
        let mut d = grave(0);
        d.width = 50;
        d.grave = false;
        let ui = with_dialog(Dialog::EntryDiscard(d), 200, 60);
        assert_eq!(ui.rect_of(ui.find_by_key(&dialog_key()).unwrap()).w, 50);
    }

    /// **The search row is where the painter put it**: one row of border, then
    /// the row, then a blank gap before the body.
    #[test]
    fn the_search_row_is_the_first_row_inside_the_border() {
        let ui = laid_out(200, 60, None);
        let b = ui.rect_of(ui.find_by_key(&key()).expect("the box"));
        let s = ui.rect_of(ui.find_by_key(&search_key()).expect("the search row"));
        assert_eq!(s.y, b.y + 1, "inside the border");
        assert_eq!(s.h, 1);
    }

    /// **The live query is a node, through the adapter a plugin's field goes
    /// through.** It was already a `WidgetSpec::Text` rendered by the text
    /// projection; what changed is that the tree lays it out.
    #[test]
    fn an_active_search_paints_its_query_and_its_count() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                title_notch: Default::default(),
                settings: Some(searching("theme")),
                menu_bar: false,
                status_bar: false,
                ..Frame::default()
            }),
            Size::new(200, 60),
        );
        let painted: Vec<String> = ui
            .spec()
            .layers()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => {
                    Some(l.iter().map(|s| s.to_string()).collect::<Vec<_>>())
                }
                _ => None,
            })
            .flatten()
            .collect();
        assert!(painted.iter().any(|r| r.contains("theme")), "{painted:?}");
        assert!(
            painted.iter().any(|r| r.contains("(3 results)")),
            "the count rides after the field: {painted:?}"
        );
    }

    /// **The body band's slack is the box's.** A press on a row of the body
    /// that no card occupies is swallowed by the dialog rather than reaching
    /// the buffer behind it.
    #[test]
    fn a_press_on_the_body_stops_at_the_box() {
        let mut ui = laid_out(200, 60, None);
        let b = ui.rect_of(ui.find_by_key(&key()).expect("the box"));
        let got = ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(b.x + 10, b.y + 10),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ));
        assert!(got.claimed, "the dialog takes it");
        assert!(facts(got).is_empty(), "and no slot answers");
    }

    /// **The footer's five buttons sit where the painter put them**: `[ Edit ]`
    /// flush left, the rest flush right, on the second-to-last row.
    #[test]
    fn the_footer_buttons_are_left_and_right_aligned() {
        let ui = laid_out(200, 60, None);
        let b = ui.rect_of(ui.find_by_key(&key()).expect("the box"));
        let at = |x: Button| ui.rect_of(ui.find_by_key(&footer_key(x)).expect("a button"));
        let edit = at(Button::Edit);
        let cancel = at(Button::Cancel);
        assert_eq!(edit.y, b.y + b.h as i32 - 2, "the row above the border");
        assert_eq!(cancel.y, edit.y, "all on one row");
        assert_eq!(edit.x, b.x + 1, "flush left inside the border");
        assert_eq!(
            cancel.x + cancel.w as i32,
            b.x + b.w as i32 - 1,
            "and Cancel flush right"
        );
        assert!(at(Button::Save).x < cancel.x, "Save before Cancel");
        assert!(at(Button::Reset).x < at(Button::Save).x);
        assert!(at(Button::Layer).x < at(Button::Reset).x);
    }

    /// **Which buttons fit is a rule, and it drops them in order.** The
    /// painter summed the widths and hid Edit, then Layer, then Reset as the
    /// room ran out; Save and Cancel are the two that always stay.
    ///
    /// The room runs out because the *labels* are long, not because the box
    /// is small: a box narrow enough to squeeze five English labels is
    /// already under [`NARROW_BELOW`], where the footer stacks and drops
    /// nothing. What this rule is actually for is a locale whose five labels
    /// do not fit a box that is otherwise comfortably wide, so that is what
    /// it is measured against.
    #[test]
    fn a_narrow_footer_drops_its_buttons_in_order() {
        // 66 wide leaves 64 inside the border, which is enough for everything.
        let wide = laid_out(74, 60, None);
        assert!(wide.find_by_key(&footer_key(Button::Edit)).is_some());
        // The same box, with labels a translator might land on.
        let mut c = chrome();
        if let Some(f) = c.footer.as_mut() {
            f.edit = "[ Bearbeiten ]".into();
            f.layer = "[ Benutzerebene ]".into();
            f.reset = "[ Zurücksetzen ]".into();
            f.save = "[ Speichern ]".into();
            f.cancel = "[ Abbrechen ]".into();
        }
        let tight = with_chrome(c, 74, 60, None);
        assert!(
            tight.find_by_key(&footer_key(Button::Save)).is_some()
                && tight.find_by_key(&footer_key(Button::Cancel)).is_some(),
            "these two always stay"
        );
        assert!(
            tight.find_by_key(&footer_key(Button::Edit)).is_none(),
            "Edit is the first to go"
        );
        assert!(
            tight.find_by_key(&footer_key(Button::Layer)).is_none(),
            "then Layer"
        );
    }

    /// Each answers its own press, and reports its own hover — five rectangles
    /// the painter filed for `SettingsLayout::hit_test`.
    #[test]
    fn each_footer_button_answers_its_own_press() {
        for b in [
            Button::Edit,
            Button::Layer,
            Button::Reset,
            Button::Save,
            Button::Cancel,
        ] {
            let mut ui = laid_out(200, 60, None);
            let r = ui.rect_of(ui.find_by_key(&footer_key(b)).expect("a button"));
            let got = facts(ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(r.x + 1, r.y),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )));
            assert!(got.contains(&UiFact::SettingsButton(b)), "{b:?}: {got:?}");
        }
    }

    /// The key hints ride between `[ Edit ]` and the right-hand group, with
    /// the key reverse-videoed — `Key:Action`, split on the double space.
    #[test]
    fn the_footer_shows_its_key_hints() {
        let ui = laid_out(200, 60, None);
        let painted: Vec<String> = ui
            .spec()
            .layers()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => {
                    Some(l.iter().map(|s| s.to_string()).collect::<Vec<_>>())
                }
                _ => None,
            })
            .flatten()
            .collect();
        assert!(painted.iter().any(|r| r.contains("Enter")), "{painted:?}");
        assert!(painted.iter().any(|r| r.contains("Edit")), "{painted:?}");
    }
}
