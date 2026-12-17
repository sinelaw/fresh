//! Popups, as descriptions.
//!
//! The parity ledger this surface was migrated against is folded into
//! `docs/internal/retained-mode-ui.md` "Where each surface lives", "Decisions that stand". This module starts where the surface is most obviously a
//! restatement: **placement**.
//!
//! `Popup::calculate_area` is six strategies, each of which ends by clamping to
//! the area's absolute edges:
//!
//! ```text
//!   let right  = area.x + area.width;
//!   let x      = if cursor_x + width > right { right - width } else { cursor_x }
//!                   .max(area.x);
//! ```
//!
//! written out six times, plus — for `BelowCursor` — thirteen lines of "not
//! enough space below, put above". Those are `Fit::CLAMP` and `Fit::FLIP`, and
//! the strategies themselves are `Anchor` plus `Place`:
//!
//! ```text
//!   AtCursor              -> Anchor::Point(caret)  + Place::Over
//!   BelowCursor           -> Anchor::Point(caret)  + Place::Below + FLIP
//!   AboveCursor           -> Anchor::Point(caret)  + Place::Above
//!   Fixed { x, y }        -> Anchor::Point(x, y)   + Place::Over
//!   Centered              -> Anchor::Screen(Center)
//!   CenteredOverlay       -> Anchor::Screen(Center) + Sizing::Pct
//!   BottomRight           -> Anchor::Screen(End)
//!   AboveStatusBarAt      -> Anchor::Node(status segment) + Place::Above
//! ```
//!
//! The last one is the ledger's finding A: it looks like it needs an anchor
//! that is a node on one axis and a point on the other, and it does not. The
//! status bar is migrated and its elements are keyed, so the popup hangs off
//! *the segment that opened it* — which is what the feature means.

use std::rc::Rc;

use fresh_ui::widgets::RowState;
use fresh_ui::{col, row, Align, Anchor, Elide, Fit, Key, Node, Place, Run, Sizing};

use crate::app::shell_host::shell_theme::{pair, Attrs, Ink, Paint};
use crate::view::popup::{PopupContent, PopupListItem, PopupPosition};

use super::msg::{PopupKey, UiFact, UiMsg};

/// The caret's screen position, when the frame has one.
///
/// `calculate_area` falls back to the middle of the area when it does not,
/// which is a rule about the *anchor* rather than about the popup, so it is
/// stated here rather than inside each strategy.
pub type Caret = Option<(u16, u16)>;

/// Which point in the buffer a cursor-anchored popup hangs off.
///
/// Two, not one: a completion list lines up with the start of the word being
/// completed, so its column is the word's and its row is the caret's, while
/// everything else uses the caret itself. `render_buffer_popups` chose between
/// them with an `if` on the popup's kind and then passed a pair of numbers;
/// naming the two points instead is what lets the description say *which* one
/// without knowing where either is.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum CaretAnchor {
    /// The text caret.
    Caret,
    /// The start of the word a completion popup is completing.
    CompletionWord,
}

impl CaretAnchor {
    /// What a popup of this kind hangs off.
    pub fn for_kind(kind: crate::view::popup::PopupKind) -> CaretAnchor {
        match kind {
            crate::view::popup::PopupKind::Completion => CaretAnchor::CompletionWord,
            _ => CaretAnchor::Caret,
        }
    }

    /// The key the tree knows it by, and the host publishes against.
    pub fn key(self) -> Key {
        Key::Pair(
            "caret".into(),
            match self {
                CaretAnchor::Caret => 0,
                CaretAnchor::CompletionWord => 1,
            },
        )
    }
}

/// Where a popup goes, as a layer's anchor and placement.
///
/// Returns the layer with its geometry set and no child; the caller adds the
/// content. Split out because placement is the half of this surface that is
/// pure restatement, and it is worth being able to test it against
/// `calculate_area` on its own.
pub fn placed(position: &PopupPosition, at: CaretAnchor) -> Node<UiMsg> {
    let l = fresh_ui::layer();
    // Both cursor-relative families and `Fixed` clamp; the screen-anchored ones
    // cannot fall outside a frame they are measured against.
    //
    // **The caret is named, not measured.** It lives inside the buffer's host
    // leaf, so the tree cannot find it and the description must not carry its
    // coordinates — the buffer publishes a rectangle for this key once it knows
    // (`Ui::set_host_anchor`), and the layer resolves against it. The published
    // rectangle is one cell, which is the whole of the old `Anchor::Cell`
    // distinction: below the caret is the row *after* it, not its own row.
    let caret_cell = || Anchor::Node(at.key());
    let caret_at = caret_cell;
    match position {
        PopupPosition::AtCursor => l.anchor(caret_at()).place(Place::Over).fit(Fit::CLAMP),
        // "Not enough space below, put above" — thirteen lines that `Fit::FLIP`
        // is the name of, against the caret's cell.
        PopupPosition::BelowCursor => l
            .anchor(caret_cell())
            .place(Place::Below)
            .fit(Fit::FLIP.or(Fit::CLAMP)),
        PopupPosition::AboveCursor => l.anchor(caret_cell()).place(Place::Above).fit(Fit::CLAMP),
        PopupPosition::Fixed { x, y } => l
            .anchor(Anchor::Point(*x, *y))
            .place(Place::Over)
            .fit(Fit::CLAMP),
        PopupPosition::Centered | PopupPosition::CenteredOverlay { .. } => {
            l.anchor(Anchor::Screen(Align::Center)).place(Place::Over)
        }
        // Above the status bar, flush with its right edge. The painter's `y`
        // is `height - popup_height - 2`, and the 2 is "leave room for the
        // status bar" — a guess at the bar's position rather than a reference
        // to it, and wrong by a row whenever the prompt line's visibility
        // moves the bar. Naming the bar is both simpler and correct; the
        // right edge is `align_to_anchor(End)`.
        PopupPosition::BottomRight => l
            .anchor(Anchor::Node(super::frame::region_key(
                super::frame::HostRegion::StatusBar,
            )))
            .place(Place::Above)
            .align_to_anchor(Align::End)
            .fit(Fit::CLAMP),
        // The segment that opened it. See the module docs and the ledger's
        // finding A.
        //
        // **Confined to the area left of the editor's scrollbar.** Clamping to
        // the frame puts this popup's right border on the scrollbar's column —
        // `calculate_area` reserved it with a `saturating_sub(1)` and a comment
        // saying why. Naming the region says the same thing without the
        // arithmetic, and it is the only strategy that reserves anything, so it
        // is the only one that names it.
        PopupPosition::AboveStatusBarAt(id) => l
            .anchor(Anchor::Node(super::status_bar::clickable_key(*id)))
            .place(Place::Above)
            .within(clear_of_scrollbar_key())
            .fit(Fit::FLIP.or(Fit::CLAMP)),
    }
}

/// One popup's geometry, as the shell states it.
///
/// **The size is the popup's own answer, not the tree's — for now.** Placement
/// and measurement are two different migrations and this is the first of them:
/// `calculate_area`'s six strategies become an `Anchor` and a `Place`, while
/// `content_height` keeps computing how tall the box is. Measuring in the tree
/// means the content nodes have to be *in* the tree, which is the step where
/// the painter stops painting — and doing both at once would leave a
/// disagreement with nowhere to localise it.
#[derive(Clone, Debug, PartialEq)]
pub struct Placed {
    pub position: PopupPosition,
    /// Which buffer point the cursor-anchored strategies hang off. The
    /// screen-anchored ones never look at it.
    pub at: CaretAnchor,
    /// What the popup asks to occupy, in cells: `(width, height)`.
    pub size: (u16, u16),
    /// What it shows.
    pub body: Body,
    /// Whether a pointer landing outside it dismisses it — a hover popup or
    /// signature help, as against an action popup that waits to be answered.
    pub transient: bool,
    /// The keyboard, when this is the popup holding it. At most one popup on
    /// screen does — `popups_capture_keys`'s rule, stated where the popup is
    /// described rather than re-derived by a walk.
    pub keys: Option<Keys>,
    /// A notice: a plugin's action popup that came up by itself, without the
    /// keyboard (`showActionPopup` with `focus: false`), such as the Markdown
    /// renderers' trust and install notices. See [`is_notice`].
    pub notice: bool,
}

/// The keyboard one popup owns.
///
/// **Which key means which step is not here.** The keymap answers that: its
/// `popup` and `completion` bindings ride down as `bound` and are declared on
/// the popup itself, which is the difference between a binding that works and
/// one a capture-all handler in front of it swallows. What the *kind* decides
/// is which steps exist at all — a hover pane scrolls where a list selects,
/// and a completion list filters where an action list picks.
#[derive(Clone, Debug, PartialEq)]
pub struct Keys {
    pub kind: crate::view::popup::PopupKind,
    /// The keymap's bindings for this surface, as the editor actions they
    /// name. `completion_accept` and `popup_cancel` are actions rather than
    /// intents because that is what they are — the popup runs them through
    /// the same `handle_action` every other binding goes through.
    pub bound: Vec<(fresh_ui::KeyPress, crate::input::keybindings::Action)>,
}

/// Which keymap section a popup of this kind reads, and which of that
/// section's actions are the popup's own.
///
/// **One section per kind, and only the actions that section is for.** The
/// `popup` section binds Enter to `popup_confirm`; a completion list must
/// never see that binding, because Enter there means "close this and insert a
/// newline" and the newline is the buffer's — which is the whole reason
/// [`keyboard`] declares no `Confirm` intent on it. Letting the `popup`
/// section ride down alongside `completion` put the confirm back in through
/// the side door, and Enter accepted the selected row again.
///
/// `router::completion_popup_action` said the same thing and said it in its
/// doc: "only `CompletionAccept` and `CompletionDismiss` are recognised here
/// — every other key falls through to the popup's own handler".
pub fn key_section(
    kind: crate::view::popup::PopupKind,
) -> (
    crate::input::keybindings::KeyContext,
    &'static [crate::input::keybindings::Action],
) {
    use crate::input::keybindings::{Action, KeyContext};
    use crate::view::popup::PopupKind as PK;
    match kind {
        PK::Completion => (
            KeyContext::Completion,
            &[Action::CompletionAccept, Action::CompletionDismiss],
        ),
        _ => (
            KeyContext::Popup,
            &[
                Action::PopupConfirm,
                Action::PopupCancel,
                Action::PopupFocus,
            ],
        ),
    }
}

/// A popup's content, as the shell describes it.
#[derive(Clone, Debug, PartialEq)]
pub struct Body {
    /// Drawn into the top border. `render_title` already resolved it.
    pub title: Option<String>,
    /// A line of muted text above the content, and a blank one after it.
    pub description: Option<String>,
    pub content: PopupContent,
    pub bordered: bool,
    /// Whether the `[×]` shows. The workspace-trust prompt is a forced choice
    /// with no dismiss, so it has none.
    pub dismissible: bool,
    /// The hint appended to the selected row of a list.
    pub selected_hint: Option<String>,
    /// The popup's page handle: a list records the window its layout gave
    /// it here.
    pub pager: Rc<fresh_ui::behavior::Pager>,
}

/// The region a popup may occupy when it must leave the editor's vertical
/// scrollbar alone: the frame, less its rightmost column.
///
/// Published by the editor rather than found in the tree, because the split's
/// scrollbar is not in the tree yet — it is painted by `render_content`, which
/// is the last thing to migrate. When the split grid becomes a subtree the
/// region is an ordinary element and this key finds it instead, with nothing
/// here changing.
pub fn clear_of_scrollbar_key() -> Key {
    Key::Str("popup_area_clear_of_scrollbar".into())
}

/// A list row's key: its item's id, so a row is the same row wherever a
/// re-filter moves it.
pub fn item_key(id: &str) -> Key {
    Key::Str(format!("popup_item:{id}").into())
}

/// The key a placed popup carries, by its index in paint order.
pub fn popup_key(i: usize) -> Key {
    Key::Pair("popup".into(), i as u64)
}

/// The key a placed popup's *content slot* carries — inside the frame, past
/// the description, which is the rectangle the rows are laid out in.
///
/// The editor used to derive this rectangle from the popup's outer rect by
/// hand, in two copy-pasted blocks: add one for a border, add the
/// description's height, take two off the width. It is a node, so it is a
/// read. See [`inner_rects_of`].
pub fn popup_content_key(i: usize) -> Key {
    Key::Pair("popup_content".into(), i as u64)
}

/// The key of a popup's keyboard seam — the focusable that holds focus
/// while the popup owns the keyboard — which names the popup's key
/// section: `frame::key_context_of` reads `KeyContext::Completion` or
/// `KeyContext::Popup` off it.
pub fn keys_key(kind: crate::view::popup::PopupKind) -> Key {
    Key::Str(
        match kind {
            crate::view::popup::PopupKind::Completion => "keys:completion",
            _ => "keys:popup",
        }
        .into(),
    )
}

/// The popups as layers, each holding its body.
///
/// The doc here used to say the layer "occupies its rectangle and paints
/// nothing", which was true for one commit: a layer is in the overlay band, so
/// while the painter still owned the surface anything the layer drew landed on
/// top of it and erased it. The painter is gone and the body is the layer's
/// child, so the layer paints the popup outright.
///
/// Only the popups `which` picks, each keyed by its place among all of them,
/// so a frame can declare some of them under the prompt and the rest over it.
pub fn placed_layers_where(ps: &[Placed], which: impl Fn(&Placed) -> bool) -> Vec<Node<UiMsg>> {
    ps.iter()
        .enumerate()
        .filter(|(_, p)| which(p))
        .map(|(i, p)| {
            let mut l = placed(&p.position, p.at).key(popup_key(i));
            if p.transient {
                // **Dismissed by a press outside, and the press goes on.**
                // The guards this replaces returned `PassAfter` for exactly
                // this reason: clicking into the buffer while a tooltip is up
                // hides it *and* moves the caret. Spending the press would
                // charge the user a click to get rid of a tooltip.
                l = l
                    .dismiss(fresh_ui::Dismiss::OUTSIDE_POINTER.passing_through())
                    .on_dismiss(|_| UiMsg::Ui(UiFact::PopupDismissTransient));
            }
            let content = body(&p.body, i)
                .w(Sizing::Cells(p.size.0))
                .h(Sizing::Cells(p.size.1));
            match &p.keys {
                None => l.child(content),
                Some(k) => keyboard(l, content, k),
            }
        })
        .collect()
}

/// Whether `p` is a notice (a plugin's action popup that came up without
/// the keyboard and has not been given it). A notice waits under the prompt:
/// a palette opened over it is not covered by it.
pub fn is_notice(p: &Placed) -> bool {
    p.notice && p.keys.is_none()
}

/// The open popup's keyboard, declared on its layer.
///
/// **Four files of key matching become three properties.** `try_handle_shared`
/// answered Esc, PageUp/PageDown, Home/End and Ctrl+C in front of every kind;
/// `handle_action_input`, `handle_hover_input` and
/// `handle_completion_input_with_popup` then answered their own, each ending
/// in a default that said what an unhandled key does. The default is the
/// layer's `Dismiss`, the steps are `Intent`s, and the few keys that are not
/// intents — the number keys, a filter character, Ctrl+Space — are the one
/// raw listener left.
fn keyboard(l: Node<UiMsg>, content: Node<UiMsg>, k: &Keys) -> Node<UiMsg> {
    use crate::view::popup::PopupKind as PK;
    use fresh_ui::{Dismiss, Intent, KeyCode, Modality, Mods};

    let step = |s: PopupKey| move |_: &fresh_ui::Event| UiMsg::Ui(UiFact::PopupKey(s));
    let mut f = fresh_ui::focusable(content)
        .key(keys_key(k.kind))
        .autofocus();

    // Shared by every kind, in front of all four handlers as it always was.
    f = f
        .action(Intent::Cancel, step(PopupKey::Close))
        .action(Intent::PageUp, step(PopupKey::PageUp))
        .action(Intent::PageDown, step(PopupKey::PageDown))
        .action(Intent::Home, step(PopupKey::First))
        .action(Intent::End, step(PopupKey::Last));

    // What Up and Down mean is the one thing the kind really decides: a
    // read-only pane has no selection to move, so it moves its window.
    let (up, down) = match k.kind {
        PK::Hover => (PopupKey::ScrollUp, PopupKey::ScrollDown),
        _ => (PopupKey::Prev, PopupKey::Next),
    };
    f = f
        .action(Intent::Up, step(up))
        .action(Intent::Down, step(down));

    match k.kind {
        // A list waits to be answered: Enter takes the row, Tab and Shift+Tab
        // walk it, the number keys take one outright, and everything else
        // stays inside — which is `Modality::Keyboard` on the layer below.
        PK::Action | PK::List | PK::Text => {
            f = f
                .action(Intent::Confirm, step(PopupKey::Confirm))
                .action(Intent::Next, step(PopupKey::Next))
                .action(Intent::Prev, step(PopupKey::Prev));
        }
        // A hover pane is read-only, so Enter is just another way to be done
        // with it. Every key it has no use for dismisses it, which is the
        // layer's property below.
        PK::Hover => f = f.action(Intent::Confirm, step(PopupKey::Close)),
        // **A completion list declares no `Confirm`, deliberately.** Enter
        // there means "close this and insert a newline" — the popup is not in
        // the way of the keystroke, so it must not take it. With no action
        // bound, Enter reaches the layer's dismissal below, which closes the
        // list and hands the key on to the editor (`PopupKey::Through`).
        PK::Completion => {}
    }

    // The keys that are not intents. One raw listener rather than a match arm
    // per kind, because what each of them does is the same wherever it works.
    let kind = k.kind;
    f = f.on_key(move |e: &fresh_ui::Event| {
        let key = e.key?;
        let plain = key.mods == Mods::NONE;
        let msg = |s: PopupKey| {
            e.stop();
            Some(UiMsg::Ui(UiFact::PopupKey(s)))
        };
        match key.code {
            // Copy what is selected, wherever there is a selection.
            KeyCode::Char('c') if key.mods == Mods::CTRL => msg(PopupKey::Copy),
            // A list's number keys take a row outright.
            KeyCode::Char(c @ '1'..='9')
                if plain && matches!(kind, PK::Action | PK::List | PK::Text) =>
            {
                msg(PopupKey::Pick(c as usize - '1' as usize))
            }
            // The completion list's filter. Word characters only — anything
            // else is a key the popup is not in the way of, and falls to the
            // pass-through dismissal.
            KeyCode::Char(' ') if key.mods == Mods::CTRL && kind == PK::Completion => {
                msg(PopupKey::Close)
            }
            KeyCode::Char(c)
                if kind == PK::Completion
                    && (plain || key.mods == Mods::SHIFT)
                    && (c.is_alphanumeric() || c == '_') =>
            {
                msg(PopupKey::TypeChar(c))
            }
            // Shift+Backspace is plain Backspace here: an accidentally-held
            // Shift must not throw the popup away mid-word.
            KeyCode::Backspace if kind == PK::Completion && (plain || key.mods == Mods::SHIFT) => {
                msg(PopupKey::Backspace)
            }
            _ => None,
        }
    });

    // The keymap's own bindings, declared on the popup so nothing in front of
    // it can swallow them.
    for (key, action) in &k.bound {
        let (a, key) = (action.clone(), *key);
        f = f.on_key(move |e: &fresh_ui::Event| {
            (e.key? == key).then(|| {
                e.stop();
                UiMsg::from(a.clone())
            })
        });
    }

    // **The popup holding the keyboard owns it**, whatever its kind: it is
    // marked focused, which is what `popups_capture_keys` means, and a layer
    // that owns the keyboard is where focus goes when it opens. What differs
    // is only what an unhandled key *does* — and that is the layer's
    // `Dismiss`, which is asked before the modal claim precisely so a layer
    // can step out of the way of one.
    let l = l.modality(Modality::Keyboard);
    let gone = Dismiss {
        any_key: true,
        ..Dismiss::default()
    };
    match k.kind {
        // Nothing leaves a list that is waiting to be answered.
        PK::Action | PK::List | PK::Text => l.child(f),
        // A hover pane goes away on any key it did not use, and the key is
        // spent doing it — the pane was in the way.
        PK::Hover => l
            .dismiss(gone)
            .on_dismiss(|_| UiMsg::Ui(UiFact::PopupKey(PopupKey::Close)))
            .child(f),
        // A completion list goes away too, and the key goes on to the
        // editor: the user was typing at the buffer, not at the popup, so
        // the popup was never in the way of the keystroke. Handed on as a
        // step rather than left unclaimed: the tree is the whole keyboard,
        // and a key it declines everywhere is nobody's (design §3.7.5).
        PK::Completion => l
            .dismiss(gone)
            .on_dismiss(|_| UiMsg::Ui(UiFact::PopupKey(PopupKey::Through)))
            .child(f),
    }
}

/// A popup: its ring, its ground, the strip on its top border, and its content.
///
/// The strip is the library's own answer to a title on a border — "an overlay
/// strip carrying a title", transparent to the pointer except where the close
/// button is. `Block::title` put the text *in* the ring and a second
/// `Paragraph` put `[×]` over it three cells from the right; both are one row
/// stacked over the frame, and the row says where each sits instead of two
/// widgets each computing an `x`.
pub fn body(b: &Body, i: usize) -> Node<UiMsg> {
    // **The content fills the popup, and says so.** It is a flex child under
    // the description, and flex divides what is *left* — so a column that
    // asked only for its natural height gave it nothing to divide (rule L15)
    // and the popup came out empty inside its own frame.
    //
    // It carries [`popup_content_key`], because where it lands is the answer
    // the web's projection wants and layout is what settles it.
    let inner = col().h(Sizing::Flex(1)).children([
        match &b.description {
            Some(d) => description(d),
            None => col().h(Sizing::Cells(0)),
        },
        content(&b.content, b.selected_hint.as_deref(), &b.pager)
            .flex(1)
            .key(popup_content_key(i)),
    ]);
    // Absorbing *inside* the frame, not around the whole thing: the stacked
    // paths are tried in order and the first that claims ends it, so an absorb
    // on the outside would catch the title strip's own path — which does not
    // reach the content — before the content's path was ever offered.
    let framed = absorb(frame(b.bordered, inner));
    // Only a bordered popup has a border to write on.
    match b.bordered {
        false => framed,
        true => fresh_ui::stack().children([framed, border_strip(b)]),
    }
}

/// A press inside the popup that nothing else claimed dies here.
///
/// The rows, the close button and the text claim their own; this is the
/// padding, the border and the description — everywhere a press means nothing,
/// and where letting it through would put the caret in the buffer underneath or
/// word-select through it on a double click. `chrome:popups` was a rectangle
/// carrying `pointer_opaque` for the same purpose, which is the tree property
/// this is.
pub(super) fn absorb(n: Node<UiMsg>) -> Node<UiMsg> {
    fresh_ui::gesture(n).on(
        fresh_ui::GestureKind::Press,
        Rc::new(|e: &fresh_ui::Event| {
            e.stop();
            None
        }),
    )
}

/// The top border's overlay: the title where `Block::title` put it, and the
/// close button where the painter's `area.width - 4` put it.
fn border_strip(b: &Body) -> Node<UiMsg> {
    let ring = pair("ui.popup_border_fg", "ui.popup_bg");
    // Decoration, every cell of it but the close button — and each cell has to
    // say so itself: the hit walk stops at the first child that blocks, so one
    // opaque title glyph hides the whole frame behind the strip and a click on
    // the title falls past the popup into the buffer.
    let decoration = |n: Node<UiMsg>| n.pointer_mode(fresh_ui::PointerMode::Transparent);
    let mut cells: Vec<Node<UiMsg>> = vec![
        // `Block::title` starts one cell in from the corner.
        decoration(row().w(Sizing::Cells(1))),
        decoration(match &b.title {
            Some(t) => fresh_ui::text(t.clone()).theme(ring.clone()),
            None => row().w(Sizing::Cells(0)),
        }),
        decoration(row().flex(1)),
    ];
    if b.dismissible {
        cells.push(
            fresh_ui::gesture(fresh_ui::text("[×]").theme(ring.clone()))
                .key(CLOSE_KEY.with(|k| k.clone()))
                .on(
                    fresh_ui::GestureKind::Press,
                    Rc::new(|ev: &fresh_ui::Event| {
                        if ev.button != fresh_ui::MouseButton::Left {
                            return None;
                        }
                        ev.stop();
                        Some(UiMsg::Action(
                            crate::input::keybindings::Action::PopupCancel,
                        ))
                    }),
                ),
        );
        // The painter left the last column clear.
        cells.push(decoration(row().w(Sizing::Cells(1))));
    }
    // **Transparent all the way down, container included.** The strip lies
    // over the whole popup so its one row can sit on the top border, and the
    // hit walk stops at the first child that blocks — so an opaque container
    // here hides the content behind it entirely: no wheel, no row clicks, no
    // scrollbar. Every node of the strip but the close button is decoration.
    col()
        .pointer_mode(fresh_ui::PointerMode::Transparent)
        .children([
            row()
                .h(Sizing::Cells(1))
                .pointer_mode(fresh_ui::PointerMode::Transparent)
                .children(cells),
            row()
                .flex(1)
                // Inert, not transparent: below the title row the strip is not
                // there at all, so a press over the content produces one path
                // rather than two and the content is plainly what answers it.
                .pointer_mode(fresh_ui::PointerMode::Ignore),
        ])
}

thread_local! {
    static CLOSE_KEY: Key = Key::Str("popup_close".into());
}

/// Where the tree put each popup, in the order they were declared.
///
/// The partner of [`super::frame::regions_of`]. A popup whose layer is missing
/// reports an empty rectangle rather than being absent, so the caller indexes
/// by the same position it built.
pub fn rects_of(ui: &fresh_ui::Ui<UiMsg>, n: usize) -> Vec<ratatui::layout::Rect> {
    (0..n)
        .map(|i| {
            let r = ui
                .find_by_key(&popup_key(i))
                .map(|id| ui.rect_of(id))
                .unwrap_or_default();
            ratatui::layout::Rect {
                x: r.x.max(0) as u16,
                y: r.y.max(0) as u16,
                width: r.w,
                height: r.h,
            }
        })
        .collect()
}

/// Where the tree put each popup's *content slot*, in declaration order.
///
/// The partner of [`rects_of`] for the rectangle inside the frame and below
/// the description — what the rows are laid out in, and what the web's
/// projection reports as the popup's content rect. Same convention: a popup
/// the tree did not place reports an empty rectangle rather than being absent.
pub fn inner_rects_of(ui: &fresh_ui::Ui<UiMsg>, n: usize) -> Vec<ratatui::layout::Rect> {
    (0..n)
        .map(|i| {
            let r = ui
                .find_by_key(&popup_content_key(i))
                .map(|id| ui.rect_of(id))
                .unwrap_or_default();
            ratatui::layout::Rect {
                x: r.x.max(0) as u16,
                y: r.y.max(0) as u16,
                width: r.w,
                height: r.h,
            }
        })
        .collect()
}

/// How far each popup's content has scrolled, in declaration order.
///
/// **A text popup's window is the tree's, not the popup's.** `Text` and
/// `Markdown` are drawn through a `viewport().scrollbar()` and
/// [`popup_content_key`] names *that* node, so the framework owns the offset
/// and moves it — `Popup::scroll_offset` is never written for those two and
/// reads 0 for the popup's whole life. A `List` is the other way round: its
/// content slot is a plain column, the popup owns the window, and the
/// selection moves it. So this answers `None` there, and the caller keeps
/// reading the popup's own field.
pub fn scroll_offsets_of(ui: &fresh_ui::Ui<UiMsg>, n: usize) -> Vec<Option<usize>> {
    (0..n)
        .map(|i| {
            ui.find_by_key(&popup_content_key(i))
                .and_then(|id| ui.window(id))
                .map(|w| w.y.max(0) as usize)
        })
        .collect()
}

/// A popup's frame: its ring and its ground.
pub fn frame(bordered: bool, body: Node<UiMsg>) -> Node<UiMsg> {
    let n = col()
        .theme(pair("ui.popup_border_fg", "ui.popup_bg"))
        .child(body);
    if bordered {
        n.border()
    } else {
        n
    }
}

/// The row of ink a popup's `description` occupies, plus the blank one after
/// it.
///
/// The painter word-wrapped it to `inner.width - 2`, drew each line into a
/// one-row rect of its own, and then adjusted a running `content_start_y` by
/// the line count — arithmetic whose only job was to put the content after it.
/// A `col()` puts the content after it.
fn description(text: &str) -> Node<UiMsg> {
    col().children([
        // The `- 2` the painter wrapped to was padding it then had to leave
        // room for by hand; `pad` states it and the wrap follows the width it
        // is given.
        fresh_ui::text(text)
            .wrap_hanging()
            .theme(pair("ui.help_separator_fg", "ui.popup_bg")),
        row().h(Sizing::Cells(1)),
    ])
}

/// One row of a `PopupContent::List`.
///
/// Every style here is the painter's, read off `render_with_hover` rather than
/// invented — `every_popup_theme_name_is_a_real_key` is the guard, the same one
/// the prompt's list carries after an earlier draft of *that* module used five
/// keys that exist nowhere.
fn list_row(item: &PopupListItem, row_theme: &str, hint: Option<&str>) -> Node<UiMsg> {
    // The row's ink, and the same ink with the muted foreground. A row whose
    // name is unreadable would have no ink to layer on, so it keeps its name
    // and the decorations below are simply not applied.
    let row_ink = Ink::parse(row_theme);
    let muted_ink = row_ink
        .clone()
        .map(|i| i.with_fg(Paint::key("ui.help_separator_fg")));
    let muted = muted_ink
        .as_ref()
        .map(Ink::to_string)
        .unwrap_or_else(|| row_theme.to_string());
    let mut cells: Vec<Node<UiMsg>> = Vec::new();
    if let Some(icon) = &item.icon {
        cells.push(fresh_ui::text(format!("{icon} ")).theme(row_theme));
    }
    // Leading whitespace is kept out of the underline: an indented row is a
    // nested one, and underlining its indent makes the link look ragged.
    let trimmed = item.text.trim_start();
    let indent = item.text.len() - trimmed.len();
    if indent > 0 {
        cells.push(fresh_ui::text(&item.text[..indent]).theme(row_theme));
    }
    // A row with a `data` payload acts on click, so it reads as a link; a
    // disabled one recedes and takes the muted foreground with it.
    let mut extra = Attrs::NONE;
    if item.data.is_some() && !item.disabled {
        extra = extra | Attrs::UNDERLINE;
    }
    let base = if item.disabled {
        extra = extra | Attrs::DIM;
        muted_ink.clone()
    } else {
        row_ink.clone()
    };
    let text_theme = base
        .map(|i| i.plus(extra).to_string())
        .unwrap_or_else(|| row_theme.to_string());
    cells.push(fresh_ui::text(trimmed).theme(text_theme).elide(Elide::Tail));
    if let Some(detail) = &item.detail {
        cells.push(fresh_ui::text(format!(" {detail}")).theme(muted.clone()));
    }
    // The gap that right-aligns the hint. The painter measured every span it
    // had emitted, subtracted, and emitted that many spaces — and skipped the
    // hint entirely when the sum did not fit. A flexible gap does both: it
    // takes what is left, and what is left is nothing when nothing is left.
    cells.push(row().flex(1).min_w(1));
    if let Some(h) = hint {
        cells.push(fresh_ui::text(format!("({h})")).theme(muted));
    }
    row().h(Sizing::Cells(1)).children(cells)
}

/// A popup's content, whichever kind it is.
///
/// One viewport around all three: the painter kept a `scroll_offset` on the
/// `Popup` and sliced by hand — `.skip(self.scroll_offset).take(height)` for
/// text, a `ListState` offset for a list — and decided separately whether a
/// scrollbar was needed by re-wrapping the content at a width that assumed one.
/// A viewport owns the window, and emits the bar exactly when the content
/// overflows.
pub fn content(
    c: &PopupContent,
    selected_hint: Option<&str>,
    pager: &Rc<fresh_ui::behavior::Pager>,
) -> Node<UiMsg> {
    match c {
        // A row per line, not one text node carrying newlines: a viewport
        // measures its child against the window, so a single node reports the
        // window's height and the content never overflows — no scrollbar, and
        // a wheel with nowhere to go. A column's natural height is the sum of
        // its children, which is what the window has to be compared against.
        // Each line still wraps on its own, so a long one takes the rows it
        // needs and the sum stays honest.
        PopupContent::Text(lines) => {
            fresh_ui::viewport(selectable(col().children(lines.iter().map(|l| {
                fresh_ui::text(l.clone())
                    .wrap_hanging()
                    .theme(pair("ui.popup_text_fg", "ui.popup_bg"))
            }))))
            .scrollbar()
        }
        PopupContent::Markdown(lines) => fresh_ui::viewport(selectable(
            col().children(
                lines
                    .iter()
                    .map(|l| fresh_ui::text_runs(styled_runs(l)).wrap_hanging()),
            ),
        ))
        .scrollbar(),
        PopupContent::List { items, selected } => {
            let rows: Rc<Vec<PopupListItem>> = Rc::new(items.clone());
            debug_assert!(
                fresh_core::api::first_duplicate_id(rows.iter().map(|r| r.id.as_str())).is_none(),
                "popup list ids must be unique: rows are keyed by them"
            );
            let for_row = rows.clone();
            let sel = *selected;
            let hint = selected_hint.map(str::to_string);
            // **Stateful, because the row paints its own cells.** Every cell
            // `list_row` builds carries an explicit foreground *and*
            // background, so the band `row_theme` stamps behind the row shows
            // through nowhere and a hovered row looked exactly like an
            // unhovered one. The painter this replaces read
            // `HoverTarget::PopupListItem` and gave the row `menu_hover_*`;
            // the state the widget already owns says the same thing, so the
            // row is built *from* it rather than having a band painted behind
            // it. Selection stays `i == sel` — the list is not focusable, so
            // its own selected row reads as `SelectedBlur`, and a popup's
            // selection is never muted.
            let list = fresh_ui::widgets::List::windowed_stateful(
                rows.len(),
                // By what the item is (`PopupListItem::id`), never by where
                // it is: a completion list re-filters under every keystroke,
                // and its rows must move rather than be rewritten.
                {
                    let rows = rows.clone();
                    move |i| item_key(&rows[i].id)
                },
                move |i, st| match for_row.get(i) {
                    Some(it) => list_row(
                        it,
                        &row_theme(i == sel, st == RowState::Hover),
                        (i == sel).then_some(hint.as_deref()).flatten(),
                    ),
                    None => row().h(Sizing::Cells(1)),
                },
            )
            .selected(sel)
            .scrollbar()
            // **The keyboard is the popup's, and the popup is not in this
            // tree.** Its selection is set here every frame and its keys —
            // Up, Down, Home, End, Tab to accept — are answered by
            // `dispatch_popup_keys`. A list in the focus ring would only be
            // somewhere for Tab to land, and Tab accepts a completion.
            .focusable(false)
            .row_theme(move |i, st| row_theme(i == sel, st == RowState::Hover))
            .on_select(|i| UiMsg::Ui(UiFact::PopupSelect(i)))
            .pager(pager.clone());
            col().child(fresh_ui::ComponentExt::node(list))
        }
    }
}

/// Text a press can land in, and a drag can sweep across.
///
/// Wrapped *inside* the viewport, so `Event::local` is already in the content's
/// coordinates: the row is the line, the column is the column, and the window's
/// offset never enters into it. That is the whole of what
/// `handle_click_buffer_popups` recovered by subtracting an inner rectangle's
/// origin and adding a stored `scroll_offset` back on.
///
/// The press captures the pointer, so a sweep that leaves the popup keeps
/// reporting positions relative to this node — which is what selecting by drag
/// means, and what `PointerGrab::PopupSelect` existed to arrange.
///
/// What a press *means* stays the host's, per the ledger's finding B: the
/// library says where selecting is meaningful and holds no selection model.
fn selectable(content: Node<UiMsg>) -> Node<UiMsg> {
    fn cell(e: &fresh_ui::Event) -> (usize, usize) {
        (e.local.y.max(0) as usize, e.local.x.max(0) as usize)
    }
    fresh_ui::gesture(content)
        .on(
            fresh_ui::GestureKind::Press,
            Rc::new(|e: &fresh_ui::Event| {
                if e.button != fresh_ui::MouseButton::Left {
                    return None;
                }
                e.capture_pointer();
                e.stop();
                let (line, col) = cell(e);
                Some(UiMsg::Ui(UiFact::PopupTextPress { line, col }))
            }),
        )
        .on(
            fresh_ui::GestureKind::Move,
            Rc::new(|e: &fresh_ui::Event| {
                let (line, col) = cell(e);
                Some(UiMsg::Ui(UiFact::PopupTextDrag { line, col }))
            }),
        )
}

/// The painter's row ladder, in the painter's own keys.
fn row_theme(selected: bool, hovered: bool) -> String {
    match (selected, hovered) {
        (true, _) => pair("ui.popup_selection_fg", "ui.popup_selection_bg"),
        (false, true) => pair("ui.menu_hover_fg", "ui.menu_hover_bg"),
        (false, false) => pair("ui.popup_text_fg", "ui.popup_bg"),
    }
}

/// A markdown line's spans, as runs.
///
/// **Literals, and honestly so.** A `StyledSpan` carries a ratatui `Style` —
/// the markdown renderer already chose the colours, and there is no theme key
/// behind them. `shell_theme::literal` writes each as the `#rrggbb` / `#i42` /
/// `#Name` form the grammar reads back, which loses nothing that exists:
/// `names()` reports `None` for such a half, and that is the true answer for a
/// colour nobody named. A span that sets only a foreground keeps the popup's
/// background, which is what a ratatui `Style` with one field set already
/// meant.
pub(super) fn styled_runs(line: &crate::view::markdown::StyledLine) -> Vec<Run> {
    line.spans
        .iter()
        .map(|s| {
            // The popup's own ink, with only what the span actually mentions
            // moved. A ratatui `Style` with one field set already meant "leave
            // the rest alone", and that is now what this says.
            let mut ink = Ink::keys("ui.popup_text_fg", "ui.popup_bg")
                .with_attrs(Attrs::from_modifier(s.style.add_modifier));
            if let Some(c) = s.style.fg {
                ink = ink.with_fg(Paint::Lit(c));
            }
            if let Some(c) = s.style.bg {
                ink = ink.with_bg(Paint::Lit(c));
            }
            Run::themed(s.text.clone(), ink.to_string())
        })
        .collect()
}

/// Every name this module can hand to `shell_theme`, for the guard test.
#[cfg(test)]
fn every_theme_name() -> Vec<String> {
    let mut out = vec![
        pair("ui.popup_border_fg", "ui.popup_bg"),
        pair("ui.help_separator_fg", "ui.popup_bg"),
    ];
    for sel in [false, true] {
        for hov in [false, true] {
            let t = row_theme(sel, hov);
            out.push(
                Ink::parse(&t)
                    .expect("a row ladder entry is readable")
                    .with_fg(Paint::key("ui.help_separator_fg"))
                    .to_string(),
            );
            out.push(t);
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use fresh_ui::{row, Size, Ui};

    const FRAME: (u16, u16) = (80, 24);

    /// Lay a popup of exactly `w`×`h` out at `position`, and report where it
    /// landed. The size is fixed rather than measured so this compares
    /// *placement* with `calculate_area`'s placement and nothing else.
    fn placed_rect(
        position: &PopupPosition,
        caret: Caret,
        w: u16,
        h: u16,
    ) -> ratatui::layout::Rect {
        let key = fresh_ui::Key::from(7u64);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            col().child(
                placed(position, CaretAnchor::Caret).key(key.clone()).child(
                    row()
                        .w(Sizing::Cells(w))
                        .h(Sizing::Cells(h))
                        .theme("ui.popup_border_fg/ui.popup_bg"),
                ),
            ),
            Size::new(FRAME.0, FRAME.1),
        );
        // The buffer's leaf publishes the caret; here the test stands in for
        // it. One cell, which is what a caret is.
        if let Some((x, y)) = caret {
            ui.set_host_anchor(
                CaretAnchor::Caret.key(),
                fresh_ui::Rect::new(x as i32, y as i32, 1, 1),
            );
        }
        let spec = ui.place_layers(Size::new(FRAME.0, FRAME.1)).clone();
        let r = spec
            .index
            .iter()
            .find(|(k, _)| *k == key)
            .and_then(|(_, range)| spec.items.get(range.start))
            .map(|i| i.rect)
            .unwrap_or_default();
        ratatui::layout::Rect {
            x: r.x.max(0) as u16,
            y: r.y.max(0) as u16,
            width: r.w,
            height: r.h,
        }
    }

    /// **Ledger rules 1–4: the cursor-relative family, its flip and its
    /// clamp.**
    ///
    /// The table *is* the rule. It was a sweep against `calculate_area`, which
    /// is how the port was checked; that function is gone now — its six
    /// strategies are an `Anchor`, a `Place` and a `Fit` — so what is left is
    /// the rectangles themselves, at the edges where the six hand-written
    /// clamps were most likely to have disagreed with each other.
    ///
    /// The bottom rows are the ones the original sweep could not reach: every
    /// caret in it sat far enough from the bottom that `Fit::FLIP` never fired,
    /// so the flip the port replaced thirteen lines of "not enough space below,
    /// put above" with was never actually compared.
    #[test]
    fn the_cursor_relative_placements() {
        // caret, size, expected origin.
        type Case = ((u16, u16), (u16, u16), (u16, u16));
        let at_cursor: &[Case] = &[
            ((0, 0), (20, 5), (0, 0)),
            ((1, 1), (20, 5), (1, 1)),
            // Wider than the frame: pinned to the left edge, not hanging off
            // the right.
            ((1, 1), (FRAME.0, 3), (0, 1)),
            ((40, 12), (40, 10), (40, 12)),
            // Against the right edge: pulled back by its own width.
            ((FRAME.0 - 1, 12), (20, 5), (FRAME.0 - 20, 12)),
            ((FRAME.0 - 3, 2), (40, 10), (FRAME.0 - 40, 2)),
            // Against the bottom edge: pulled up by its own height. See the
            // divergence test below for what the painter did instead.
            ((40, FRAME.1 - 2), (20, 5), (40, FRAME.1 - 5)),
            ((2, FRAME.1 - 4), (40, 10), (2, FRAME.1 - 10)),
        ];
        for &(c, (w, h), want) in at_cursor {
            assert_eq!(
                placed_rect(&PopupPosition::AtCursor, Some(c), w, h),
                ratatui::layout::Rect::new(want.0, want.1, w, h),
                "AtCursor caret={c:?} size={w}x{h}"
            );
        }

        let below: &[Case] = &[
            // The row *after* the caret's, which is what makes the anchor a
            // cell rather than a point.
            ((0, 0), (20, 5), (0, 1)),
            ((40, 12), (40, 10), (40, 13)),
            ((FRAME.0 - 1, 12), (20, 5), (FRAME.0 - 20, 13)),
            // No room below: it flips above the caret, clearing its row.
            ((40, FRAME.1 - 2), (20, 5), (40, FRAME.1 - 7)),
            ((40, FRAME.1 - 1), (20, 5), (40, FRAME.1 - 6)),
        ];
        for &(c, (w, h), want) in below {
            assert_eq!(
                placed_rect(&PopupPosition::BelowCursor, Some(c), w, h),
                ratatui::layout::Rect::new(want.0, want.1, w, h),
                "BelowCursor caret={c:?} size={w}x{h}"
            );
        }
    }

    /// **Ledger rule 5: centred.**
    #[test]
    fn the_screen_placements() {
        for (w, h) in [(20u16, 5u16), (41, 11), (FRAME.0, FRAME.1)] {
            assert_eq!(
                placed_rect(&PopupPosition::Centered, None, w, h),
                ratatui::layout::Rect::new((FRAME.0 - w) / 2, (FRAME.1 - h) / 2, w, h),
                "Centered size={w}x{h}"
            );
        }
    }

    /// **A popup near the bottom is moved up rather than cut off.** A
    /// divergence, found by the sweep above and kept deliberately.
    ///
    /// `calculate_area` clamps `x` for every strategy and never clamps `y` for
    /// `AtCursor`: the rectangle is allowed to run off the bottom, and
    /// `clamp_rect_to_bounds` then *truncates* it at paint —
    /// `height: rect.height.min(max_height)` with the origin left where it
    /// was. So a five-line popup opened on the last row shows one line.
    ///
    /// `Fit::CLAMP` pulls the whole box back inside instead, so all five show.
    /// That is what clamping means, it is what every other strategy here
    /// already does on the horizontal axis, and a popup that is cut to one
    /// line is not a popup anyone wanted. Recorded rather than quietly
    /// changed.
    #[test]
    fn a_popup_at_the_bottom_edge_moves_up_instead_of_being_truncated() {
        let caret = (40, FRAME.1 - 1);
        let (w, h) = (20u16, 5u16);
        // What the painter did, written down rather than computed: it left the
        // origin on the caret's row — `y = FRAME.1 - 1` — and let
        // `clamp_rect_to_bounds` cut the box to the one row that fitted.
        assert_eq!(
            placed_rect(&PopupPosition::AtCursor, Some(caret), w, h),
            ratatui::layout::Rect::new(40, FRAME.1 - h, w, h),
            "the description pulls the whole box inside"
        );
    }

    /// **Every name is a real theme key.**
    ///
    /// `shell_theme::resolve` falls back to the editor's plain ground for a
    /// name it cannot resolve — silently. The prompt's list shipped a draft
    /// with five keys that exist nowhere and nothing failed; every row would
    /// simply have painted in the default colour. This is the only thing that
    /// catches that, and it is why the popup's ladder was read off
    /// `render_with_hover` rather than written from memory.
    #[test]
    fn every_popup_theme_name_is_a_real_key() {
        use crate::app::shell_host::shell_theme::names;
        let theme = crate::view::theme::Theme::from_json(r#"{"name":"t"}"#).unwrap();
        for name in every_theme_name() {
            let (fg, bg) = names(&name);
            for half in [fg, bg] {
                let half = half.unwrap_or_else(|| panic!("{name:?} has an unnamed half"));
                assert!(
                    theme.resolve_theme_key(&half).is_some(),
                    "{half:?} (in {name:?}) is not a theme key"
                );
            }
        }
    }

    /// **A list row's ink is the painter's ladder.** Selected, hovered and
    /// plain each have their own pair, and a disabled row is muted and dim —
    /// `Modifier::DIM` applied by hand in the painter, now a name the theme can
    /// reach.
    #[test]
    fn a_disabled_row_is_muted_and_a_clickable_one_is_underlined() {
        let item = |text: &str, data: Option<&str>, disabled: bool| PopupListItem {
            id: text.into(),
            text: text.into(),
            detail: None,
            icon: None,
            data: data.map(str::to_string),
            disabled,
        };
        let c = PopupContent::List {
            items: vec![
                item("plain", None, false),
                item("clickable", Some("go"), false),
                item("off", Some("go"), true),
            ],
            selected: 0,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        let spec = ui
            .frame(content(&c, None, &Default::default()), Size::new(40, 6))
            .clone();
        let theme_of = |needle: &str| {
            spec.items
                .iter()
                .find(|i| matches!(&i.draw, fresh_ui::Draw::Lines(l) if l.iter().any(|s| s.contains(needle))))
                .map(|i| i.theme.as_str().to_string())
                .unwrap_or_else(|| panic!("no run for {needle:?}"))
        };
        assert_eq!(
            theme_of("plain"),
            row_theme(true, false),
            "row 0 is selected"
        );
        assert!(
            theme_of("clickable").ends_with("+underline"),
            "a row with a payload reads as a link: {}",
            theme_of("clickable")
        );
        let off = theme_of("off");
        assert!(
            off.starts_with("ui.help_separator_fg/") && off.contains("+dim"),
            "a disabled row is muted and dim: {off}"
        );
    }

    /// **A hovered row's own cells take the hover ink, not just the band
    /// behind them.**
    ///
    /// `row_theme` stamps a ground on the row node, and every cell `list_row`
    /// builds carries an explicit foreground *and* background — so the band
    /// showed through nowhere and a hovered row was indistinguishable from a
    /// plain one. The painter this replaces read `HoverTarget::PopupListItem`
    /// and gave the whole row `menu_hover_*`; the widget's own `RowState` says
    /// the same thing, so the row is built from it.
    #[test]
    fn a_hovered_row_carries_the_hover_ink_through_its_cells() {
        let item = |text: &str| PopupListItem {
            id: text.into(),
            text: text.into(),
            detail: None,
            icon: None,
            data: None,
            disabled: false,
        };
        let c = PopupContent::List {
            items: vec![item("first"), item("second"), item("third")],
            // Not row 1: a selected row outranks a hovered one, and the point
            // here is the row that is *only* hovered.
            selected: 0,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        let size = Size::new(40, 6);
        ui.frame(content(&c, None, &Default::default()), size);
        let at = ui.rect_of(
            ui.find_by_key(&Key::Str("popup_item:second".into()))
                .expect("row 1"),
        );
        ui.dispatch(fresh_ui::Input::Move {
            pos: fresh_ui::Point::new(at.x, at.y),
            mods: fresh_ui::Mods::NONE,
        });
        let spec = ui
            .frame(content(&c, None, &Default::default()), size)
            .clone();
        let theme_of = |needle: &str| {
            spec.items
                .iter()
                .find(|i| matches!(&i.draw, fresh_ui::Draw::Lines(l) if l.iter().any(|s| s.contains(needle))))
                .map(|i| i.theme.as_str().to_string())
                .unwrap_or_else(|| panic!("no run for {needle:?}"))
        };
        assert_eq!(
            theme_of("second"),
            row_theme(false, true),
            "the row under the pointer wears the hover pair"
        );
        assert_eq!(
            theme_of("third"),
            row_theme(false, false),
            "and only that row"
        );
    }

    /// **Ledger rule 12: clicking a row reports that row, by index.**
    #[test]
    fn a_click_on_a_popup_row_reports_it() {
        let c = PopupContent::List {
            items: (0..5)
                .map(|i| PopupListItem {
                    id: format!("item{i}"),
                    text: format!("item {i}"),
                    detail: None,
                    icon: None,
                    data: Some("go".into()),
                    disabled: false,
                })
                .collect(),
            selected: 0,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(content(&c, None, &Default::default()), Size::new(40, 6));
        let r = ui.rect_of(
            ui.find_by_key(&Key::Str("popup_item:item2".into()))
                .expect("row 2"),
        );
        let at = fresh_ui::Point::new(r.x + 1, r.y);
        let mut msgs = ui
            .dispatch(fresh_ui::Input::press(
                at,
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs;
        msgs.extend(
            ui.dispatch(fresh_ui::Input::release(
                at,
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs,
        );
        assert!(
            msgs.iter()
                .any(|m| matches!(m, UiMsg::Ui(UiFact::PopupSelect(2)))),
            "got {msgs:?}"
        );
    }

    /// **Ledger rule 11: a scrollbar when the content overflows, not
    /// otherwise.** The painter decided this by re-wrapping the content at a
    /// width that *assumed* a scrollbar and comparing line counts; a viewport
    /// emits the bar exactly when its content does not fit, and reserves the
    /// lane itself.
    #[test]
    fn a_popup_scrolls_only_when_its_content_overflows() {
        let bar = |n: usize| {
            let c = PopupContent::Text((0..n).map(|i| format!("line {i}")).collect());
            let mut ui: Ui<UiMsg> = Ui::new();
            let spec = ui
                .frame(content(&c, None, &Default::default()), Size::new(30, 5))
                .clone();
            spec.items
                .iter()
                .any(|i| matches!(i.draw, fresh_ui::Draw::Scrollbar { .. }))
        };
        assert!(!bar(3), "three lines in five rows: no bar");
        assert!(bar(50), "fifty lines in five rows: a bar");
    }

    /// **`AboveCursor` clears the caret's row.** A divergence where the
    /// painter disagrees with its own comment.
    ///
    /// ```text
    ///   PopupPosition::AboveCursor => {
    ///       // Position so bottom of popup is one row above cursor
    ///       (cursor_y + 1).saturating_sub(height)
    ///   }
    /// ```
    ///
    /// `cursor_y + 1 - height` puts the popup's *last* row on `cursor_y` — on
    /// the caret, not one row above it. `Anchor::Cell` + `Place::Above` gives
    /// `cursor_y - height`, which is what the comment says and what the
    /// sibling `BelowCursor` already does in the other direction
    /// (`cursor_y + 1`, clearing the caret's cell).
    ///
    /// A popup that covers the character it is anchored to is the bug
    /// `Anchor::Cell` exists to make unsayable, so this is kept.
    #[test]
    fn a_popup_above_the_caret_does_not_cover_it() {
        let caret = (40u16, 12u16);
        let (w, h) = (20u16, 5u16);
        let got = placed_rect(&PopupPosition::AboveCursor, Some(caret), w, h);
        assert_eq!(
            got.y + got.height - 1,
            caret.1 - 1,
            "the description leaves the caret's row clear"
        );
        // The painter's last row was `caret.1` itself — `(cursor_y + 1) - h`,
        // one row lower than this.
        assert_eq!(got.y, caret.1 - h);
    }

    /// **Ledger rule: `Fixed` goes where it is told, and no further than the
    /// frame's edges.**
    #[test]
    fn a_fixed_placement_clamps_to_the_frame() {
        for (w, h) in [(20u16, 5u16), (40, 10)] {
            let clamped = |x: u16, y: u16| {
                ratatui::layout::Rect::new(x.min(FRAME.0 - w), y.min(FRAME.1 - h), w, h)
            };
            for (x, y) in [
                (0u16, 0u16),
                (10, 4),
                (FRAME.0 - 2, FRAME.1 - 2),
                // Far outside: pulled back to the last position that fits.
                (200, 200),
            ] {
                assert_eq!(
                    placed_rect(&PopupPosition::Fixed { x, y }, None, w, h),
                    clamped(x, y),
                    "Fixed {x},{y} size={w}x{h}"
                );
            }
        }
    }

    /// **Ledger finding H: a popup is bounded by the window, not by the
    /// chrome column.** A divergence, and the deliberate direction of it.
    ///
    /// `calculate_area` is handed the chrome area — the column right of a left
    /// dock — and clamps into it. A layer is placed against the frame. With no
    /// dock the two are the same rectangle and nothing here differs; with one,
    /// they part company in exactly two places, and a sweep over every
    /// reachable caret column and a range of widths says they are the only two.
    ///
    /// **Centred popups.** The painter centres them in the chrome column, so a
    /// modal slides sideways when a dock opens and sits off-centre in the
    /// window while it is there. The surfaces that use `Centered` and
    /// `CenteredOverlay` are modals — workspace trust, Live Grep's 80% overlay
    /// — and a modal centres on the window everywhere else in software. The
    /// tree's answer is the conventional one.
    ///
    /// **A popup wider than the chrome column.** The painter pins it to the
    /// column's left edge and lets `clamp_rect_to_bounds` cut the right end
    /// off; the tree pushes it flush to the window's right edge, whole, lying
    /// over the dock. Truncation loses content and overlap loses nothing — a
    /// floating surface over a panel is what floating means.
    ///
    /// Not a divergence: a caret to the *left* of the dock's edge. The painter
    /// guards against it with a `.max(area.x)`, but the caret is in the buffer
    /// and the buffer is inside the chrome, so the input is unreachable.
    #[test]
    fn a_popup_is_bounded_by_the_window_not_by_the_chrome_column() {
        const DOCK: u16 = 20;
        const CHROME_W: u16 = FRAME.0 - DOCK;

        // Centred: the window's centre. The painter's answer was the column's,
        // `DOCK + (CHROME_W - w) / 2` — ten columns to the right of this, and
        // moving whenever the dock opened or closed.
        let w = 30;
        assert_eq!(
            placed_rect(&PopupPosition::Centered, None, w, 1).x,
            (FRAME.0 - w) / 2
        );
        assert_ne!((FRAME.0 - w) / 2, DOCK + (CHROME_W - w) / 2);

        // Wider than the column: whole and overlapping. The painter pinned it
        // to the column's left edge — `x = DOCK` — and let the right end be
        // cut off.
        let wide = CHROME_W + 10;
        let caret = Some((FRAME.0 - 2, 5));
        assert_eq!(
            placed_rect(&PopupPosition::BelowCursor, caret, wide, 1).x,
            FRAME.0 - wide,
            "the whole popup is on screen"
        );
        assert_ne!(FRAME.0 - wide, DOCK);

        // Everything that fits in the column lands where it did before: inside
        // the column, the two rules cannot differ, and the sweep that proved it
        // ran over every reachable caret column.
        for w in [10u16, 30, CHROME_W] {
            for cx in DOCK..(FRAME.0 - w).max(DOCK + 1) {
                assert_eq!(
                    placed_rect(&PopupPosition::BelowCursor, Some((cx, 5)), w, 1).x,
                    cx,
                    "width {w}, caret column {cx}"
                );
            }
        }
    }

    // -- the keyboard ------------------------------------------------------

    use crate::view::popup::{PopupKind, PopupListItem};
    use crate::view::shell::frame::{frame_tree, Frame};
    use fresh_ui::{Input, KeyCode, KeyPress, Mods};

    fn with_keys(
        kind: PopupKind,
        bound: Vec<(KeyPress, crate::input::keybindings::Action)>,
    ) -> Ui<UiMsg> {
        let items: Vec<PopupListItem> = (0..4)
            .map(|i| PopupListItem::new(format!("item{i}"), format!("item {i}")))
            .collect();
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                popups: vec![Placed {
                    position: PopupPosition::Centered,
                    at: CaretAnchor::Caret,
                    size: (30, 8),
                    body: Body {
                        title: None,
                        description: None,
                        content: PopupContent::List { items, selected: 0 },
                        bordered: true,
                        dismissible: true,
                        selected_hint: None,
                        pager: Default::default(),
                    },
                    transient: false,
                    keys: Some(Keys { kind, bound }),
                    notice: false,
                }],
                ..Frame::default()
            }),
            Size::new(FRAME.0, FRAME.1),
        );
        ui
    }

    /// **A list popup pages by the rows it was drawn with.** It asks for
    /// fifteen rows, but a terminal eight tall draws it in eight, six inside
    /// the ring. A page was `max_height` less the ring, thirteen rows, so
    /// PageDown skipped seven the user never saw.
    #[test]
    fn a_list_popup_pages_by_the_rows_it_was_drawn_with() {
        let theme = crate::view::theme::Theme::from_json(r#"{"name":"test"}"#).expect("defaults");
        let mut popup = crate::view::popup::Popup::text(Vec::new(), &theme);
        popup.content = PopupContent::List {
            items: (0..30)
                .map(|i| PopupListItem::new(format!("item{i}"), format!("item {i}")))
                .collect(),
            selected: 0,
        };
        let area = ratatui::layout::Rect::new(0, 0, 40, 8);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                popups: vec![Placed {
                    position: PopupPosition::Centered,
                    at: CaretAnchor::Caret,
                    size: popup.asked_size(area),
                    body: Body {
                        title: None,
                        description: None,
                        content: popup.content.clone(),
                        bordered: true,
                        dismissible: true,
                        selected_hint: None,
                        pager: popup.pager.clone(),
                    },
                    transient: false,
                    keys: None,
                    notice: false,
                }],
                ..Frame::default()
            }),
            Size::new(area.width, area.height),
        );
        popup.page_down();
        assert_eq!(
            popup.selected_index(),
            Some(6),
            "a page is the six rows drawn"
        );
        popup.page_up();
        assert_eq!(popup.selected_index(), Some(0));
    }

    fn press(ui: &mut Ui<UiMsg>, code: KeyCode, mods: Mods) -> fresh_ui::Dispatch<UiMsg> {
        ui.dispatch(Input::Key(KeyPress::with(code, mods)))
    }

    fn steps(d: &fresh_ui::Dispatch<UiMsg>) -> Vec<PopupKey> {
        d.msgs
            .iter()
            .filter_map(|m| match m {
                UiMsg::Ui(UiFact::PopupKey(k)) => Some(*k),
                _ => None,
            })
            .collect()
    }

    /// The steps `try_handle_shared` answered in front of all four handlers,
    /// as intents the popup carries out.
    #[test]
    fn the_shared_keys_are_intents_the_popup_carries_out() {
        let mut ui = with_keys(PopupKind::Action, Vec::new());
        for (code, want) in [
            (KeyCode::Down, PopupKey::Next),
            (KeyCode::Up, PopupKey::Prev),
            (KeyCode::PageDown, PopupKey::PageDown),
            (KeyCode::PageUp, PopupKey::PageUp),
            (KeyCode::Home, PopupKey::First),
            (KeyCode::End, PopupKey::Last),
            (KeyCode::Esc, PopupKey::Close),
        ] {
            let d = press(&mut ui, code, Mods::NONE);
            assert_eq!(steps(&d), vec![want], "{code:?}");
        }
    }

    /// **A list waiting to be answered keeps what it declines.** The number
    /// keys take a row outright, Enter takes the selected one, and a key it
    /// has no use for must not reach the buffer underneath.
    #[test]
    fn a_list_popup_answers_its_keys_and_swallows_the_rest() {
        let mut ui = with_keys(PopupKind::Action, Vec::new());
        assert_eq!(
            steps(&press(&mut ui, KeyCode::Enter, Mods::NONE)),
            vec![PopupKey::Confirm]
        );
        assert_eq!(
            steps(&press(&mut ui, KeyCode::Char('3'), Mods::NONE)),
            vec![PopupKey::Pick(2)],
            "the number keys are one-based to the user, zero-based to the list"
        );
        assert_eq!(
            steps(&press(&mut ui, KeyCode::Char('c'), Mods::CTRL)),
            vec![PopupKey::Copy]
        );
        let d = press(&mut ui, KeyCode::Char('x'), Mods::NONE);
        assert!(steps(&d).is_empty(), "nothing acts on it");
        assert!(d.claimed, "and it does not reach the buffer");
    }

    /// **A completion list is not in the way of the keystroke.** Enter means
    /// "close this and insert a newline", so it closes *and* hands the key
    /// on to the editor — which is why no `Confirm` is declared on it. The
    /// hand-on is a step the popup claims the key with: the tree is the
    /// whole keyboard, so a key left unclaimed would be nobody's.
    #[test]
    fn a_completion_popup_closes_and_hands_the_key_on() {
        let mut ui = with_keys(PopupKind::Completion, Vec::new());
        let d = press(&mut ui, KeyCode::Enter, Mods::NONE);
        assert_eq!(steps(&d), vec![PopupKey::Through]);
        assert!(d.claimed, "claimed, and handed on as the step says");

        // A word character filters instead, and is spent doing it.
        let mut ui = with_keys(PopupKind::Completion, Vec::new());
        let d = press(&mut ui, KeyCode::Char('a'), Mods::NONE);
        assert_eq!(steps(&d), vec![PopupKey::TypeChar('a')]);
        assert!(d.claimed);

        // Ctrl+Space closes it and is spent, so it cannot re-open on the way
        // out.
        let mut ui = with_keys(PopupKind::Completion, Vec::new());
        let d = press(&mut ui, KeyCode::Char(' '), Mods::CTRL);
        assert_eq!(steps(&d), vec![PopupKey::Close]);
        assert!(d.claimed);
    }

    /// A hover pane *was* in the way, so a key it has no use for spends
    /// itself getting rid of it.
    #[test]
    fn a_hover_popup_goes_away_on_a_key_it_cannot_use() {
        let mut ui = with_keys(PopupKind::Hover, Vec::new());
        assert_eq!(
            steps(&press(&mut ui, KeyCode::Down, Mods::NONE)),
            vec![PopupKey::ScrollDown],
            "a read-only pane moves its window, not a selection"
        );
        let mut ui = with_keys(PopupKind::Hover, Vec::new());
        let d = press(&mut ui, KeyCode::Char('x'), Mods::NONE);
        assert_eq!(steps(&d), vec![PopupKey::Close]);
        assert!(d.claimed, "and the key is spent doing it");
    }

    /// **A completion list does not read the `popup` section.** That section
    /// binds Enter to `popup_confirm`, and Enter over a completion list means
    /// "close this and insert a newline" — the popup was never in the way of
    /// the keystroke. Letting the section ride down alongside `completion`
    /// made Enter accept the selected row again, past a layer that declares
    /// no `Confirm` precisely so it would not.
    #[test]
    fn a_completion_list_reads_only_its_own_keymap_section() {
        use crate::input::keybindings::{Action, KeyContext};
        let (ctx, wanted) = key_section(PopupKind::Completion);
        assert_eq!(ctx, KeyContext::Completion);
        assert!(!wanted.contains(&Action::PopupConfirm), "{wanted:?}");
        assert_eq!(
            wanted,
            &[Action::CompletionAccept, Action::CompletionDismiss]
        );

        // Every other kind is answered by `popup`, where confirm belongs.
        for kind in [
            PopupKind::Action,
            PopupKind::List,
            PopupKind::Text,
            PopupKind::Hover,
        ] {
            let (ctx, wanted) = key_section(kind);
            assert_eq!(ctx, KeyContext::Popup, "{kind:?}");
            assert!(wanted.contains(&Action::PopupConfirm), "{kind:?}");
        }
    }

    /// **The keymap's own binding reaches the popup**, which is the whole
    /// point of declaring it there: `resolve_completion_popup_action` asked
    /// the keymap from inside a walk the shell is offered the key before.
    #[test]
    fn a_bound_key_runs_its_editor_action() {
        use crate::input::keybindings::Action;
        let mut ui = with_keys(
            PopupKind::Completion,
            vec![(
                KeyPress::with(KeyCode::Tab, Mods::NONE),
                Action::CompletionAccept,
            )],
        );
        let d = press(&mut ui, KeyCode::Tab, Mods::NONE);
        assert!(
            d.msgs
                .iter()
                .any(|m| matches!(m, UiMsg::Action(Action::CompletionAccept))),
            "got {:?}",
            d.msgs
        );
        assert!(d.claimed);
    }
}
