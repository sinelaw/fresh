//! The theme inspector's popup (the `show_theme_info_at_cursor` action).
//!
//! A debug instrument, and it had the migration's signature defect in the
//! plainest form: `render_theme_info_popup` built the lines and drew them,
//! `theme_info_popup_rect` counted the same lines again to say where the box
//! was, and a comment on the second one — "must match render_theme_info_popup
//! logic" — was the whole of what kept them agreeing. Every `if` in the
//! builder had a matching `line_count +=` in the counter, including the one
//! that decides whether there is a button to click.
//!
//! Here the lines are built once and the box is as tall as they are, so there
//! is no second derivation to keep in step. The button's row is a node: it
//! reports its own hover and answers its own press, where the counter used to
//! hand back a row offset for `chrome::ThemeInfo` to compare a `row` against.

use std::rc::Rc;

use fresh_ui::{
    col, row, text, text_runs, Anchor, Dismiss, Event, Fit, GestureKind, Key, Mods, MouseButton,
    Node, Place, PointerMode, Sizing,
};

use crate::app::shell_host::shell_theme::pair;
use crate::view::markdown::StyledLine;

use super::msg::{UiFact, UiMsg};
use super::popup::{absorb, styled_runs};

/// The inspector's fixed width. Its content is key names, which are long and
/// uniform; nothing here wants to be measured.
pub const WIDTH: u16 = 40;

/// What the inspector shows, and where.
#[derive(Clone, Debug, PartialEq)]
pub struct ThemeInfo {
    /// The popup's top-left when it fits — already offset down-right of the
    /// inspected cell by `show_theme_info_popup`.
    pub at: (u16, u16),
    /// One styled line per row of the body. The colours in them are the
    /// inspected cell's *own*, so they are literals rather than theme keys —
    /// which is what a colour swatch is for.
    pub lines: Vec<StyledLine>,
    /// The action row, when the inspected cell had a key the theme editor
    /// could open. A cell with no recorded key shows the message in `lines`
    /// and no button, rather than one that silently does nothing.
    pub button: Option<Button>,
}

/// The "Open in Theme Editor" row.
#[derive(Clone, Debug, PartialEq)]
pub struct Button {
    pub label: String,
    pub hovered: bool,
}

/// The popup's key, for tests and for callers that want its rectangle.
pub fn key() -> Key {
    Key::Str("theme_info".into())
}

/// The action row's key.
pub fn button_key() -> Key {
    Key::Str("theme_info_button".into())
}

/// The inspector as a layer.
///
/// **Dismissed by a press outside it or by any key, and both go on.** That is
/// what `chrome:theme_info_guard` returned `PassAfter` for and what
/// `ThemeInfo::on_key` said by dismissing and then returning `None`: the
/// inspector is in the way of nothing, so getting rid of it should not cost
/// the user the click or the keystroke that did it.
pub fn layer(t: &ThemeInfo) -> Node<UiMsg> {
    fresh_ui::layer()
        .anchor(Anchor::Point(t.at.0, t.at.1))
        .place(Place::Over)
        .fit(Fit::CLAMP)
        .dismiss(
            Dismiss {
                outside_pointer: true,
                any_key: true,
                ..Dismiss::NONE
            }
            .passing_through(),
        )
        .on_dismiss(|_| UiMsg::Ui(UiFact::ThemeInfoDismiss))
        .child(popup(t).w(Sizing::Cells(WIDTH)).key(key()))
}

fn popup(t: &ThemeInfo) -> Node<UiMsg> {
    let mut rows: Vec<Node<UiMsg>> = t
        .lines
        .iter()
        .map(|l| text_runs(styled_runs(l)).h(Sizing::Cells(1)))
        .collect();
    if let Some(b) = &t.button {
        rows.push(button_row(b));
    }
    // Absorbing inside the frame, for the reason `popup::body` states: the
    // title strip's path does not reach the content, so an absorb around the
    // outside would claim on that path before the content's was offered.
    let framed = absorb(super::popup::frame(true, col().children(rows)));
    fresh_ui::stack().children([framed, title_strip()])
}

/// The row that opens the theme editor on the key it is showing.
///
/// Its highlight is its own hover, reported by the tree. The component read it
/// off `mouse_state.hover_target`, which the chrome hover walk set from a row
/// offset the *counter* produced — three places agreeing about one row.
fn button_row(b: &Button) -> Node<UiMsg> {
    let theme = match b.hovered {
        true => pair("ui.popup_selection_fg", "ui.popup_selection_bg"),
        false => pair("ui.popup_text_fg", "ui.popup_bg"),
    };
    fresh_ui::gesture(text(b.label.clone()).theme(theme))
        .h(Sizing::Cells(1))
        .key(button_key())
        .on(
            GestureKind::Press,
            Rc::new(|e: &Event| {
                if e.button != MouseButton::Left {
                    return None;
                }
                e.stop();
                Some(UiMsg::Ui(UiFact::ThemeInfoOpenEditor))
            }),
        )
        .on_enter(Rc::new(|_: &Event| {
            Some(UiMsg::Ui(UiFact::ThemeInfoButtonHover(true)))
        }))
        .on_leave(Rc::new(|_: &Event| {
            Some(UiMsg::Ui(UiFact::ThemeInfoButtonHover(false)))
        }))
}

/// The title on the top border, where `Block::title` put it. Decoration to the
/// last cell — there is no close button here, so the whole strip is inert.
///
/// **One row tall, and nothing below it.** `popup::border_strip` ends in a
/// `flex(1)` filler so its `Ignore` covers the rest of the popup; that filler
/// makes the strip greedy, and a stack is as big as its biggest child — which
/// is invisible there only because the popups' layer is given an explicit
/// height. This one is measured, so a greedy strip would make it the whole
/// frame. A strip that stops after its row leaves the content plainly the
/// thing behind it, which is what the filler was arranging anyway.
fn title_strip() -> Node<UiMsg> {
    let ring = pair("ui.popup_border_fg", "ui.popup_bg");
    col().pointer_mode(PointerMode::Transparent).children([row()
        .h(Sizing::Cells(1))
        .pointer_mode(PointerMode::Transparent)
        .children([
            row()
                .w(Sizing::Cells(1))
                .pointer_mode(PointerMode::Transparent),
            text(" Theme Info ")
                .theme(ring)
                .pointer_mode(PointerMode::Transparent),
            row().flex(1).pointer_mode(PointerMode::Transparent),
        ])])
}

/// Claim and report a press a keymap binding is waiting for.
///
/// **The chord is the keymap's, not this module's.** `inspect_trigger` used
/// to sit here and match `Right + ctrl` itself, stopping the press — one
/// gesture hardcoded in the view, which is why a plugin could never have
/// Ctrl+Right-Click (#3932). The observer is generic now: the host resolves
/// which chords are bound in the current context and passes them in, and
/// anything else travels on untouched, including every right-click the
/// `mouse_click` hook is waiting for.
///
/// Capture-phase and outermost for the same reason the box it replaced was
/// full-frame at the top of the bands: a bound chord is the gesture, so it
/// has to be seen before the chrome under the pointer claims it. That is also
/// what lets the inspector read a cell under any chrome.
pub fn mouse_binding_observer(frame: Node<UiMsg>, chords: &[(MouseButton, Mods)]) -> Node<UiMsg> {
    if chords.is_empty() {
        return frame;
    }
    let chords: Rc<[(MouseButton, Mods)]> = chords.into();
    fresh_ui::gesture(frame).on_capture(
        GestureKind::Press,
        Rc::new(move |e: &Event| {
            if !chords.iter().any(|(b, m)| *b == e.button && *m == e.mods) {
                return None;
            }
            e.stop();
            Some(UiMsg::Ui(UiFact::MousePress {
                button: e.button,
                mods: e.mods,
                x: e.pos.x.max(0) as u16,
                y: e.pos.y.max(0) as u16,
            }))
        }),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::view::markdown::StyledSpan;
    use crate::view::shell::fold::{fold_native, Band};
    use crate::view::shell::frame::{frame_tree, Frame};
    use fresh_ui::{Input, KeyCode, KeyPress, Mods, Point, Size, Ui};
    use ratatui::buffer::Buffer;
    use ratatui::style::Style;

    fn line(s: &str) -> StyledLine {
        StyledLine {
            spans: vec![StyledSpan {
                text: s.to_string(),
                style: Style::default(),
                link_url: None,
            }],
        }
    }

    fn info(lines: &[&str], button: bool) -> ThemeInfo {
        ThemeInfo {
            at: (10, 4),
            lines: lines.iter().map(|s| line(s)).collect(),
            button: button.then(|| Button {
                label: " ▶ Open in Theme Editor ".to_string(),
                hovered: false,
            }),
        }
    }

    fn laid_out(t: ThemeInfo, w: u16, h: u16) -> Ui<UiMsg> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                menu_bar: false,
                status_bar: false,
                theme_info: Some(t),
                ..Frame::default()
            }),
            Size::new(w, h),
        );
        ui
    }

    fn facts(d: fresh_ui::Dispatch<UiMsg>) -> Vec<UiFact> {
        d.msgs
            .into_iter()
            .filter_map(|m| match m {
                UiMsg::Ui(f) => Some(f),
                _ => None,
            })
            .collect()
    }

    /// **The box is as tall as its content, and nothing counts the lines.**
    ///
    /// `theme_info_popup_rect` re-walked every `if` in the painter with a
    /// `line_count` to answer this, under a comment saying the two had to
    /// match. Three lines and a button is four rows plus the ring.
    #[test]
    fn the_box_is_as_tall_as_the_lines_it_was_given() {
        let ui = laid_out(info(&["a", "b", "c"], true), 80, 24);
        let r = ui.rect_of(ui.find_by_key(&key()).expect("the popup"));
        assert_eq!((r.x, r.y), (10, 4), "at the position it was given");
        assert_eq!(r.w, WIDTH);
        assert_eq!(r.h, 6, "three lines, a button, and two border rows");
    }

    /// And a body with no button is a row shorter — the case the counter had
    /// its own branch for.
    #[test]
    fn a_body_with_no_button_is_a_row_shorter() {
        let ui = laid_out(info(&["a", "b", "c"], false), 80, 24);
        let r = ui.rect_of(ui.find_by_key(&key()).expect("the popup"));
        assert_eq!(r.h, 5);
    }

    /// The action row answers its own press, where a row offset used to be
    /// handed back for a `row ==` comparison to make.
    #[test]
    fn the_action_row_answers_its_own_press() {
        let mut ui = laid_out(info(&["a", "b"], true), 80, 24);
        let b = ui.rect_of(ui.find_by_key(&button_key()).expect("the button"));
        assert_eq!(
            facts(ui.dispatch(Input::press(
                Point::new(b.x + 2, b.y),
                MouseButton::Left,
                Mods::NONE
            ))),
            vec![UiFact::ThemeInfoOpenEditor],
        );
    }

    /// A press elsewhere inside the popup dies there rather than reaching the
    /// buffer underneath — `chrome:theme_info`'s `pointer_opaque`.
    #[test]
    fn a_press_elsewhere_inside_is_absorbed() {
        let mut ui = laid_out(info(&["a", "b"], true), 80, 24);
        let got = ui.dispatch(Input::press(
            Point::new(12, 6),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert!(got.claimed, "the popup takes it");
        assert!(facts(got).is_empty(), "and does nothing with it");
    }

    /// **Dismissed by a press outside or by any key, and both go on.**
    ///
    /// The guard returned `PassAfter` and `on_key` returned `None`; both said
    /// the same thing, that getting rid of the inspector should not cost the
    /// user the input that did it.
    #[test]
    fn either_input_dismisses_it_and_neither_is_spent() {
        let mut ui = laid_out(info(&["a"], true), 80, 24);
        let got = ui.dispatch(Input::press(
            Point::new(60, 20),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert!(!got.claimed, "the press is still going somewhere");
        assert_eq!(facts(got), vec![UiFact::ThemeInfoDismiss]);

        let mut ui = laid_out(info(&["a"], true), 80, 24);
        let got = ui.dispatch(Input::Key(KeyPress::with(KeyCode::Char('j'), Mods::NONE)));
        assert!(!got.claimed, "and so is the keystroke");
        assert_eq!(facts(got), vec![UiFact::ThemeInfoDismiss]);
    }

    /// **The frame claims a press only for a chord the keymap bound.**
    ///
    /// The listener this replaces matched `Right + ctrl` itself and stopped
    /// it, so that one gesture could never reach the `mouse_click` hook
    /// however the user configured things (#3932). Now the chords come from
    /// the host, so a frame told about none claims nothing — and the same
    /// frame told about Ctrl+Right claims exactly that.
    #[test]
    fn the_frame_claims_only_the_chords_it_was_given() {
        let press = |chords: Vec<(MouseButton, Mods)>, mods: Mods| {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(
                frame_tree(Frame {
                    menu_bar: false,
                    status_bar: false,
                    mouse_chords: chords,
                    ..Frame::default()
                }),
                Size::new(80, 24),
            );
            ui.dispatch(Input::press(Point::new(7, 9), MouseButton::Right, mods))
        };

        // Nothing bound: every right-click travels on, Ctrl included.
        for mods in [Mods::NONE, Mods::CTRL] {
            let got = press(Vec::new(), mods);
            assert!(!got.claimed, "{mods:?}: nothing bound, so nothing claimed");
            let said: Vec<_> = facts(got)
                .into_iter()
                .filter(|f| *f != UiFact::ClearTabMenus)
                .collect();
            assert!(said.is_empty(), "{mods:?}: got {said:?}");
        }

        // Ctrl+Right bound: that chord is claimed and reported, and a plain
        // right-click beside it still is not.
        let bound = vec![(MouseButton::Right, Mods::CTRL)];
        let got = press(bound.clone(), Mods::CTRL);
        assert!(got.claimed, "the bound chord is the gesture");
        let said: Vec<_> = facts(got)
            .into_iter()
            .filter(|f| *f != UiFact::ClearTabMenus)
            .collect();
        assert_eq!(
            said,
            vec![UiFact::MousePress {
                button: MouseButton::Right,
                mods: Mods::CTRL,
                x: 7,
                y: 9,
            }],
        );

        let got = press(bound, Mods::NONE);
        assert!(!got.claimed, "an unbound chord is still nobody's gesture");
        let said: Vec<_> = facts(got)
            .into_iter()
            .filter(|f| *f != UiFact::ClearTabMenus)
            .collect();
        assert!(said.is_empty(), "got {said:?}");
    }

    /// The title sits on the top border where `Block::title` put it.
    #[test]
    fn the_title_is_on_the_top_border() {
        let ui = laid_out(info(&["a"], false), 80, 24);
        let mut buf = Buffer::empty(ratatui::layout::Rect::new(0, 0, 80, 24));
        let palette =
            |k: &fresh_ui::ThemeKey| crate::view::shell::fold::test_palette::of(k.as_str());
        fold_native(ui.spec(), &mut buf, &palette, Band::Overlay);
        let row: String = (10..40).map(|x| buf[(x, 4)].symbol().to_string()).collect();
        assert!(row.contains("Theme Info"), "got {row:?}");
    }
}
