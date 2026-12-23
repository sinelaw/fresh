//! The workspace-trust prompt.
//!
//! A blocking security modal, and the first of the five that owned the whole
//! mouse channel through `ChromeComponent::capture_mouse` — a band that
//! preempts every walk, the shell's included. Capture is what a modal *is*,
//! and the tree states it directly: `Modality::Exclusive` makes everything
//! outside the layer non-interactive, and `Scrim::Dim` is the pass over the
//! frame that `view::dimming::apply_dimming` made by hand.
//!
//! The dialog sized itself to its content — "no fixed height to drift out of
//! sync", as the painter's own comment put it — by building a `Vec<Seg>`,
//! counting it, and then walking it a second time against a scroll offset it
//! also had to clamp. A column of rows in a viewport is both halves: the
//! column's height *is* the count, and the viewport owns the window and emits
//! its scrollbar exactly when the rows overflow it.
//!
//! The keyboard goes to an answer with Tab or an arrow and gives it with
//! Enter. No letter is a shortcut, so that text typed as the prompt comes up
//! can't grant execution rights; a click is on a button that says what it does.

use std::rc::Rc;

use fresh_ui::{
    col, gesture, layout_reader, row, text, Align, Anchor, Event, GestureKind, Key, LayoutInfo,
    Modality, MouseButton, Node, Place, PointerMode, Scrim, Sizing,
};

use crate::app::shell_host::shell_theme::{attrs, pair};

use super::msg::{UiFact, UiMsg};
use crate::app::popup_dialogs::TrustFocus;

/// The prompt's widest form. Narrower frames take what is left, less the two
/// columns the painter kept clear on either side.
pub const DIALOG_WIDTH: u16 = 68;

/// What the prompt shows, with every string already resolved.
#[derive(Clone, Debug, PartialEq)]
pub struct Trust {
    pub title: String,
    /// What waits for the answer, and what the project could do.
    pub why: String,
    pub path_label: String,
    pub path: String,
    /// Why the prompt fired, when markers were detected.
    pub detected: Option<String>,
    /// The checkbox that makes the choice every folder's.
    pub everywhere_label: String,
    pub everywhere: bool,
    /// The part that has the keyboard.
    pub focus: TrustFocus,
    pub trust_label: String,
    pub restrict_label: String,
    /// "Not now", a click for Esc.
    pub dismiss_label: String,
    /// The dialog's width, already resolved against the frame.
    pub width: u16,
    /// The tallest the dialog may be, likewise.
    pub max_height: u16,
    /// Whether the prompt is holding the keyboard.
    ///
    /// **An exclusive layer with nobody listening inside it is a trap.** The
    /// layer owns the keyboard by containment, so a key nothing in it answers
    /// stops there — and if the prompt is up without capturing, stopping it
    /// would be silence rather than routing. `popups_capture_keys` is the
    /// gate the old popup block put around this same handler, read once here
    /// instead of being asked again after the key arrived.
    pub captures: bool,
}

pub fn key() -> Key {
    Key::Str("trust_dialog".into())
}

/// The button that trusts, or the one that keeps the project restricted.
pub fn answer_key(trusted: bool) -> Key {
    Key::Pair("trust_answer".into(), trusted as u64)
}

pub fn everywhere_key() -> Key {
    Key::Str("trust_everywhere".into())
}

pub fn dismiss_key() -> Key {
    Key::Str("trust_dismiss".into())
}

/// The prompt as a layer: centred, dimming, and exclusive.
pub fn layer(t: &Trust) -> Node<UiMsg> {
    fresh_ui::layer()
        .anchor(Anchor::Screen(Align::Center))
        .place(Place::Over)
        .modality(Modality::Exclusive)
        .scrim(Some(Scrim::Dim))
        .child(claim(t, dialog(t).w(Sizing::Cells(t.width)).key(key())))
}

/// The keys the prompt's own controls do not answer.
///
/// Its buttons are nodes, but the prompt is driven by the keyboard
/// far more than by the pointer — arrows, digits, Enter, Esc — and that
/// dispatcher is `handle_workspace_trust_key`. Which surface a key belongs to
/// is the layer's; what it means is still the host's.
fn claim(t: &Trust, content: Node<UiMsg>) -> Node<UiMsg> {
    match t.captures {
        false => content,
        true => super::modal::keys(super::modal::KeySlot::WorkspaceTrust, content),
    }
}

fn dialog(t: &Trust) -> Node<UiMsg> {
    let ring = pair("ui.popup_border_fg", "ui.popup_bg");
    let body = fresh_ui::viewport(col().children(rows(t)))
        .max_h(t.max_height.saturating_sub(2))
        .scrollbar();
    col().theme(ring).border().child(body)
}

fn rows(t: &Trust) -> Vec<Node<UiMsg>> {
    let ring = pair("ui.popup_border_fg", "ui.popup_bg");
    let ink = pair("ui.popup_text_fg", "ui.popup_bg");
    let dim = attrs("ui.popup_text_fg", "ui.popup_bg", &["dim"]);
    let mut out: Vec<Node<UiMsg>> = vec![
        // The title takes the dialog's own border accent rather than the
        // status bar's warning colour, so the frame reads as one palette.
        line(
            format!(" {}", t.title),
            attrs("ui.popup_border_fg", "ui.popup_bg", &["bold"]),
        ),
        rule(ring.clone()),
        row().h(Sizing::Cells(1)).children([
            text(format!(" {} ", t.path_label)).theme(ink.clone()),
            text(t.path.clone())
                .theme(attrs("ui.popup_text_fg", "ui.popup_bg", &["bold"]))
                .elide(fresh_ui::Elide::Head),
        ]),
    ];
    if let Some(d) = &t.detected {
        // Wrapped by the tree at whatever width the dialog turned out to be.
        out.push(
            text(format!(" {d}"))
                .wrap()
                .theme(dim.clone())
                .h(Sizing::Auto),
        );
    }
    out.push(
        text(format!(" {}", t.why))
            .wrap_hanging()
            .theme(ink)
            .h(Sizing::Auto),
    );
    out.push(blank());
    out.push(everywhere(t));
    out.push(rule(ring));
    out.push(buttons(t));
    out
}

fn line(s: String, theme: String) -> Node<UiMsg> {
    text(s).theme(theme).h(Sizing::Cells(1))
}

fn blank() -> Node<UiMsg> {
    row().h(Sizing::Cells(1))
}

/// A rule across the dialog, as wide as the dialog turns out to be.
///
/// `"─".repeat(iw)` needed the inner width, which the painter had and a
/// description does not — this is what `layout_reader` is for.
fn rule(theme: String) -> Node<UiMsg> {
    layout_reader(move |info: LayoutInfo| {
        let w = info.constraints.max_w.max(1) as usize;
        text("─".repeat(w)).theme(theme.clone())
    })
    .h(Sizing::Cells(1))
}

/// The checkbox, its label wrapped under itself in a narrow dialog.
fn everywhere(t: &Trust) -> Node<UiMsg> {
    let theme = match t.focus == TrustFocus::Everywhere {
        true => attrs("ui.popup_selection_fg", "ui.popup_selection_bg", &["bold"]),
        false => pair("ui.popup_text_fg", "ui.popup_bg"),
    };
    let marker = if t.everywhere { "[x]" } else { "[ ]" };
    gesture(
        text(format!(" {marker} {}", t.everywhere_label))
            .wrap_hanging()
            .theme(theme)
            .h(Sizing::Auto),
    )
    .key(everywhere_key())
    .on(
        GestureKind::Press,
        Rc::new(|e: &Event| {
            if e.button != MouseButton::Left {
                return None;
            }
            e.stop();
            Some(UiMsg::Ui(UiFact::TrustEverywhere))
        }),
    )
}

/// The two answers, and "Not now" as the way out it is.
///
/// On one row while they fit: with longer labels in a narrow dialog, each has
/// its own.
fn buttons(t: &Trust) -> Node<UiMsg> {
    let ink = attrs("ui.popup_text_fg", "ui.popup_bg", &["bold"]);
    let button = |label: String, k: Key, focused: bool, ink: String, fact: UiFact| {
        let ink = match focused {
            true => attrs("ui.popup_selection_fg", "ui.popup_selection_bg", &["bold"]),
            false => ink,
        };
        gesture(text(label).theme(ink)).key(k).on(
            GestureKind::Press,
            Rc::new(move |e: &Event| {
                if e.button != MouseButton::Left {
                    return None;
                }
                e.stop();
                Some(UiMsg::Ui(fact.clone()))
            }),
        )
    };
    let gap = |n: u16| {
        row()
            .w(Sizing::Cells(n))
            .pointer_mode(PointerMode::Transparent)
    };
    let labels = [
        format!("[ {} ]", t.trust_label),
        format!("[ {} ]", t.restrict_label),
        t.dismiss_label.clone(),
    ];
    let wide: usize = labels
        .iter()
        .map(|l| unicode_width::UnicodeWidthStr::width(l.as_str()) + 2)
        .sum();
    let [trust, restrict, dismiss] = labels;
    let nodes = [
        button(
            trust,
            answer_key(true),
            t.focus == TrustFocus::Trust,
            ink.clone(),
            UiFact::TrustAnswer(true),
        ),
        button(
            restrict,
            answer_key(false),
            t.focus == TrustFocus::Restrict,
            ink,
            UiFact::TrustAnswer(false),
        ),
        button(
            dismiss,
            dismiss_key(),
            false,
            attrs("ui.popup_text_fg", "ui.popup_bg", &["dim"]),
            UiFact::TrustDismiss,
        ),
    ];
    let one_row = wide <= usize::from(t.width.saturating_sub(2));
    if one_row {
        let mut cells = Vec::new();
        for (i, node) in nodes.into_iter().enumerate() {
            cells.push(match i {
                2 => row().flex(1).pointer_mode(PointerMode::Transparent),
                0 => gap(1),
                _ => gap(2),
            });
            cells.push(node);
        }
        cells.push(gap(1));
        return row().h(Sizing::Cells(1)).children(cells);
    }
    col().children(
        nodes
            .into_iter()
            .map(|node| row().h(Sizing::Cells(1)).children([gap(1), node])),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::view::shell::frame::{frame_tree, Frame};
    use fresh_ui::{Input, Mods, Point, Size, Ui};

    fn prompt() -> Trust {
        Trust {
            captures: true,
            title: "Security Warning".into(),
            why: "rust-analyzer is waiting to start.".into(),
            path_label: "Path:".into(),
            path: "/home/u/projects/fresh".into(),
            detected: Some("Detected: .git, package.json".into()),
            everywhere_label: "Do this for every folder (A)".into(),
            everywhere: false,
            focus: TrustFocus::Restrict,
            trust_label: "Trust".into(),
            restrict_label: "Keep restricted".into(),
            dismiss_label: "Not now (Esc)".into(),
            width: 68,
            max_height: 22,
        }
    }

    fn laid_out(t: Trust, w: u16, h: u16) -> Ui<UiMsg> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                trust: Some(t),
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

    /// **The dialog is as tall as its rows, and nothing counts them.**
    ///
    /// The painter built a `Vec<Seg>`, took `segs.len()` for the height, then
    /// walked the same vector again to draw — with a comment saying the count
    /// existed so there was "no fixed height to drift out of sync".
    #[test]
    fn it_centres_at_its_own_width_and_its_rows_height() {
        let ui = laid_out(prompt(), 100, 40);
        let r = ui.rect_of(ui.find_by_key(&key()).expect("the dialog"));
        assert_eq!(r.w, 68, "its resolved width");
        assert_eq!(r.x, (100 - 68) / 2, "centred");
        assert!(r.h > 8 && r.h <= 22, "sized to its rows, capped: {}", r.h);
        assert_eq!(r.y, (40 - r.h as i32) / 2, "centred vertically");
    }

    /// The buttons answer their own presses, where recorded rectangles were
    /// compared against a click by hand; on rows of their own in a narrow
    /// dialog.
    #[test]
    fn the_buttons_answer_their_own_presses() {
        for width in [68, 40] {
            let mut ui = laid_out(Trust { width, ..prompt() }, 100, 40);
            let mut rows = Vec::new();
            for (key, fact) in [
                (answer_key(true), UiFact::TrustAnswer(true)),
                (answer_key(false), UiFact::TrustAnswer(false)),
                (dismiss_key(), UiFact::TrustDismiss),
            ] {
                let r = ui.rect_of(ui.find_by_key(&key).expect("a button"));
                rows.push(r.y);
                assert_eq!(
                    facts(ui.dispatch(Input::press(
                        Point::new(r.x + 1, r.y),
                        MouseButton::Left,
                        Mods::NONE
                    ))),
                    vec![fact],
                );
            }
            rows.dedup();
            assert_eq!(rows.len(), if width == 68 { 1 } else { 3 });
        }
        let mut ui = laid_out(prompt(), 100, 40);
        let every = ui.rect_of(ui.find_by_key(&everywhere_key()).expect("the checkbox"));
        assert_eq!(
            facts(ui.dispatch(Input::press(
                Point::new(every.x + 1, every.y),
                MouseButton::Left,
                Mods::NONE
            ))),
            vec![UiFact::TrustEverywhere],
        );
    }

    /// **Nothing outside it is interactive.** That is what `capture_mouse`
    /// was: a band ahead of every walk, claiming the whole mouse channel.
    /// `Modality::Exclusive` is the same statement, made by the layer.
    #[test]
    fn a_press_outside_reaches_nothing() {
        let mut ui = laid_out(prompt(), 100, 40);
        let got = ui.dispatch(Input::press(
            Point::new(2, 1),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert!(facts(got).is_empty(), "nothing outside answers");
    }

    /// It dims the whole frame, which `view::dimming::apply_dimming` did by
    /// hand immediately before painting the dialog.
    #[test]
    fn it_dims_the_frame_behind_it() {
        let ui = laid_out(prompt(), 100, 40);
        let scrims = ui
            .spec()
            .items
            .iter()
            .filter(|i| matches!(i.draw, fresh_ui::Draw::Scrim(fresh_ui::Scrim::Dim)))
            .count();
        assert_eq!(scrims, 1, "one dim pass over the frame");
    }
}
