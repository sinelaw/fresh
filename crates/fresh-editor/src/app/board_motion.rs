//! A card dragged across a `Board` widget, and the gaps it opens and closes.
//!
//! The board's spec is the plugin's; where the card is while it is held, and
//! the space the cards around it make for it, are the host's. So the host
//! keeps the drag here and lays it into the spec the panel is *drawn* from —
//! never into the plugin's copy — as `tree_move_preview` does for a tree:
//!
//! - **Lifted**, the card leaves a gap of its own height where it was, and
//!   the cards of its column stay where they are.
//! - **Over a place**, a gap opens there, growing a row at a time and pushing
//!   the cards below it down; the gap it was opening before closes the same
//!   way. Over the gap it left, nothing opens: that is where it is.
//! - **Dropped**, the card shows in the gap it opened at once, the plugin
//!   hears `move`, and the gap it left closes, the cards below moving up into
//!   it. Until the plugin sends the board again, the card is drawn where it
//!   was dropped, so it never jumps back first.
//! - **Let go anywhere else**, it is back where it was and every gap closes.
//!
//! Each gap's height is read off the clock every frame, so a late frame skips
//! rows rather than slowing the motion; with `editor.animations` off every
//! gap is at its end at once.

use std::rc::Rc;
use std::time::{Duration, Instant};

use fresh_core::api::{BoardCard, BoardColumn, BoardGap, WidgetSpec};

use crate::view::shell::widgets::Slot;
use crate::widgets::kinds::board::columns_of;
use crate::widgets::PanelKey;

/// How long a gap takes to open or close all the way.
const SLIDE: Duration = Duration::from_millis(160);
/// A frame while something slides.
const FRAME: Duration = Duration::from_millis(16);
/// How long a dropped card is drawn where it was dropped if the plugin never
/// sends the board again.
const SETTLE: Duration = Duration::from_millis(1500);

/// A place on a board: a column, and an index among its cards with the
/// dragged one taken out — what `move` says.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Place {
    pub column: String,
    pub index: usize,
}

/// A gap opening or closing.
#[derive(Debug, Clone)]
struct Slide {
    at: Place,
    from: f32,
    to: f32,
    start: Instant,
}

impl Slide {
    fn rows(&self, now: Instant, animations: bool) -> f32 {
        let t = match animations {
            false => 1.0,
            true => (now.saturating_duration_since(self.start).as_secs_f32() / SLIDE.as_secs_f32())
                .min(1.0),
        };
        // Ease out: quick to start, settling into place.
        let e = 1.0 - (1.0 - t) * (1.0 - t);
        self.from + (self.to - self.from) * e
    }

    fn done(&self, now: Instant, animations: bool) -> bool {
        !animations || now.saturating_duration_since(self.start) >= SLIDE
    }

    /// Head for `to` rows from wherever it has got to.
    fn toward(&mut self, to: f32, now: Instant, animations: bool) {
        self.from = self.rows(now, animations);
        self.to = to;
        self.start = now;
    }
}

#[derive(Debug, Clone)]
struct Dropped {
    at: Place,
    /// The spec the panel had when the card was dropped: once the plugin
    /// sends another, its placement is the card's.
    spec: Rc<WidgetSpec>,
    since: Instant,
}

impl Dropped {
    /// The plugin has sent the board since the drop (`now`: the panel's
    /// spec, `None` once the panel is gone).
    fn answered(&self, now: Option<&Rc<WidgetSpec>>) -> bool {
        now.is_none_or(|s| !Rc::ptr_eq(s, &self.spec))
    }
}

/// One card's drag on one board, and what is still sliding after it.
#[derive(Debug, Clone)]
pub(crate) struct BoardMotion {
    pub panel_key: PanelKey,
    pub slot: Slot,
    pub widget_key: String,
    /// The card, as it was when it was picked up.
    card: BoardCard,
    /// Where it was picked up from.
    source: Place,
    /// Rows the card takes.
    height: u32,
    /// The pointer has left the card: it is drawn as the gap it left.
    lifted: bool,
    /// Where it would land, as the pointer events of this move say so far.
    pending: Option<Place>,
    /// Where the gap is open (or opening).
    target: Option<Place>,
    slides: Vec<Slide>,
    dropped: Option<Dropped>,
    /// The drag is over (dropped or let go); only the motion is left.
    released: bool,
}

/// The end of column `column`, given the card being dragged: after its last
/// card but that one.
fn end_of(cols: &[BoardColumn], dragged: &str, column: &str) -> Option<Place> {
    let col = cols.iter().find(|c| c.key == column)?;
    let index = col
        .cards
        .iter()
        .filter(|c| c.gap.is_none() && c.key != dragged)
        .count();
    Some(Place {
        column: column.to_string(),
        index,
    })
}

/// What a board event's payload says about where it is: the place a drop
/// there means, given the card being dragged. `None` on that card itself.
fn place_of(cols: &[BoardColumn], dragged: &str, payload: &serde_json::Value) -> Option<Place> {
    let column = payload.get("column")?.as_str()?;
    if payload.get("gap").is_some() {
        let index = payload.get("index")?.as_u64()? as usize;
        return Some(Place {
            column: column.to_string(),
            index,
        });
    }
    if payload.get("end").is_some() {
        return end_of(cols, dragged, column);
    }
    let key = payload.get("key")?.as_str()?;
    if key == dragged {
        return None;
    }
    let col = cols.iter().find(|c| c.key == column)?;
    let index = col
        .cards
        .iter()
        .filter(|c| c.gap.is_none() && c.key != dragged)
        .position(|c| c.key == key)?;
    Some(Place {
        column: column.to_string(),
        index,
    })
}

/// The card key a board event is on, if it is on one.
fn event_card(event: &crate::widgets::WidgetEvent) -> Option<&str> {
    event.payload.get("key").and_then(|v| v.as_str())
}

impl BoardMotion {
    /// Point the open gap at `to`: the one open now closes from wherever it
    /// has got to, and one opens at `to` — reopening from its own height if
    /// it was still closing. Over the card's own place, nothing opens.
    fn retarget(&mut self, to: Option<Place>, now: Instant, animations: bool) {
        let to = to.filter(|p| *p != self.source);
        if to == self.target {
            return;
        }
        let full = self.height as f32;
        for s in self.slides.iter_mut() {
            if s.to > 0.0 && Some(&s.at) != to.as_ref() {
                s.toward(0.0, now, animations);
            }
        }
        if let Some(at) = &to {
            match self.slides.iter_mut().find(|s| &s.at == at) {
                Some(s) => s.toward(full, now, animations),
                None => self.slides.push(Slide {
                    at: at.clone(),
                    from: 0.0,
                    to: full,
                    start: now,
                }),
            }
        }
        self.target = to;
    }

    /// Let the card go at `to` (`spec`: the panel's spec as it is now). It
    /// takes the gap it opened there, whole, and is drawn there until the
    /// plugin answers; every other gap — the one it left too — closes.
    fn drop_at(&mut self, to: Place, spec: Rc<WidgetSpec>, now: Instant, animations: bool) {
        self.released = true;
        self.lifted = false;
        self.slides.retain(|s| s.at != to);
        for s in self.slides.iter_mut() {
            s.toward(0.0, now, animations);
        }
        self.slides.push(Slide {
            at: self.source.clone(),
            from: self.height as f32,
            to: 0.0,
            start: now,
        });
        self.target = None;
        self.dropped = Some(Dropped {
            at: to,
            spec,
            since: now,
        });
    }

    fn sliding(&self, now: Instant, animations: bool) -> bool {
        self.slides.iter().any(|s| !s.done(now, animations))
    }
}

impl crate::app::Editor {
    fn board_animations(&self) -> bool {
        self.config.editor.animations
    }

    /// A draggable card was pressed: hold it, not yet lifted — a release
    /// back on it is a click.
    pub(crate) fn board_drag_start(&mut self, slot: Slot, event: &crate::widgets::WidgetEvent) {
        let Some(panel_key) = self.panel_key_of_slot(&slot) else {
            return;
        };
        let Some(key) = event_card(event) else {
            return;
        };
        let Some(cols) = self
            .widget_registry
            .get(&panel_key)
            .and_then(|p| columns_of(&p.spec, &event.widget_key))
        else {
            return;
        };
        let Some(at) = crate::widgets::kinds::board::locate(cols, key) else {
            return;
        };
        let card = cols[at.column].cards[at.index].clone();
        let height = crate::widgets::render::board_card_rows(&card.lines);
        let source = Place {
            column: cols[at.column].key.clone(),
            index: cols[at.column].cards[..at.index]
                .iter()
                .filter(|c| c.gap.is_none())
                .count(),
        };
        self.board_motion = Some(BoardMotion {
            panel_key,
            slot,
            widget_key: event.widget_key.clone(),
            card,
            source,
            height,
            lifted: false,
            pending: None,
            target: None,
            slides: Vec::new(),
            dropped: None,
            released: false,
        });
    }

    /// Whether `event` is on the board a card is held on (picked up, not yet
    /// let go).
    fn held_board(&self, slot: Slot, event: &crate::widgets::WidgetEvent) -> bool {
        self.board_motion
            .as_ref()
            .is_some_and(|m| !m.released && m.slot == slot && m.widget_key == event.widget_key)
    }

    /// The motion, and the columns of its board as the plugin has them.
    fn held_columns(&self) -> Option<(&BoardMotion, &[BoardColumn])> {
        let m = self.board_motion.as_ref()?;
        let cols = columns_of(&self.widget_registry.get(&m.panel_key)?.spec, &m.widget_key)?;
        Some((m, cols))
    }

    /// The place `event` is on, for the held card: on the card itself, its
    /// own place.
    fn board_place(&self, event: &crate::widgets::WidgetEvent) -> Option<Place> {
        let (m, cols) = self.held_columns()?;
        if event_card(event) == Some(m.card.key.as_str()) {
            return Some(m.source.clone());
        }
        place_of(cols, &m.card.key, &event.payload)
    }

    /// The pointer came onto a place on the board while a card is held.
    /// Settled once the whole pointer event is in ([`Self::flush_board_motion`]):
    /// coming off one card and onto the next is one move.
    pub(crate) fn board_drag_over(&mut self, slot: Slot, event: &crate::widgets::WidgetEvent) {
        if !self.held_board(slot, event) {
            return;
        }
        let place = self.board_place(event);
        if let Some(m) = self.board_motion.as_mut() {
            m.pending = place;
        }
    }

    /// The pointer went off a place: a card or a gap leaves the drag over its
    /// column's end (the column is still under the pointer, or its own leave
    /// follows); the column leaves it over nothing.
    pub(crate) fn board_drag_leave(&mut self, slot: Slot, event: &crate::widgets::WidgetEvent) {
        if !self.held_board(slot, event) {
            return;
        }
        let place = self.board_place(event);
        let Some((m, cols)) = self.held_columns() else {
            return;
        };
        if m.pending.is_none() || m.pending != place {
            return;
        }
        let next = match event.payload.get("end").is_some() {
            true => None,
            false => place.and_then(|p| end_of(cols, &m.card.key, &p.column)),
        };
        if let Some(m) = self.board_motion.as_mut() {
            m.pending = next;
        }
    }

    /// Settle what this pointer event did to the held card: lift it the first
    /// time it is off its own place, and point the open gap where it is now.
    pub(crate) fn flush_board_motion(&mut self) {
        let now = self.time_source().now();
        let animations = self.board_animations();
        let Some(m) = self.board_motion.as_mut() else {
            return;
        };
        if m.released {
            return;
        }
        if !m.lifted && m.pending.is_some() && m.pending.as_ref() != Some(&m.source) {
            m.lifted = true;
        }
        if !m.lifted {
            return;
        }
        let to = m.pending.clone();
        m.retarget(to, now, animations);
        self.shell_description_stale = true;
    }

    /// The held card was released on `event`'s place. A release back on the
    /// card before it ever left is the click it was (`true`: the caller
    /// delivers the press). Anywhere else on the board is a `move`, which the
    /// plugin hears; the card is drawn there from now on and the gap it left
    /// closes.
    pub(crate) fn board_drop(&mut self, slot: Slot, event: &crate::widgets::WidgetEvent) -> bool {
        if !self.held_board(slot, event) {
            return false;
        }
        let place = self.board_place(event);
        let Some((m, cols)) = self.held_columns() else {
            return false;
        };
        let click = !m.lifted && event_card(event) == Some(m.card.key.as_str());
        let to = place.filter(|p| *p != m.source);
        let from = cols.iter().position(|c| c.key == m.source.column);
        let into = to
            .as_ref()
            .and_then(|to| cols.iter().position(|c| c.key == to.column));
        let (Some(to), Some(from), Some(into)) = (to, from, into) else {
            self.board_cancel();
            return click;
        };
        let (name, payload) =
            crate::widgets::kinds::board::move_event(cols, &m.card.key, from, into, to.index);
        let (panel_key, widget_key, key) = (
            m.panel_key.clone(),
            m.widget_key.clone(),
            m.card.key.clone(),
        );
        let now = self.time_source().now();
        let animations = self.board_animations();
        let Some(panel) = self.widget_registry.get_mut(&panel_key) else {
            return false;
        };
        let spec = panel.spec.clone();
        // The moved card is the selection, wherever the plugin puts it.
        crate::widgets::kinds::board::select_key(panel, &widget_key, &key);
        if let Some(m) = self.board_motion.as_mut() {
            m.drop_at(to, spec, now, animations);
        }
        self.fire_widget_event(&panel_key, widget_key, name, payload);
        self.shell_description_stale = true;
        false
    }

    /// The drag ended without a drop on the board: the card is back where
    /// it was, and every gap closes.
    pub(crate) fn board_cancel(&mut self) {
        let now = self.time_source().now();
        let animations = self.board_animations();
        let Some(m) = self.board_motion.as_mut() else {
            return;
        };
        if m.released {
            return;
        }
        m.retarget(None, now, animations);
        m.lifted = false;
        m.released = true;
        self.shell_description_stale = true;
    }

    /// Whether the plugin has answered the motion's drop, if it had one.
    fn board_answered(&self, m: &BoardMotion) -> bool {
        m.dropped
            .as_ref()
            .is_some_and(|d| d.answered(self.widget_registry.get(&m.panel_key).map(|p| &p.spec)))
    }

    /// Forget a motion that has nothing left to show. True while one still
    /// owes frames.
    pub(crate) fn step_board_motion(&mut self) -> bool {
        let now = self.time_source().now();
        let animations = self.board_animations();
        let answered = self
            .board_motion
            .as_ref()
            .is_some_and(|m| self.board_answered(m));
        let Some(m) = self.board_motion.as_mut() else {
            return false;
        };
        if let Some(d) = &m.dropped {
            if answered || now.saturating_duration_since(d.since) >= SETTLE {
                m.dropped = None;
                self.shell_description_stale = true;
            }
        }
        let sliding = m.sliding(now, animations);
        if !sliding {
            let before = m.slides.len();
            m.slides.retain(|s| s.to > 0.0);
            if m.slides.len() != before {
                self.shell_description_stale = true;
            }
        }
        if m.released && m.slides.is_empty() && m.dropped.is_none() {
            self.board_motion = None;
            self.shell_description_stale = true;
            return false;
        }
        if sliding {
            self.shell_description_stale = true;
        }
        sliding
    }

    /// When the board's motion next moves, for the loop to wake.
    pub(crate) fn board_motion_deadline(&self) -> Option<Instant> {
        let m = self.board_motion.as_ref()?;
        let now = self.time_source().now();
        match m.sliding(now, self.board_animations()) {
            true => Some(now + FRAME),
            false => m.dropped.as_ref().map(|d| d.since + SETTLE),
        }
    }

    /// The spec `key`'s panel is drawn from, with the held card and its gaps
    /// laid into the board they are on. Untouched — the same handle — when
    /// no motion is on this panel.
    pub(crate) fn with_board_motion(
        &self,
        key: &PanelKey,
        mut spec: Rc<WidgetSpec>,
    ) -> Rc<WidgetSpec> {
        let Some(m) = self.board_motion.as_ref().filter(|m| &m.panel_key == key) else {
            return spec;
        };
        if !m.lifted && m.slides.is_empty() && m.dropped.is_none() {
            return spec;
        }
        let now = self.time_source().now();
        let animations = self.board_animations();
        let answered = self.board_answered(m);
        splice_board(Rc::make_mut(&mut spec), m, now, animations, answered);
        spec
    }
}

/// What goes into a column, in "dragged card taken out" places.
enum Laid {
    Card(BoardCard),
    Gap(BoardGap),
}

/// Lay `m` into the board it names inside `spec`.
fn splice_board(
    spec: &mut WidgetSpec,
    m: &BoardMotion,
    now: Instant,
    animations: bool,
    answered: bool,
) {
    let WidgetSpec::Board {
        columns,
        key: Some(key),
        ..
    } = &mut *spec
    else {
        for c in spec.children_mut() {
            splice_board(c, m, now, animations, answered);
        }
        return;
    };
    if *key != m.widget_key {
        return;
    }
    // The card out of wherever the plugin has it.
    let mut card = m.card.clone();
    let mut held: Option<Place> = None;
    for col in columns.iter_mut() {
        if let Some(i) = col.cards.iter().position(|c| c.key == m.card.key) {
            card = col.cards.remove(i);
            held = Some(Place {
                column: col.key.clone(),
                index: i,
            });
            break;
        }
    }
    let mut laid: Vec<(Place, u8, Laid)> = Vec::new();
    // Where the card itself is drawn: nowhere while it is lifted; where it
    // was dropped until the plugin answers; else where the plugin has it.
    let card_at = match (&m.dropped, m.lifted) {
        (_, true) => None,
        (Some(d), false) if !answered && held.as_ref() == Some(&m.source) => Some(d.at.clone()),
        _ => held,
    };
    if let Some(at) = card_at {
        laid.push((at, 1, Laid::Card(card.clone())));
    }
    let full = m.height;
    if m.lifted {
        laid.push((
            m.source.clone(),
            0,
            Laid::Gap(BoardGap {
                rows: full,
                full,
                column: m.source.column.clone(),
                index: m.source.index,
                landing: false,
            }),
        ));
    }
    for s in &m.slides {
        let rows = s.rows(now, animations).round().max(0.0) as u32;
        if rows == 0 {
            continue;
        }
        laid.push((
            s.at.clone(),
            2,
            Laid::Gap(BoardGap {
                rows: rows.min(full),
                full,
                column: s.at.column.clone(),
                index: s.at.index,
                landing: s.to > 0.0 && m.lifted,
            }),
        ));
    }
    // Highest place first, so each insert leaves the places below it valid;
    // at one place, the lowest order ends up first.
    laid.sort_by_key(|l| std::cmp::Reverse((l.0.index, l.1)));
    for (n, (at, _, what)) in laid.into_iter().enumerate() {
        let Some(col) = columns.iter_mut().find(|c| c.key == at.column) else {
            continue;
        };
        let i = at.index.min(col.cards.len());
        let item = match what {
            Laid::Card(c) => c,
            Laid::Gap(g) => BoardCard {
                key: format!("\u{0}gap:{n}"),
                lines: match g.landing {
                    true => card.lines.clone(),
                    false => Vec::new(),
                },
                draggable: false,
                gap: Some(g),
            },
        };
        col.cards.insert(i, item);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use fresh_core::text_property::TextPropertyEntry;

    fn card(k: &str) -> BoardCard {
        BoardCard {
            key: k.into(),
            lines: vec![TextPropertyEntry::text(k), TextPropertyEntry::text("")],
            draggable: true,
            gap: None,
        }
    }

    fn cols() -> Vec<BoardColumn> {
        let col = |k: &str, cards: &[&str]| BoardColumn {
            key: k.into(),
            heading: TextPropertyEntry::text(k),
            accent: None,
            empty_text: None,
            cards: cards.iter().map(|c| card(c)).collect(),
        };
        vec![col("todo", &["a", "b", "c"]), col("done", &["d", "e"])]
    }

    fn motion(lifted: bool) -> BoardMotion {
        BoardMotion {
            panel_key: PanelKey::new("test", 1),
            slot: Slot::Floating,
            widget_key: "board".into(),
            card: card("b"),
            source: Place {
                column: "todo".into(),
                index: 1,
            },
            height: 4,
            lifted,
            pending: None,
            target: None,
            slides: Vec::new(),
            dropped: None,
            released: false,
        }
    }

    fn spec() -> WidgetSpec {
        WidgetSpec::Board {
            columns: cols(),
            selected: None,
            key: Some("board".into()),
        }
    }

    fn drawn(m: &BoardMotion, now: Instant, answered: bool) -> Vec<Vec<String>> {
        let mut spec = spec();
        splice_board(&mut spec, m, now, true, answered);
        let WidgetSpec::Board { columns, .. } = spec else {
            unreachable!()
        };
        columns
            .iter()
            .map(|c| {
                c.cards
                    .iter()
                    .map(|x| match &x.gap {
                        Some(g) => format!("[{}{}]", g.rows, if g.landing { "*" } else { "" }),
                        None => x.key.clone(),
                    })
                    .collect()
            })
            .collect()
    }

    #[test]
    fn places_count_the_cards_with_the_dragged_one_taken_out() {
        let cols = cols();
        let at = |p: serde_json::Value| place_of(&cols, "b", &p);
        assert_eq!(
            at(serde_json::json!({ "key": "c", "column": "todo" })),
            Some(Place {
                column: "todo".into(),
                index: 1
            }),
            "c is second once b is out"
        );
        assert_eq!(
            at(serde_json::json!({ "column": "done", "end": true })),
            Some(Place {
                column: "done".into(),
                index: 2
            })
        );
        assert_eq!(
            at(serde_json::json!({ "key": "b", "column": "todo" })),
            None
        );
    }

    #[test]
    fn a_lifted_card_leaves_its_gap_and_opens_one_where_it_would_land() {
        let t0 = Instant::now();
        let mut m = motion(true);
        assert_eq!(
            drawn(&m, t0, false),
            vec![vec!["a", "[4]", "c"], vec!["d", "e"]],
            "the card's own place, held open; nothing moves"
        );
        m.retarget(
            Some(Place {
                column: "done".into(),
                index: 1,
            }),
            t0,
            true,
        );
        assert_eq!(
            drawn(&m, t0, false)[1],
            vec!["d", "e"],
            "a gap opens from nothing"
        );
        let mid = drawn(&m, t0 + SLIDE / 2, false);
        assert!(
            matches!(mid[1][1].as_str(), "[2*]" | "[3*]"),
            "half way, part open: {mid:?}"
        );
        assert_eq!(
            drawn(&m, t0 + SLIDE, false)[1],
            vec!["d", "[4*]", "e"],
            "open, pushing e down, outlined as where the card lands"
        );
        // Over its own place again: the gap closes, the one it left stays.
        m.retarget(Some(m.source.clone()), t0 + SLIDE, true);
        assert_eq!(drawn(&m, t0 + SLIDE * 3, false)[1], vec!["d", "e"]);
        assert_eq!(drawn(&m, t0 + SLIDE * 3, false)[0], vec!["a", "[4]", "c"]);
    }

    #[test]
    fn a_dropped_card_shows_where_it_landed_and_its_old_gap_closes() {
        let t0 = Instant::now();
        let mut m = motion(true);
        let to = Place {
            column: "done".into(),
            index: 0,
        };
        m.retarget(Some(to.clone()), t0, true);
        m.drop_at(to, Rc::new(spec()), t0, true);
        assert_eq!(
            drawn(&m, t0, false),
            vec![vec!["a", "[4]", "c"], vec!["b", "d", "e"]],
            "in its new place at once, the old gap still open"
        );
        assert_eq!(
            drawn(&m, t0 + SLIDE, false),
            vec![vec!["a", "c"], vec!["b", "d", "e"]],
            "the old gap closed: c moved up"
        );
        // The plugin answered by putting it elsewhere: its placement wins.
        assert_eq!(drawn(&m, t0 + SLIDE, true)[0], vec!["a", "b", "c"]);
    }

    #[test]
    fn a_move_down_its_own_column_lands_below_the_gap_it_left() {
        let t0 = Instant::now();
        let mut m = motion(true);
        let to = Place {
            column: "todo".into(),
            index: 2,
        };
        m.retarget(Some(to.clone()), t0, true);
        assert_eq!(
            drawn(&m, t0 + SLIDE, false)[0],
            vec!["a", "[4]", "c", "[4*]"],
            "below c, after the gap b left"
        );
    }
}
