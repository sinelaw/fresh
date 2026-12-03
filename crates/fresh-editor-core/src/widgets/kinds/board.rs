//! `Board` — a kanban board: columns of cards, one selection across them.
//!
//! The selection is a card *key*, not a position: cards move between columns
//! under it (a drop, `Shift`+arrow, the plugin's own refresh), and the
//! selection goes with the card. Navigation is the board's own, so the board
//! needs none of the focus-hopping a row of separate lists would: `↑` `↓`
//! within a column, `←` `→` to the nearest card of the next column that has
//! cards, Home / End to a column's ends.
//!
//! Moving a card is the plugin's to make — the card is its data — so the
//! board only says what the user asked for: `move` `{ key, from, to, index }`,
//! `index` counted among `to`'s cards with the moved card taken out. The
//! pointer half (dragging, the gaps, their animation) is the host shell's,
//! which raises the same event on a drop.

use std::collections::HashMap;

use fresh_core::api::{BoardColumn, WidgetSpec};
use serde_json::json;

use super::WidgetImpl;
use crate::widgets::registry::WidgetInstanceState;

pub struct Board;

/// Where a card is on a board: column index, card index, and its key.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct At {
    pub column: usize,
    pub index: usize,
    pub key: String,
}

fn columns(spec: &WidgetSpec) -> &[BoardColumn] {
    match spec {
        WidgetSpec::Board { columns, .. } => columns,
        _ => &[],
    }
}

/// The columns of the board `widget_key` within `spec`; `None` when that
/// widget is not a board.
pub fn columns_of<'a>(spec: &'a WidgetSpec, widget_key: &str) -> Option<&'a [BoardColumn]> {
    match crate::widgets::actions::find_widget_by_key(spec, widget_key)? {
        WidgetSpec::Board { columns, .. } => Some(columns),
        _ => None,
    }
}

/// Select the card `key` on the board `widget_key` of `panel` — a click, a
/// drop, the plugin's `SetSelectedKey` — forgetting the card `←`/`→` last
/// left. `false`, and nothing changed, when the card is not on that board.
pub fn select_key(
    panel: &mut crate::widgets::WidgetPanelState,
    widget_key: &str,
    key: &str,
) -> bool {
    if columns_of(&panel.spec, widget_key).is_none_or(|cols| locate(cols, key).is_none()) {
        return false;
    }
    set_selected(panel, widget_key, key);
    true
}

fn set_selected(panel: &mut crate::widgets::WidgetPanelState, widget_key: &str, key: &str) {
    panel.instance_states.insert(
        widget_key.to_string(),
        WidgetInstanceState::Board {
            selected: Some(key.to_string()),
            back: None,
        },
    );
}

/// Where the card `key` is, if it is on the board.
pub fn locate(cols: &[BoardColumn], key: &str) -> Option<At> {
    cols.iter().enumerate().find_map(|(c, col)| {
        col.cards
            .iter()
            .position(|x| x.key == key && x.gap.is_none())
            .map(|i| At {
                column: c,
                index: i,
                key: key.to_string(),
            })
    })
}

/// The first card of the board, column by column.
fn first_card(cols: &[BoardColumn]) -> Option<At> {
    cols.iter().enumerate().find_map(|(c, col)| {
        col.cards.iter().position(|x| x.gap.is_none()).map(|i| At {
            column: c,
            index: i,
            key: col.cards[i].key.clone(),
        })
    })
}

/// **The selected card, wherever it is now.** The stored key while that
/// card is on the board; else the spec's seed while it is; else the first
/// card. `None` for a board with no cards.
pub fn resolve(
    spec: &WidgetSpec,
    widget_key: &str,
    states: &HashMap<String, WidgetInstanceState>,
) -> Option<At> {
    let cols = columns(spec);
    let stored = match states.get(widget_key) {
        Some(WidgetInstanceState::Board { selected, .. }) => selected.clone(),
        _ => None,
    };
    let seed = match spec {
        WidgetSpec::Board { selected, .. } => selected.clone(),
        _ => None,
    };
    stored
        .and_then(|k| locate(cols, &k))
        .or_else(|| seed.and_then(|k| locate(cols, &k)))
        .or_else(|| first_card(cols))
}

/// The card `←`/`→` last left on this board (see `WidgetInstanceState`).
fn back_of(widget_key: &str, states: &HashMap<String, WidgetInstanceState>) -> Option<String> {
    match states.get(widget_key) {
        Some(WidgetInstanceState::Board { back, .. }) => back.clone(),
        _ => None,
    }
}

/// The `{ key, column }` payload `select` and `activate` carry for `at`.
fn card_payload(cols: &[BoardColumn], at: &At) -> serde_json::Value {
    json!({ "key": at.key, "column": cols[at.column].key })
}

/// Move the selection `from` → `to`, queueing `select` when it moved.
/// `back` is the card a step across leaves (`None`: keep the one recorded).
fn select(
    cols: &[BoardColumn],
    widget_key: &str,
    panel: &mut crate::widgets::WidgetPanelState,
    from: &At,
    to: At,
    back: Option<String>,
    fx: &mut super::KeyFx,
) {
    let back = back.or_else(|| back_of(widget_key, &panel.instance_states));
    if *from != to {
        fx.events
            .push(("select".to_string(), card_payload(cols, &to)));
    }
    panel.instance_states.insert(
        widget_key.to_string(),
        WidgetInstanceState::Board {
            selected: Some(to.key),
            back,
        },
    );
}

/// The card `delta` columns from `at` in the next column that has cards:
/// `back` when it is in that column (the card a step across came from, so
/// `→` then `←` returns to it), else the one at the nearest height.
fn across(cols: &[BoardColumn], at: &At, delta: i32, back: Option<&str>) -> Option<At> {
    let mut c = at.column as i32 + delta;
    while c >= 0 && (c as usize) < cols.len() {
        let col = &cols[c as usize];
        if !col.cards.is_empty() {
            let i = back
                .and_then(|b| col.cards.iter().position(|x| x.key == b && x.gap.is_none()))
                .unwrap_or_else(|| at.index.min(col.cards.len() - 1));
            return Some(At {
                column: c as usize,
                index: i,
                key: col.cards[i].key.clone(),
            });
        }
        c += delta;
    }
    None
}

fn within(cols: &[BoardColumn], at: &At, index: usize) -> Option<At> {
    let col = &cols[at.column];
    let i = index.min(col.cards.len().saturating_sub(1));
    col.cards.get(i).map(|x| At {
        column: at.column,
        index: i,
        key: x.key.clone(),
    })
}

/// The `move` a `Shift`+arrow asks for: the column beside (any, an empty
/// one too) at the same height, or one place up or down in its own. `None`
/// at a wall.
pub fn shifted(cols: &[BoardColumn], at: &At, dx: i32, dy: i32) -> Option<(usize, usize)> {
    if dx != 0 {
        let c = at.column as i32 + dx;
        if c < 0 || c as usize >= cols.len() {
            return None;
        }
        let to = c as usize;
        return Some((to, at.index.min(cols[to].cards.len())));
    }
    let len = cols[at.column].cards.len();
    let i = at.index as i32 + dy;
    if i < 0 || i as usize >= len {
        return None;
    }
    Some((at.column, i as usize))
}

/// The `move` event for `key` from `from` to column `to` at `index`.
pub fn move_event(
    cols: &[BoardColumn],
    key: &str,
    from: usize,
    to: usize,
    index: usize,
) -> (String, serde_json::Value) {
    (
        "move".to_string(),
        json!({ "key": key, "from": cols[from].key, "to": cols[to].key, "index": index }),
    )
}

impl WidgetImpl for Board {
    fn box_meta(&self, spec: &WidgetSpec) -> super::BoxMeta {
        let mut m = super::BoxMeta::plain("board");
        if let WidgetSpec::Board { key: Some(k), .. } = spec {
            if !k.is_empty() {
                m.key = Some(k.clone());
                m.focusable = true;
                m.scrollable = true;
            }
        }
        m
    }

    fn on_key(
        &self,
        spec: &WidgetSpec,
        widget_key: &str,
        panel: &mut crate::widgets::WidgetPanelState,
        viewport: super::Viewport,
        key: &crate::keys::KeySeq,
        fx: &mut super::KeyFx,
    ) -> super::KeyDisposition {
        use crossterm::event::{KeyCode, KeyModifiers};
        let Some(key) = key.single() else {
            return super::KeyDisposition::Pass;
        };
        let cols = columns(spec);
        let Some(at) = resolve(spec, widget_key, &panel.instance_states) else {
            // A board with no cards still holds the keys it would use: an
            // arrow passed on walks focus out to whatever is beside it (a
            // header's dropdown, which takes ←/→ as "the next option").
            let nav = matches!(
                key.code(),
                KeyCode::Up
                    | KeyCode::Down
                    | KeyCode::Left
                    | KeyCode::Right
                    | KeyCode::Home
                    | KeyCode::End
                    | KeyCode::PageUp
                    | KeyCode::PageDown
            );
            let mods = key.mods();
            return if nav && (mods.is_empty() || mods == KeyModifiers::SHIFT) {
                super::KeyDisposition::Consumed
            } else {
                super::KeyDisposition::Pass
            };
        };
        let mods = key.mods();
        if mods == KeyModifiers::SHIFT {
            let (dx, dy) = match key.code() {
                KeyCode::Left => (-1, 0),
                KeyCode::Right => (1, 0),
                KeyCode::Up => (0, -1),
                KeyCode::Down => (0, 1),
                _ => return super::KeyDisposition::Pass,
            };
            if !cols[at.column].cards[at.index].draggable {
                return super::KeyDisposition::Pass;
            }
            if let Some((to, index)) = shifted(cols, &at, dx, dy) {
                fx.events
                    .push(move_event(cols, &at.key, at.column, to, index));
            }
            return super::KeyDisposition::Consumed;
        }
        if !mods.is_empty() {
            return super::KeyDisposition::Pass;
        }
        // A page is a window of cards less one, so the card at the edge
        // stays in view as the context of the next.
        let page = viewport.items.saturating_sub(1).max(1) as usize;
        let to = match key.code() {
            KeyCode::Up => within(cols, &at, at.index.saturating_sub(1)),
            KeyCode::Down => within(cols, &at, at.index + 1),
            KeyCode::Left | KeyCode::Right => {
                let back = back_of(widget_key, &panel.instance_states);
                let dx = if key.code() == KeyCode::Left { -1 } else { 1 };
                // A move against a wall (no column that has cards that
                // way) is passed on, so the panel can move focus that way.
                let Some(to) = across(cols, &at, dx, back.as_deref()) else {
                    return super::KeyDisposition::Pass;
                };
                let left = Some(at.key.clone());
                select(cols, widget_key, panel, &at, to, left, fx);
                return super::KeyDisposition::Consumed;
            }
            KeyCode::Home => within(cols, &at, 0),
            KeyCode::End => within(cols, &at, usize::MAX),
            KeyCode::PageUp => within(cols, &at, at.index.saturating_sub(page)),
            KeyCode::PageDown => within(cols, &at, at.index + page),
            KeyCode::Enter => {
                fx.events
                    .push(("activate".to_string(), card_payload(cols, &at)));
                return super::KeyDisposition::Consumed;
            }
            _ => return super::KeyDisposition::Pass,
        };
        if let Some(to) = to {
            select(cols, widget_key, panel, &at, to, None, fx);
        }
        super::KeyDisposition::Consumed
    }

    /// A press on a card selects it; the hit's own `select` (or, on a
    /// double click, `activate`) then fires as recorded.
    fn on_pointer(
        &self,
        spec: &WidgetSpec,
        widget_key: &str,
        panel: &mut crate::widgets::WidgetPanelState,
        event_type: &str,
        payload: &serde_json::Value,
        _fx: &mut super::PointerFx,
    ) -> super::PointerDisposition {
        if event_type == "select" {
            if let Some(k) = payload.get("key").and_then(|v| v.as_str()) {
                if locate(columns(spec), k).is_some() {
                    set_selected(panel, widget_key, k);
                }
            }
        }
        super::PointerDisposition::Default
    }
}

/// The `activate` a double click on the selected card fires.
pub fn activate_event(
    spec: &WidgetSpec,
    widget_key: &str,
    panel: &crate::widgets::WidgetPanelState,
) -> Option<(String, serde_json::Value)> {
    let at = resolve(spec, widget_key, &panel.instance_states)?;
    Some(("activate".to_string(), card_payload(columns(spec), &at)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use fresh_core::api::BoardCard;
    use fresh_core::text_property::TextPropertyEntry;

    fn card(k: &str) -> BoardCard {
        BoardCard {
            key: k.into(),
            lines: vec![TextPropertyEntry::text(k)],
            draggable: true,
            gap: None,
        }
    }

    fn col(k: &str, cards: &[&str]) -> BoardColumn {
        BoardColumn {
            key: k.into(),
            heading: TextPropertyEntry::text(k),
            accent: None,
            empty_text: None,
            cards: cards.iter().map(|c| card(c)).collect(),
        }
    }

    fn board() -> WidgetSpec {
        WidgetSpec::Board {
            columns: vec![
                col("todo", &["a", "b", "c"]),
                col("empty", &[]),
                col("done", &["d"]),
            ],
            selected: None,
            key: Some("b".into()),
        }
    }

    fn at(spec: &WidgetSpec, states: &HashMap<String, WidgetInstanceState>) -> String {
        resolve(spec, "b", states).unwrap().key
    }

    #[test]
    fn the_selection_is_a_card_wherever_it_goes() {
        let spec = board();
        let mut states = HashMap::new();
        assert_eq!(at(&spec, &states), "a", "the first card by default");
        states.insert(
            "b".into(),
            WidgetInstanceState::Board {
                selected: Some("d".into()),
                back: None,
            },
        );
        assert_eq!(resolve(&spec, "b", &states).unwrap().column, 2);
        // The card moved to another column: the selection is still on it.
        let WidgetSpec::Board { columns, .. } = &spec else {
            unreachable!()
        };
        let mut moved = columns.clone();
        let d = moved[2].cards.remove(0);
        moved[0].cards.insert(1, d);
        let spec2 = WidgetSpec::Board {
            columns: moved,
            selected: None,
            key: Some("b".into()),
        };
        assert_eq!(
            resolve(&spec2, "b", &states).unwrap(),
            At {
                column: 0,
                index: 1,
                key: "d".into()
            }
        );
        // Gone from the board: back to the first card.
        states.insert(
            "b".into(),
            WidgetInstanceState::Board {
                selected: Some("zz".into()),
                back: None,
            },
        );
        assert_eq!(at(&spec, &states), "a");
    }

    #[test]
    fn left_and_right_skip_empty_columns_and_keep_the_height() {
        let WidgetSpec::Board { columns, .. } = board() else {
            unreachable!()
        };
        let c = At {
            column: 0,
            index: 2,
            key: "c".into(),
        };
        assert_eq!(
            across(&columns, &c, 1, None).unwrap().key,
            "d",
            "over the empty column, at the nearest height"
        );
        assert_eq!(across(&columns, &c, -1, None), None, "a wall");
        let d = At {
            column: 2,
            index: 0,
            key: "d".into(),
        };
        assert_eq!(across(&columns, &d, -1, None).unwrap().key, "a");
        assert_eq!(
            across(&columns, &d, -1, Some("c")).unwrap().key,
            "c",
            "back onto the card it came from"
        );
    }

    #[test]
    fn shift_arrows_ask_for_a_move() {
        let WidgetSpec::Board { columns, .. } = board() else {
            unreachable!()
        };
        let b = At {
            column: 0,
            index: 1,
            key: "b".into(),
        };
        assert_eq!(
            shifted(&columns, &b, 1, 0),
            Some((1, 0)),
            "into the empty column beside, at its end"
        );
        assert_eq!(shifted(&columns, &b, 0, -1), Some((0, 0)), "one place up");
        assert_eq!(shifted(&columns, &b, 0, 1), Some((0, 2)), "one place down");
        assert_eq!(shifted(&columns, &b, -1, 0), None, "a wall");
        let c = At {
            column: 0,
            index: 2,
            key: "c".into(),
        };
        assert_eq!(shifted(&columns, &c, 0, 1), None, "the bottom");
        assert_eq!(
            move_event(&columns, "b", 0, 2, 1).1,
            json!({ "key": "b", "from": "todo", "to": "done", "index": 1 })
        );
    }
}
