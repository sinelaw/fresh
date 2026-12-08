//! Rows dragged in a plugin panel: a `draggable` tree row, a `draggable`
//! board card, and the move preview a plugin plays in a tree while one is
//! held — written once for every host of panels, as the rest of a panel's
//! behaviour is ([`crate::app::panel_host`]).
//!
//! The tree reports where the drag is (`UiFact::WidgetDragStart`,
//! `WidgetDragOver`, `WidgetDragLeave`, `WidgetDrop`); what the drag means —
//! a click after all, a `drag` the plugin hears as it strays, a `drop`, a
//! board card's `move` and the gaps it opens — is decided here, from the
//! state a host keeps for it ([`DragHost`]). The board's motion and the
//! tree's preview are timed: a host reads its own clock ([`DragHost::drag_now`])
//! and lays the panel out again while they play.

use crate::app::board_motion::{BoardMotion, BoardMotions as _};
use crate::app::panel_host::PanelHost;
use crate::app::tree_move_preview::{TreeMovePreview, TreeMovePreviews as _};
use crate::view::shell::msg::UiFact;
use crate::view::shell::widgets::Slot;
use crate::widgets::PanelKey;

/// A draggable tree row held by the pointer (`TreeNode::draggable`).
///
/// **The press builds it whole, and the release takes it** — the rules of
/// `docs/internal/retained-mode-ui.md`, *A drag's state is the gesture's*.
/// The row took the pointer with `fresh_ui::Event::start_drag`, so the tree
/// routes the release back to it and tells the row under the pointer; this is
/// what the drag has to remember in between.
#[derive(Debug, Clone)]
pub(crate) struct WidgetDrag {
    pub slot: Slot,
    /// The press, whole: what a release back on its own row delivers as the
    /// click it was.
    pub press: crate::widgets::WidgetEvent,
    pub byte: Option<usize>,
    pub clicks: u8,
    /// The drag has been over another row. Back on its own row, the release
    /// is a drag given up rather than a click — and from the first stray on,
    /// the plugin hears where the drag is (`drag`, then `dragend`), so a
    /// plain click never flashes a drag's styling.
    pub strayed: bool,
    /// The row the drag is over.
    pub target: Option<String>,
    /// The row the plugin was last told the drag is over. Told once per
    /// pointer event ([`WidgetDrags::flush_widget_drag`]), so the leave from
    /// one row and the enter on the next — one move — reach it as the one
    /// change they are, not as "off every row" and then the row.
    pub announced: Option<String>,
    /// The pointer is on a move preview's empty row, which stands for where
    /// the drag already was ([`Self::announced`]) — whatever order the leave
    /// from that row and the enter on this one arrived in.
    pub on_preview_row: bool,
}

impl WidgetDrag {
    /// The press this drag began with, as the click a release back on it
    /// turns out to have been.
    fn into_click(self) -> UiFact {
        UiFact::WidgetHit {
            slot: self.slot,
            event: self.press,
            byte: self.byte,
            clicks: self.clicks,
        }
    }
}

/// The row a tree event names: its `key` in the payload.
fn row_key(ev: &crate::widgets::WidgetEvent) -> Option<&str> {
    ev.payload.get("key").and_then(|v| v.as_str())
}

/// What a host keeps for its panels' drags, and the facts about itself the
/// drags read.
pub(crate) trait DragHost: PanelHost {
    /// The tree row held, if one is.
    fn widget_drag(&self) -> Option<&WidgetDrag>;
    fn widget_drag_mut(&mut self) -> &mut Option<WidgetDrag>;
    /// The board card held, or still moving after it was let go.
    fn board_motion(&self) -> Option<&BoardMotion>;
    fn board_motion_mut(&mut self) -> &mut Option<BoardMotion>;
    /// The move previews playing in plugin trees.
    fn tree_move_previews(&self) -> &[TreeMovePreview];
    fn tree_move_previews_mut(&mut self) -> &mut Vec<TreeMovePreview>;
    /// The host's clock, which the motions are timed by.
    fn drag_now(&self) -> std::time::Instant;
    /// Whether motions play (`editor.animations`); off, each is at its end
    /// at once.
    fn animations(&self) -> bool;
    /// The panel a slot's facts are about.
    fn panel_of_slot(&self, slot: &Slot) -> Option<PanelKey>;
}

/// A panel's drags, for every [`DragHost`].
pub(crate) trait WidgetDrags: DragHost {
    /// A tree fact told in the plugin's own rows when a move preview's empty
    /// row is drawn among them (`TreeMovePreviews::unsplice_tree_event`); the
    /// other facts as they are. `None`: the fact is about the empty row, and
    /// does nothing.
    fn unspliced(&self, fact: UiFact) -> Option<UiFact> {
        Some(match fact {
            UiFact::WidgetHit {
                slot,
                event,
                byte,
                clicks,
            } => UiFact::WidgetHit {
                event: self.unsplice_tree_event(&slot, event, false)?,
                slot,
                byte,
                clicks,
            },
            UiFact::WidgetContext { slot, event, x, y } => UiFact::WidgetContext {
                event: self.unsplice_tree_event(&slot, event, false)?,
                slot,
                x,
                y,
            },
            UiFact::WidgetDragStart {
                slot,
                event,
                byte,
                clicks,
            } => UiFact::WidgetDragStart {
                event: self.unsplice_tree_event(&slot, event, false)?,
                slot,
                byte,
                clicks,
            },
            UiFact::WidgetDrop { slot, event } => UiFact::WidgetDrop {
                event: self.unsplice_tree_event(&slot, event, true)?,
                slot,
            },
            other => other,
        })
    }

    /// Apply one of the tree's drag facts (`WidgetDragStart`,
    /// `WidgetDragOver`, `WidgetDragLeave`, `WidgetDrop`; any other is
    /// handed back). What it leads to — the press delivered as the click it
    /// was, a row's hover — is handed back for the host to apply as it
    /// applies any fact.
    fn widget_drag_fact(&mut self, fact: UiFact) -> Option<UiFact> {
        match fact {
            UiFact::WidgetDragStart {
                slot,
                event,
                byte,
                clicks,
            } => {
                // A drag whose release was lost ends here, told as any other
                // end is — otherwise the plugin goes on drawing it.
                self.end_widget_drag();
                if event.widget_kind == "board" {
                    self.board_drag_start(slot, &event);
                }
                *self.widget_drag_mut() = Some(WidgetDrag {
                    slot,
                    press: event,
                    byte,
                    clicks,
                    strayed: false,
                    target: None,
                    announced: None,
                    on_preview_row: false,
                });
                None
            }
            // A board's card drags are the board's: gaps, not drop rows.
            UiFact::WidgetDragOver { slot, event } if event.widget_kind == "board" => {
                self.board_drag_over(slot, &event);
                None
            }
            UiFact::WidgetDragLeave { slot, event } if event.widget_kind == "board" => {
                self.board_drag_leave(slot, &event);
                None
            }
            UiFact::WidgetDrop { slot, event } if event.widget_kind == "board" => {
                match self.board_drop(slot, &event) {
                    true => self.widget_drag().cloned().map(WidgetDrag::into_click),
                    false => None,
                }
            }
            UiFact::WidgetDragOver { slot, event } => {
                if !self.in_dragged_tree(slot, &event) {
                    return None;
                }
                let over = row_key(&event).map(str::to_string);
                // A move preview's empty row is there because of where the
                // drag already is: over it, the drag is still there.
                let preview_row = over
                    .as_deref()
                    .is_some_and(crate::app::tree_move_preview::is_preview_row);
                if let Some(d) = self.widget_drag_mut().as_mut() {
                    d.on_preview_row = preview_row;
                    if !preview_row {
                        d.strayed |= row_key(&d.press) != over.as_deref();
                        if d.strayed {
                            d.target = over.clone();
                        }
                    }
                }
                // A card's hover band is the panel's memo; a compact row's is
                // its list's, which takes the drag's hover itself.
                Some(UiFact::WidgetHover {
                    slot,
                    widget: event.widget_key.clone(),
                    item: over.unwrap_or_default(),
                    entered: true,
                })
            }
            UiFact::WidgetDragLeave { slot, event } => {
                if !self.in_dragged_tree(slot, &event) {
                    return None;
                }
                let off = row_key(&event).map(str::to_string);
                if let Some(d) = self.widget_drag_mut().as_mut() {
                    if off
                        .as_deref()
                        .is_some_and(crate::app::tree_move_preview::is_preview_row)
                    {
                        d.on_preview_row = false;
                    } else if d.strayed && d.target == off {
                        d.target = None;
                    }
                }
                Some(UiFact::WidgetHover {
                    slot,
                    widget: event.widget_key.clone(),
                    item: off.unwrap_or_default(),
                    entered: false,
                })
            }
            // **Where it landed decides what the drag was.** On another row
            // of the same widget it is a drop, which the plugin hears; back
            // on its own row without having left it, it was a click all
            // along, and the press it deferred is delivered now. Anything
            // else — another widget, its own row after straying — is a drag
            // given up. The drag ends when the tree's does, after this.
            UiFact::WidgetDrop { slot, event } => {
                if !self.in_dragged_tree(slot, &event) {
                    return None;
                }
                let drag = self.widget_drag()?.clone();
                let (from, to) = (row_key(&drag.press), row_key(&event));
                // Dropped on a move preview's empty row: on where the drag
                // was, which is what that row is showing.
                let to = match to.is_some_and(crate::app::tree_move_preview::is_preview_row) {
                    true => drag.announced.as_deref(),
                    false => to,
                };
                if from == to {
                    return (!drag.strayed).then(|| drag.into_click());
                }
                let payload = serde_json::json!({
                    "key": from,
                    "target": to,
                    "index": event.payload.get("index"),
                });
                self.fire_drag_event(&drag, "drop", payload);
                None
            }
            other => Some(other),
        }
    }

    /// Tell the plugin where the held drag is, if that changed since it was
    /// last told: `drag`, `{ key, target }` — the row lifted and the row under
    /// the pointer (`null` off every row). What a drop there would do is the
    /// plugin's to show. Called once a pointer event's facts are all applied,
    /// while the tree still holds a drag.
    fn flush_widget_drag(&mut self) {
        self.flush_board_motion();
        let Some(d) = self.widget_drag_mut().as_mut() else {
            return;
        };
        if !d.strayed || d.on_preview_row || d.target == d.announced {
            return;
        }
        d.announced = d.target.clone();
        let d = d.clone();
        let payload = serde_json::json!({ "key": row_key(&d.press), "target": d.target });
        self.fire_drag_event(&d, "drag", payload);
    }

    /// The tree's drag is over: forget the held row, and tell the plugin the
    /// drag it heard about has ended (`dragend`), dropped or not. Called once
    /// a pointer event's facts are all applied, when the tree holds no drag.
    fn end_widget_drag(&mut self) {
        // A board card let go anywhere but on its board goes back.
        self.board_cancel();
        let Some(d) = self.widget_drag_mut().take() else {
            return;
        };
        if d.strayed {
            let payload = serde_json::json!({ "key": row_key(&d.press) });
            self.fire_drag_event(&d, "dragend", payload);
        }
    }

    /// Tell the tree's plugin something about the drag — `drag`, `drop`,
    /// `dragend` — **as an event, not as a click.** A click is delivered
    /// through `deliver_widget_hit`, which moves the panel's focus onto the
    /// widget and marks the payload `via: "click"`; a drag passing over a row
    /// is neither, and routing it that way pulled the keyboard off the dock's
    /// search field the moment a drag strayed.
    fn fire_drag_event(&mut self, d: &WidgetDrag, event_type: &str, payload: serde_json::Value) {
        if let Some(panel_key) = self.panel_of_slot(&d.slot) {
            self.emit_widget_event(
                &panel_key,
                d.press.owner().to_string(),
                event_type.to_string(),
                payload,
            );
        }
    }

    /// Whether `event` is a row of the tree the held drag was lifted from.
    /// Rows of another tree can take drops too, but not this drag's.
    fn in_dragged_tree(&self, slot: Slot, event: &crate::widgets::WidgetEvent) -> bool {
        self.widget_drag()
            .is_some_and(|d| d.slot == slot && d.press.widget_key == event.widget_key)
    }
}

impl<T: DragHost + ?Sized> WidgetDrags for T {}
