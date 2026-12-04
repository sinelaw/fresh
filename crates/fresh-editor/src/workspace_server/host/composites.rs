//! Composite buffers laid out for a client that draws them itself
//! (`composite.*`): the web client, which runs the editor's plugins on the
//! editor's plugin API (`createCompositeBuffer`, `compositeNextHunk`, …).
//!
//! A composite is the editor's own model (`CompositeBuffer`, aligned by
//! `LineAlignment::from_hunks`) over its sources' text, held here as the
//! editor holds a buffer's (`TextBuffer`), with one view state
//! (`CompositeViewState`). Every key, click and jump changes them through
//! the editor's code (`app::composite_nav`), and a frame says what to draw:
//! the rows on screen, each pane's line on each, the cursor and the
//! selection. The client draws those lines from its own source buffers.
//! A client's composites go when it does.

use crate::app::composite_nav::{self, CompositeSize, Handled, COMPOSITE_HEADER_HEIGHT};
use crate::input::composite_router::{CompositeInputRouter, Direction, RoutedEvent, ScrollAction};
use crate::input::keybindings::{Action, KeyContext, KeybindingResolver};
use crate::model::buffer::TextBuffer;
use crate::model::composite_buffer::{CompositeBuffer, RowType};
use crate::model::event::BufferId;
use crate::view::composite_view::{CompositeViewState, PaneLayout, PANE_GUTTER_WIDTH};
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

/// The rows a composite is taken to show before it was ever shown: the
/// editor's, for a split with no viewport yet.
const DEFAULT_HEIGHT: u16 = 24 + COMPOSITE_HEADER_HEIGHT;

struct Composite {
    client: u64,
    composite: CompositeBuffer,
    /// Each pane's source text, as the editor holds a buffer's.
    sources: Vec<TextBuffer>,
    view: CompositeViewState,
    /// The size it was last shown at, header included (none: never shown).
    width: Option<u16>,
    height: u16,
}

impl Composite {
    fn size(&self) -> CompositeSize {
        CompositeSize {
            viewport_height: self.height.saturating_sub(COMPOSITE_HEADER_HEIGHT) as usize,
            width: self.width,
        }
    }
}

#[derive(Default)]
pub struct Composites {
    next: AtomicU64,
    held: Mutex<HashMap<u64, Composite>>,
}

/// A row kind as a frame names it.
fn kind_name(t: RowType) -> &'static str {
    match t {
        RowType::Context => "context",
        RowType::Deletion => "deletion",
        RowType::Addition => "addition",
        RowType::Modification => "modification",
        RowType::HunkHeader => "hunk_header",
    }
}

/// Key `key` (as `keymap.get` names keys) as the editor reads a key press.
fn key_event(key: &str) -> Result<crossterm::event::KeyEvent> {
    let Some(seq) = crate::input::keybindings::parse_key_seq(key) else {
        return Err(err(Code::BadRequest, format!("not a key: {key:?}")));
    };
    let Some(k) = seq.single() else {
        return Err(err(
            Code::Unsupported,
            format!("{key:?} is a chord: send its keys one at a time, as they are typed"),
        ));
    };
    Ok(crossterm::event::KeyEvent::new(k.code(), k.mods()))
}

/// What an act did, for the frame.
#[derive(Default)]
struct Outcome {
    consumed: bool,
    action: Option<msg::KeyBinding>,
    copied: Option<String>,
    no_hunk: bool,
}

impl Composites {
    /// A composite for `client` (`createCompositeBuffer`'s options, over
    /// sources of text `texts`): its id. Its alignment is made from the
    /// hunks it was given, over its sources' line counts, as the editor
    /// makes one.
    pub fn create(&self, client: u64, r: msg::CompositeCreate) -> Result<u64> {
        if r.texts.len() != r.options.sources.len() {
            return Err(err(
                Code::BadRequest,
                format!(
                    "{} sources and {} texts: each source's text is sent",
                    r.options.sources.len(),
                    r.texts.len()
                ),
            ));
        }
        let sources: Vec<TextBuffer> = r
            .texts
            .into_iter()
            .map(|t| {
                TextBuffer::from_bytes(
                    t.into_bytes(),
                    Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
                )
            })
            .collect();
        let line_counts: Vec<usize> = sources
            .iter()
            .map(|b| b.line_count().unwrap_or(0))
            .collect();
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let composite =
            composite_nav::composite_from_options(BufferId(id as usize), &r.options, &line_counts);
        let view = CompositeViewState::new(composite.id, composite.pane_count());
        self.held.lock().unwrap().insert(
            id,
            Composite {
                client,
                composite,
                sources,
                view,
                width: None,
                height: DEFAULT_HEIGHT,
            },
        );
        Ok(id)
    }

    /// Composite `r.composite` shown at `r.width` × `r.height` (as last
    /// shown when not given), after `r.act`: its frame. A key is resolved
    /// with `keys`, the editor's keymap for the client's workspace.
    pub fn view(
        &self,
        client: u64,
        r: msg::CompositeView,
        keys: impl FnOnce() -> KeybindingResolver,
    ) -> Result<msg::CompositeFrame> {
        let mut held = self.held.lock().unwrap();
        let c = held
            .get_mut(&r.composite)
            .filter(|c| c.client == client)
            .ok_or_else(|| err(Code::NotFound, format!("unknown composite {}", r.composite)))?;
        if let Some(w) = r.width {
            c.width = Some(w);
        }
        if let Some(h) = r.height {
            c.height = h;
        }
        // The framing it was created with, applied when it is first shown,
        // as the editor's first render applies it.
        if c.width.is_some() {
            if let Some(hunk) = c.composite.initial_focus_hunk.take() {
                let height = c.size().viewport_height;
                composite_nav::focus_hunk(&c.composite, &mut c.view, hunk, height);
            }
        }
        let outcome = match r.act {
            None => Outcome::default(),
            Some(act) => act_on(c, act, keys)?,
        };
        Ok(frame(c, outcome))
    }

    pub fn close(&self, client: u64, id: u64) {
        let mut held = self.held.lock().unwrap();
        if held.get(&id).is_some_and(|c| c.client == client) {
            held.remove(&id);
        }
    }

    /// A client's event stream ended: its composites go.
    pub fn drop_client(&self, client: u64) {
        self.held.lock().unwrap().retain(|_, c| c.client != client);
    }
}

/// Do `act` to composite `c`.
fn act_on(
    c: &mut Composite,
    act: msg::CompositeAct,
    keys: impl FnOnce() -> KeybindingResolver,
) -> Result<Outcome> {
    let size = c.size();
    let Composite {
        composite,
        sources,
        view,
        ..
    } = c;
    let lines = |pane: usize, line: usize| -> Option<Vec<u8>> { sources.get(pane)?.get_line(line) };
    let mut out = Outcome {
        consumed: true,
        ..Outcome::default()
    };
    match act {
        msg::CompositeAct::Key { key } => {
            let event = key_event(&key)?;
            // The composite's own keys first (scroll, pane switch), as the
            // editor routes them before its keymap.
            match CompositeInputRouter::route_key_event(composite, view, &event) {
                RoutedEvent::CompositeScroll(s) => {
                    let delta = match s {
                        ScrollAction::Up(n) => -(n as isize),
                        ScrollAction::Down(n) => n as isize,
                    };
                    composite_nav::scroll(composite, view, delta);
                }
                RoutedEvent::SwitchPane(d) => {
                    composite_nav::switch_pane(composite, view, matches!(d, Direction::Next))
                }
                RoutedEvent::Unhandled => {
                    let action = keys().resolve(&event, KeyContext::CompositeBuffer);
                    match action {
                        Action::None => out.consumed = false,
                        a => match do_action(composite, view, &a, &lines, size) {
                            Some(done) => out.merge(done),
                            None => {
                                let spec = a.to_action_spec();
                                out.action = Some(msg::KeyBinding {
                                    keys: key,
                                    action: spec.action,
                                    args: spec.args.into_iter().collect(),
                                });
                            }
                        },
                    }
                }
            }
        }
        msg::CompositeAct::Action { action } => {
            let Some(a) = Action::from_str(&action, &HashMap::new()) else {
                return Err(err(Code::BadRequest, format!("no action {action:?}")));
            };
            match do_action(composite, view, &a, &lines, size) {
                Some(done) => out.merge(done),
                None => {
                    return Err(err(
                        Code::Unsupported,
                        format!("a composite buffer does not do {action:?}"),
                    ))
                }
            }
        }
        msg::CompositeAct::Click { x, row } => {
            // A press on the header row moves nothing.
            if row >= COMPOSITE_HEADER_HEIGHT {
                let width = size.width.unwrap_or(0);
                let content_row = (row - COMPOSITE_HEADER_HEIGHT) as usize;
                composite_nav::click(composite, view, x, content_row, width, &lines);
            }
        }
        msg::CompositeAct::Scroll { delta } => {
            composite_nav::scroll(composite, view, delta as isize);
        }
        msg::CompositeAct::Line { pane, line } => {
            out.consumed = composite_nav::cursor_to_source_line(
                composite,
                view,
                pane,
                line,
                size.viewport_height,
            );
        }
    }
    Ok(out)
}

/// What an action did to a composite: a hunk jump, or what
/// `composite_nav::apply_action` does. `None`: not a composite's action.
fn do_action(
    composite: &mut CompositeBuffer,
    view: &mut CompositeViewState,
    action: &Action,
    lines: composite_nav::SourceLines,
    size: CompositeSize,
) -> Option<Outcome> {
    let mut out = Outcome {
        consumed: true,
        ..Outcome::default()
    };
    match action {
        Action::CompositeNextHunk | Action::CompositePrevHunk => {
            let forward = matches!(action, Action::CompositeNextHunk);
            out.no_hunk = !composite_nav::jump_hunk(composite, view, forward, size.viewport_height);
        }
        a => match composite_nav::apply_action(composite, view, a, lines, size)? {
            Handled::Moved => {}
            Handled::Copied(text) => out.copied = text,
        },
    }
    Some(out)
}

impl Outcome {
    fn merge(&mut self, o: Outcome) {
        self.consumed = o.consumed;
        self.copied = o.copied;
        self.no_hunk = o.no_hunk;
    }
}

/// Composite `c`'s frame: the rows on screen and where its cursor is.
fn frame(c: &Composite, out: Outcome) -> msg::CompositeFrame {
    let composite = &c.composite;
    let view = &c.view;
    let layout = PaneLayout::new(composite, c.width.unwrap_or(0));
    let lines =
        |pane: usize, line: usize| -> Option<Vec<u8>> { c.sources.get(pane)?.get_line(line) };
    let pane_count = composite.pane_count();
    let visible = composite
        .alignment
        .rows
        .iter()
        .enumerate()
        .skip(view.scroll_row)
        .take(c.size().viewport_height)
        .map(|(i, row)| msg::CompositeRow {
            kind: kind_name(row.row_type).to_string(),
            lines: (0..pane_count)
                .map(|p| row.get_pane_line(p).map(|l| l.line))
                .collect(),
            texts: (0..pane_count)
                .map(|p| {
                    let l = row.get_pane_line(p)?;
                    let bytes = lines(p, l.line)?;
                    let text = String::from_utf8_lossy(&bytes);
                    Some(text.trim_end_matches(['\n', '\r']).to_string())
                })
                .collect(),
            inline: composite_nav::row_inline_diffs(row, pane_count, &lines)
                .into_iter()
                .map(|ranges| ranges.into_iter().map(|r| (r.start, r.end)).collect())
                .collect(),
            selection: view
                .selection_column_range(i)
                .map(|(s, e)| (s, (e != usize::MAX).then_some(e))),
        })
        .collect();
    let (_, _, cursor_lines) = composite_nav::cursor_info(composite, view);
    msg::CompositeFrame {
        rows: composite.row_count(),
        scroll_row: view.scroll_row,
        cursor_row: view.cursor_row,
        cursor_column: view.cursor_column,
        focused_pane: view.focused_pane,
        panes: composite
            .sources
            .iter()
            .enumerate()
            .map(|(i, s)| msg::CompositePane {
                label: s.label.clone(),
                width: layout.widths.get(i).copied().unwrap_or(0),
                left_column: view.pane_viewports.get(i).map_or(0, |v| v.left_column),
            })
            .collect(),
        separator_width: layout.separator_width,
        gutter_width: PANE_GUTTER_WIDTH,
        visible,
        cursor_lines,
        consumed: out.consumed,
        action: out.action,
        copied: out.copied,
        no_hunk: out.no_hunk,
    }
}

/// The gutter of a unified-diff stream (`diff.gutter`): each line's old
/// and new numbers, drawn as the editor draws a buffer's diff gutter
/// (`setBufferDiffGutter`).
pub fn diff_gutter(text: &str) -> msg::DiffGutterRows {
    let g = crate::view::diff_gutter::DiffGutter::build(text);
    msg::DiffGutterRows {
        numbers: (0..text.split('\n').count()).map(|l| g.render(l)).collect(),
        width: g.width(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    const OLD: &str = "a\nb\nc\nd\n";
    const NEW: &str = "a\nB\nc\nd\ne\n";

    fn options(hunks: serde_json::Value) -> fresh_core::api::CreateCompositeBufferOptions {
        serde_json::from_value(json!({
            "name": "*Review: f*",
            "mode": "review-diff",
            "layout": {"type": "side-by-side", "ratios": [0.5, 0.5], "showSeparator": true},
            "sources": [
                {"bufferId": 1, "label": "OLD", "editable": false},
                {"bufferId": 2, "label": "NEW", "editable": false},
            ],
            "hunks": hunks,
        }))
        .unwrap()
    }

    fn made(c: &Composites) -> u64 {
        let hunks = json!([
            {"oldStart": 1, "oldCount": 1, "newStart": 1, "newCount": 1, "ops": "-+"},
            {"oldStart": 4, "oldCount": 0, "newStart": 4, "newCount": 1, "ops": "+"},
        ]);
        c.create(
            7,
            msg::CompositeCreate {
                options: options(hunks),
                texts: vec![OLD.into(), NEW.into()],
            },
        )
        .unwrap()
    }

    fn keys() -> KeybindingResolver {
        KeybindingResolver::new(&crate::config::Config::default())
    }

    fn view(c: &Composites, id: u64, act: Option<msg::CompositeAct>) -> msg::CompositeFrame {
        c.view(
            7,
            msg::CompositeView {
                composite: id,
                width: Some(81),
                height: Some(11),
                act,
            },
            keys,
        )
        .unwrap()
    }

    /// The rows are the editor's alignment of the hunks: a hunk header
    /// before each hunk, a deletion and an addition for a changed line, an
    /// addition with nothing opposite for a line added.
    #[test]
    fn a_frame_shows_the_editors_alignment_of_the_hunks() {
        let c = Composites::default();
        let id = made(&c);
        let f = view(&c, id, None);
        let kinds: Vec<&str> = f.visible.iter().map(|r| r.kind.as_str()).collect();
        assert_eq!(
            kinds[..8],
            [
                "context",
                "hunk_header",
                "deletion",
                "addition",
                "context",
                "context",
                "hunk_header",
                "addition",
            ]
        );
        assert_eq!(f.visible[2].lines, [Some(1), None]);
        assert_eq!(f.visible[3].lines, [None, Some(1)]);
        assert_eq!(f.visible[7].lines, [None, Some(4)]);
        assert_eq!(f.visible[2].texts, [Some("b".to_string()), None]);
        assert_eq!(f.visible[3].texts, [None, Some("B".to_string())]);
        assert_eq!(f.panes[0].label, "OLD");
        assert_eq!(f.panes[0].width + f.separator_width + f.panes[1].width, 81);
    }

    /// Hunk jumps, keys and a line placed move the one cursor as the
    /// editor moves it, and the frame says what the cursor's row shows.
    #[test]
    fn the_cursor_moves_by_the_editors_rules() {
        let c = Composites::default();
        let id = made(&c);
        let next = || {
            Some(msg::CompositeAct::Action {
                action: "composite_next_hunk".into(),
            })
        };
        assert_eq!(view(&c, id, next()).cursor_row, 1);
        assert_eq!(view(&c, id, next()).cursor_row, 6);
        assert!(view(&c, id, next()).no_hunk);
        let down = view(&c, id, Some(msg::CompositeAct::Key { key: "Down".into() }));
        assert!(down.consumed);
        assert_eq!(down.cursor_row, 7);
        assert_eq!(down.cursor_lines, [None, Some(4)]);
        let placed = view(&c, id, Some(msg::CompositeAct::Line { pane: 0, line: 2 }));
        assert!(placed.consumed);
        assert_eq!(placed.cursor_row, 4);
        let tab = view(&c, id, Some(msg::CompositeAct::Key { key: "Tab".into() }));
        assert_eq!(tab.focused_pane, 1);
    }

    /// A selection copies the focused pane's lines; a padding row adds
    /// nothing.
    #[test]
    fn copy_takes_the_focused_panes_selected_lines() {
        let c = Composites::default();
        let id = made(&c);
        for _ in 0..3 {
            view(
                &c,
                id,
                Some(msg::CompositeAct::Action {
                    action: "select_down".into(),
                }),
            );
        }
        let f = view(
            &c,
            id,
            Some(msg::CompositeAct::Action {
                action: "copy".into(),
            }),
        );
        assert_eq!(f.copied.as_deref(), Some("a\nb"));
        let refused = c.view(
            7,
            msg::CompositeView {
                composite: id,
                width: None,
                height: None,
                act: Some(msg::CompositeAct::Action {
                    action: "save".into(),
                }),
            },
            keys,
        );
        assert!(refused.is_err(), "a composite does not save");
    }

    /// A composite is its client's, and goes with it.
    #[test]
    fn a_composite_is_its_clients() {
        let c = Composites::default();
        let id = made(&c);
        let other = c.view(
            8,
            msg::CompositeView {
                composite: id,
                width: None,
                height: None,
                act: None,
            },
            keys,
        );
        assert!(other.is_err());
        c.drop_client(7);
        assert!(c.held.lock().unwrap().is_empty());
    }

    /// `initialFocusHunk` frames that hunk when the composite is first
    /// shown, as the editor's first render does.
    #[test]
    fn the_initial_focus_hunk_is_framed_when_first_shown() {
        let c = Composites::default();
        let mut opts = options(json!([
            {"oldStart": 1, "oldCount": 1, "newStart": 1, "newCount": 1, "ops": "-+"},
            {"oldStart": 4, "oldCount": 0, "newStart": 4, "newCount": 1, "ops": "+"},
        ]));
        opts.initial_focus_hunk = Some(1);
        let id = c
            .create(
                7,
                msg::CompositeCreate {
                    options: opts,
                    texts: vec![OLD.into(), NEW.into()],
                },
            )
            .unwrap();
        assert_eq!(view(&c, id, None).cursor_row, 6);
    }

    #[test]
    fn a_diff_streams_gutter_is_numbered_from_its_hunk_headers() {
        let g = diff_gutter("diff --git a/f b/f\n@@ -3,2 +3,2 @@\n a\n-b\n+B\n");
        assert_eq!(g.width, 3);
        assert_eq!(g.numbers, vec!["   ", "   ", "3 3", "4  ", "  4", "   "]);
    }
}
