//! Composite buffers laid out for a client that draws them itself
//! (`composite.*`): the web client, which runs the editor's plugins on the
//! editor's plugin API (`createCompositeBuffer`, `compositeNextHunk`, …).
//!
//! A composite is the editor's own model (`CompositeBuffer`, aligned by
//! `LineAlignment::from_hunks`) over its sources, read as the editor's
//! composite reads its source buffers: whenever it is drawn, as they are
//! then. A source is a document of the client's workspace (followed as it
//! is edited, by any client) or a buffer of the client's own, whose text
//! the client sends again when it changes. Its rows are re-aligned only
//! when asked (`updateCompositeAlignment`), as in the editor.
//!
//! Each split of the client's showing it has a view state of its own
//! (`CompositeViewState`), as the editor keeps one per (split, buffer), so
//! two splits scroll and move independently. Every key, click and jump
//! changes them through the editor's code (`app::composite_nav`), and a
//! frame says what to draw: the rows on screen, each pane's line on each
//! laid out by the editor's composite renderer
//! (`view::composite_view::pane_row`: tabs expanded, each character its
//! display width), the cursor and the selection. A client's composites go
//! when it does.

use crate::app::composite_nav::{self, CompositeSize, Handled, COMPOSITE_HEADER_HEIGHT};
use crate::input::composite_router::{CompositeInputRouter, Direction, RoutedEvent, ScrollAction};
use crate::input::keybindings::{Action, KeyContext, KeybindingResolver};
use crate::model::buffer::TextBuffer;
use crate::model::composite_buffer::{CompositeBuffer, RowType};
use crate::model::event::BufferId;
use crate::view::composite_view::{
    pane_row, source_view_lines, CompositeViewState, PaneLayout, PANE_GUTTER_WIDTH,
};
use crate::view::ui::view_pipeline::ViewLine;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

/// The rows a composite is taken to show before it was ever shown: the
/// editor's, for a split with no viewport yet.
const DEFAULT_HEIGHT: u16 = 24 + COMPOSITE_HEADER_HEIGHT;

/// The documents of the client's workspace: `f` of document `doc`'s text,
/// the documents held still meanwhile (an error: no such document).
pub type Docs<'a> = &'a dyn Fn(u64, &mut dyn FnMut(&mut TextBuffer)) -> Result<()>;

/// Where a pane reads its text.
enum Source {
    /// A document of the client's workspace, as it is now.
    Doc(u64),
    /// A buffer of the client's own: the text it last sent.
    Text(Box<TextBuffer>),
}

/// `f` of pane `pane`'s text as it is now (none: the pane has no source, or
/// its document is gone, as the editor draws a source buffer that is gone).
fn with_source<R>(
    sources: &mut [Source],
    docs: Docs,
    pane: usize,
    f: impl FnOnce(&mut TextBuffer) -> R,
) -> Option<R> {
    match sources.get_mut(pane)? {
        Source::Text(b) => Some(f(b)),
        Source::Doc(doc) => {
            let mut f = Some(f);
            let mut out = None;
            docs(*doc, &mut |b| out = f.take().map(|f| f(b))).ok()?;
            out
        }
    }
}

/// Line `line` of pane `pane`, with its line break (`SourceLines`).
fn source_line(sources: &[Source], docs: Docs, pane: usize, line: usize) -> Option<Vec<u8>> {
    match sources.get(pane)? {
        Source::Text(b) => b.get_line(line),
        Source::Doc(doc) => {
            let mut out = None;
            docs(*doc, &mut |b| out = b.get_line(line)).ok()?;
            out
        }
    }
}

/// A text sent for a source, held as the editor holds a buffer's.
fn text_buffer(text: String) -> TextBuffer {
    TextBuffer::from_bytes(
        text.into_bytes(),
        Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
    )
}

/// One split's view of a composite: its state, and the size it was last
/// shown at, header included (width none: never shown).
struct View {
    state: CompositeViewState,
    width: Option<u16>,
    height: u16,
}

impl View {
    fn size(&self) -> CompositeSize {
        CompositeSize {
            viewport_height: self.height.saturating_sub(COMPOSITE_HEADER_HEIGHT) as usize,
            width: self.width,
        }
    }
}

struct Composite {
    client: u64,
    composite: CompositeBuffer,
    sources: Vec<Source>,
    /// The columns between tab stops, as the editor's configuration for
    /// the client's workspace had them when it was made.
    tab_size: usize,
    /// By the client's split.
    views: HashMap<u64, View>,
}

/// Each source's line count now.
fn line_counts(sources: &mut [Source], docs: Docs) -> Vec<usize> {
    (0..sources.len())
        .map(|pane| {
            with_source(sources, docs, pane, |b| b.line_count())
                .flatten()
                .unwrap_or(0)
        })
        .collect()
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
    /// `sources`), its tabs `tab_size` columns: its id. Its alignment is
    /// made from the hunks it was given, over its sources' line counts, as
    /// the editor makes one.
    pub fn create(
        &self,
        client: u64,
        r: msg::CompositeCreate,
        tab_size: usize,
        docs: Docs,
    ) -> Result<u64> {
        if r.sources.len() != r.options.sources.len() {
            return Err(err(
                Code::BadRequest,
                format!(
                    "{} sources in the options and {} sent: each source's text or document is sent",
                    r.options.sources.len(),
                    r.sources.len()
                ),
            ));
        }
        let mut sources = Vec::with_capacity(r.sources.len());
        for s in r.sources {
            sources.push(match s {
                msg::CompositeSource::Doc(doc) => {
                    docs(doc, &mut |_| {})?;
                    Source::Doc(doc)
                }
                msg::CompositeSource::Text(t) => Source::Text(Box::new(text_buffer(t))),
            });
        }
        let line_counts = line_counts(&mut sources, docs);
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let composite =
            composite_nav::composite_from_options(BufferId(id as usize), &r.options, &line_counts);
        self.held.lock().unwrap().insert(
            id,
            Composite {
                client,
                composite,
                sources,
                tab_size,
                views: HashMap::new(),
            },
        );
        Ok(id)
    }

    /// Run `f` on `client`'s composite `id`.
    fn with<R>(&self, client: u64, id: u64, f: impl FnOnce(&mut Composite) -> R) -> Result<R> {
        let mut held = self.held.lock().unwrap();
        let c = held
            .get_mut(&id)
            .filter(|c| c.client == client)
            .ok_or_else(|| err(Code::NotFound, format!("unknown composite {id}")))?;
        Ok(f(c))
    }

    /// Pane `pane`'s source, a buffer of the client's own, reads `text`
    /// now. A pane reading a document follows it itself.
    pub fn set_source(&self, client: u64, r: msg::CompositeSourceText) -> Result<()> {
        self.with(client, r.composite, |c| match c.sources.get_mut(r.pane) {
            Some(s @ Source::Text(_)) => {
                *s = Source::Text(Box::new(text_buffer(r.text)));
                Ok(())
            }
            Some(Source::Doc(doc)) => Err(err(
                Code::BadRequest,
                format!(
                    "pane {} reads document {doc}, which the server follows",
                    r.pane
                ),
            )),
            None => Err(err(Code::NotFound, format!("no pane {}", r.pane))),
        })?
    }

    /// `updateCompositeAlignment`: aligned again by `r.hunks` over the
    /// sources' line counts now, as the editor re-aligns one.
    pub fn align(&self, client: u64, r: msg::CompositeAlign, docs: Docs) -> Result<()> {
        self.with(client, r.composite, |c| {
            let line_counts = line_counts(&mut c.sources, docs);
            c.composite
                .set_alignment(composite_nav::alignment_of(&r.hunks, &line_counts));
        })
    }

    /// Composite `r.composite` as split `r.split` shows it, at `r.width` ×
    /// `r.height` (as that split last showed it when not given), after
    /// `r.act`: its frame. A split showing it for the first time gets a
    /// view of its own, as the editor's first render of it in a split
    /// makes one. A key is resolved with `keys`, the editor's keymap for
    /// the client's workspace.
    pub fn view(
        &self,
        client: u64,
        r: msg::CompositeView,
        keys: impl FnOnce() -> KeybindingResolver,
        docs: Docs,
    ) -> Result<msg::CompositeFrame> {
        self.with(client, r.composite, |c| {
            let Composite {
                composite,
                sources,
                tab_size,
                views,
                ..
            } = c;
            let view = views.entry(r.split).or_insert_with(|| View {
                state: CompositeViewState::new(composite.id, composite.pane_count()),
                width: None,
                height: DEFAULT_HEIGHT,
            });
            if let Some(w) = r.width {
                view.width = Some(w);
            }
            if let Some(h) = r.height {
                view.height = h;
            }
            // The framing it was created with, applied when it is first
            // shown, as the editor's first render applies it.
            if view.width.is_some() {
                if let Some(hunk) = composite.initial_focus_hunk.take() {
                    let height = view.size().viewport_height;
                    composite_nav::focus_hunk(composite, &mut view.state, hunk, height);
                }
            }
            let outcome = match r.act {
                None => Outcome::default(),
                Some(act) => {
                    let lines = |pane: usize, line: usize| source_line(sources, docs, pane, line);
                    act_on(composite, view, act, keys, &lines)?
                }
            };
            Ok(frame(composite, sources, view, outcome, *tab_size, docs))
        })?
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

/// Do `act` to a split's view `view` of `composite`.
fn act_on(
    composite: &mut CompositeBuffer,
    view: &mut View,
    act: msg::CompositeAct,
    keys: impl FnOnce() -> KeybindingResolver,
    lines: composite_nav::SourceLines,
) -> Result<Outcome> {
    let size = view.size();
    let view = &mut view.state;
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
                        a => match do_action(composite, view, &a, lines, size) {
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
            match do_action(composite, view, &a, lines, size) {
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
                // The host's sources carry no per-document settings: each
                // line takes its direction from its own letters.
                composite_nav::click(composite, view, x, content_row, width, lines, &[]);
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
        a => match composite_nav::apply_action(composite, view, a, lines, &[], size, false)? {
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

/// A source line on screen, laid out: its view line, and where the line
/// starts in its source and its text (to say which UTF-16 index of it a
/// cell shows).
struct Laid {
    view_line: ViewLine,
    start: usize,
    text: Vec<u8>,
}

/// Pane `pane`'s lines `lines` (those on screen), laid out as the editor's
/// renderer lays out a pane's source (`build_pane_render_data`).
fn lay_out(
    sources: &mut [Source],
    docs: Docs,
    pane: usize,
    lines: &[usize],
    tab_size: usize,
) -> HashMap<usize, Laid> {
    let (Some(&first), Some(&last)) = (lines.iter().min(), lines.iter().max()) else {
        return HashMap::new();
    };
    with_source(sources, docs, pane, |b| {
        let (view_lines, index) = source_view_lines(b, first, last, tab_size);
        lines
            .iter()
            .filter_map(|&line| {
                let view_line = view_lines.get(*index.get(&line)?)?.clone();
                Some((
                    line,
                    Laid {
                        view_line,
                        start: b.line_start_offset(line)?,
                        text: b.get_line(line)?,
                    },
                ))
            })
            .collect()
    })
    .unwrap_or_default()
}

/// The cells of a pane's line as the editor's renderer draws them
/// (`pane_row`), with each source character's UTF-16 index in the line, as
/// a terminal draws them: a zero-width character joins the cell before it,
/// and a control character (the line break) is not drawn.
fn line_cells(
    laid: &Laid,
    left_column: usize,
    max_width: usize,
    show_cursor: bool,
    cursor_column: usize,
    inline: &[std::ops::Range<usize>],
    selection: Option<(usize, usize)>,
) -> msg::CompositeLine {
    let row = pane_row(
        &laid.view_line,
        left_column,
        max_width,
        show_cursor,
        cursor_column,
        inline,
        selection,
    );
    // UTF-16 indices are counted along the line as the cells' source bytes
    // rise.
    let (mut byte, mut unit) = (0usize, 0usize);
    let mut at = |source: usize| -> Option<usize> {
        let b = source.checked_sub(laid.start)?.min(laid.text.len());
        if b < byte {
            (byte, unit) = (0, 0);
        }
        unit += String::from_utf8_lossy(&laid.text[byte..b])
            .encode_utf16()
            .count();
        byte = b;
        Some(unit)
    };
    let mut cells: Vec<msg::CompositeCell> = Vec::with_capacity(row.cells.len());
    for c in &row.cells {
        // A control character (the line break) draws nothing in a
        // terminal's cell.
        if c.ch.is_control() {
            continue;
        }
        if c.width == 0 {
            if let Some(last) = cells.last_mut() {
                last.text.push(c.ch);
                continue;
            }
        }
        cells.push(msg::CompositeCell {
            text: c.ch.to_string(),
            width: c.width,
            at: c.source_byte.and_then(&mut at),
            changed: c.changed,
            selected: c.selected,
            cursor: c.cursor,
        });
    }
    msg::CompositeLine {
        cells,
        pad: max_width.saturating_sub(row.rendered),
        pad_cursor: row.padding_cursor,
    }
}

/// A split's view `view` of `composite`: the rows on screen, laid out, and
/// where its cursor is.
fn frame(
    composite: &CompositeBuffer,
    sources: &mut [Source],
    view: &View,
    out: Outcome,
    tab_size: usize,
    docs: Docs,
) -> msg::CompositeFrame {
    let vs = &view.state;
    let layout = PaneLayout::new(composite, view.width.unwrap_or(0));
    let pane_count = composite.pane_count();
    let on_screen: Vec<(usize, &crate::model::composite_buffer::AlignedRow)> = composite
        .alignment
        .rows
        .iter()
        .enumerate()
        .skip(vs.scroll_row)
        .take(view.size().viewport_height)
        .collect();
    let laid: Vec<HashMap<usize, Laid>> = (0..pane_count)
        .map(|p| {
            let lines: Vec<usize> = on_screen
                .iter()
                .filter_map(|(_, row)| row.get_pane_line(p).map(|l| l.line))
                .collect();
            lay_out(sources, docs, p, &lines, tab_size)
        })
        .collect();
    let sources = &*sources;
    let lines = |pane: usize, line: usize| source_line(sources, docs, pane, line);
    let visible = on_screen
        .iter()
        .map(|&(i, row)| {
            let inline = composite_nav::row_inline_diffs(row, pane_count, &lines);
            let selection = vs.selection_column_range(i);
            let cursor_row = i == vs.cursor_row;
            msg::CompositeRow {
                kind: kind_name(row.row_type).to_string(),
                lines: (0..pane_count)
                    .map(|p| row.get_pane_line(p).map(|l| l.line))
                    .collect(),
                cells: (0..pane_count)
                    .map(|p| {
                        let l = laid.get(p)?.get(&row.get_pane_line(p)?.line)?;
                        let focused = p == vs.focused_pane;
                        Some(line_cells(
                            l,
                            vs.pane_viewports.get(p).map_or(0, |v| v.left_column),
                            layout.text_width(p),
                            cursor_row && focused,
                            vs.cursor_column,
                            inline.get(p).map_or(&[], |r| r.as_slice()),
                            selection.filter(|_| focused),
                        ))
                    })
                    .collect(),
                selection: selection.map(|(s, e)| (s, (e != usize::MAX).then_some(e))),
            }
        })
        .collect();
    let (_, _, cursor_lines) = composite_nav::cursor_info(composite, vs);
    msg::CompositeFrame {
        rows: composite.row_count(),
        scroll_row: vs.scroll_row,
        cursor_row: vs.cursor_row,
        cursor_column: vs.cursor_column,
        focused_pane: vs.focused_pane,
        panes: composite
            .sources
            .iter()
            .enumerate()
            .map(|(i, s)| msg::CompositePane {
                label: s.label.clone(),
                width: layout.widths.get(i).copied().unwrap_or(0),
                left_column: vs.pane_viewports.get(i).map_or(0, |v| v.left_column),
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

    /// The client's split the tests show a composite in.
    const SPLIT: u64 = 1;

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

    fn hunks() -> serde_json::Value {
        json!([
            {"oldStart": 1, "oldCount": 1, "newStart": 1, "newCount": 1, "ops": "-+"},
            {"oldStart": 4, "oldCount": 0, "newStart": 4, "newCount": 1, "ops": "+"},
        ])
    }

    /// No documents: every source is a text.
    fn no_docs(doc: u64, _f: &mut dyn FnMut(&mut TextBuffer)) -> Result<()> {
        Err(err(Code::NotFound, format!("no document {doc}")))
    }

    fn texts(old: &str, new: &str) -> Vec<msg::CompositeSource> {
        vec![
            msg::CompositeSource::Text(old.into()),
            msg::CompositeSource::Text(new.into()),
        ]
    }

    fn made(c: &Composites) -> u64 {
        c.create(
            7,
            msg::CompositeCreate {
                options: options(hunks()),
                sources: texts(OLD, NEW),
            },
            4,
            &no_docs,
        )
        .unwrap()
    }

    fn keys() -> KeybindingResolver {
        KeybindingResolver::new(&crate::config::Config::default())
    }

    fn view_in(
        c: &Composites,
        id: u64,
        split: u64,
        act: Option<msg::CompositeAct>,
        docs: Docs,
    ) -> msg::CompositeFrame {
        c.view(
            7,
            msg::CompositeView {
                composite: id,
                split,
                width: Some(81),
                height: Some(11),
                act,
            },
            keys,
            docs,
        )
        .unwrap()
    }

    fn view(c: &Composites, id: u64, act: Option<msg::CompositeAct>) -> msg::CompositeFrame {
        view_in(c, id, SPLIT, act, &no_docs)
    }

    /// A pane's text on a row, as its cells draw it.
    fn text(row: &msg::CompositeRow, pane: usize) -> Option<String> {
        let line = row.cells[pane].as_ref()?;
        Some(line.cells.iter().map(|c| c.text.as_str()).collect())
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
        assert_eq!(text(&f.visible[2], 0).as_deref(), Some("b"));
        assert_eq!(text(&f.visible[2], 1), None);
        assert_eq!(text(&f.visible[3], 1).as_deref(), Some("B"));
        assert_eq!(f.panes[0].label, "OLD");
        assert_eq!(f.panes[0].width + f.separator_width + f.panes[1].width, 81);
    }

    /// A line is laid out as the editor's composite renderer lays it out:
    /// a tab to the next stop, a wide character two columns, a combining
    /// mark with the character it marks; each cell names the UTF-16 index
    /// it shows, and the pane is padded to its edge.
    #[test]
    fn a_line_is_laid_out_by_the_editors_renderer() {
        let c = Composites::default();
        let id = c
            .create(
                7,
                msg::CompositeCreate {
                    options: options(json!([])),
                    sources: texts("a\tb中e\u{301}x\n", "a\tb中e\u{301}x\n"),
                },
                4,
                &no_docs,
            )
            .unwrap();
        let f = view(&c, id, None);
        let line = f.visible[0].cells[0].as_ref().unwrap();
        let cells: Vec<(&str, usize, Option<usize>)> = line
            .cells
            .iter()
            .map(|c| (c.text.as_str(), c.width, c.at))
            .collect();
        assert_eq!(
            cells,
            [
                ("a", 1, Some(0)),
                (" ", 1, Some(1)),
                (" ", 1, Some(1)),
                (" ", 1, Some(1)),
                ("b", 1, Some(2)),
                ("中", 2, Some(3)),
                ("e\u{301}", 1, Some(4)),
                ("x", 1, Some(6)),
            ]
        );
        let width = usize::from(f.panes[0].width - f.gutter_width);
        assert_eq!(line.pad, width - 9);
        // The cursor is on the first cell of the focused pane only.
        assert!(line.cells[0].cursor);
        assert!(!f.visible[0].cells[1].as_ref().unwrap().cells[0].cursor);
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

    /// Each split showing a composite has a view of its own, as the editor
    /// keeps one per (split, buffer): one scrolls and moves, the other
    /// stays where it was.
    #[test]
    fn two_splits_scroll_and_move_independently() {
        let c = Composites::default();
        let id = made(&c);
        let first = view_in(&c, id, 1, None, &no_docs);
        assert_eq!(first.scroll_row, 0);
        let scrolled = view_in(
            &c,
            id,
            2,
            Some(msg::CompositeAct::Scroll { delta: 3 }),
            &no_docs,
        );
        assert_eq!(scrolled.scroll_row, 3);
        let moved = view_in(
            &c,
            id,
            2,
            Some(msg::CompositeAct::Action {
                action: "composite_next_hunk".into(),
            }),
            &no_docs,
        );
        assert_ne!(moved.cursor_row, 0);
        let again = view_in(&c, id, 1, None, &no_docs);
        assert_eq!((again.scroll_row, again.cursor_row), (0, 0));
        assert_eq!(
            view_in(&c, id, 2, None, &no_docs).scroll_row,
            moved.scroll_row
        );
    }

    /// A pane reading a document shows it as it is when the frame is made,
    /// edits and all, as the editor's composite shows its source buffer;
    /// its rows are aligned again when asked (`updateCompositeAlignment`),
    /// over the lines the sources have then.
    #[test]
    fn an_edit_to_a_source_shows_and_the_composite_is_aligned_again() {
        let doc = Mutex::new(text_buffer(NEW.into()));
        let docs = |id: u64, f: &mut dyn FnMut(&mut TextBuffer)| -> Result<()> {
            if id != 5 {
                return Err(err(Code::NotFound, format!("no document {id}")));
            }
            f(&mut doc.lock().unwrap());
            Ok(())
        };
        let c = Composites::default();
        let id = c
            .create(
                7,
                msg::CompositeCreate {
                    options: options(hunks()),
                    sources: vec![
                        msg::CompositeSource::Text(OLD.into()),
                        msg::CompositeSource::Doc(5),
                    ],
                },
                4,
                &docs,
            )
            .unwrap();
        let f = view_in(&c, id, SPLIT, None, &docs);
        assert_eq!(text(&f.visible[3], 1).as_deref(), Some("B"));
        // Another client's edit to the document: line 2 is "Bee".
        doc.lock().unwrap().insert(3, "ee");
        let f = view_in(&c, id, SPLIT, None, &docs);
        assert_eq!(text(&f.visible[3], 1).as_deref(), Some("Bee"));
        // A line added at the end: the rows are as they were until the
        // plugin aligns them again over the new line count.
        doc.lock().unwrap().insert(NEW.len() + 2, "f\n");
        let rows = f.rows;
        assert_eq!(view_in(&c, id, SPLIT, None, &docs).rows, rows);
        let more: Vec<fresh_core::api::CompositeHunk> = serde_json::from_value(json!([
            {"oldStart": 1, "oldCount": 1, "newStart": 1, "newCount": 1, "ops": "-+"},
            {"oldStart": 4, "oldCount": 0, "newStart": 4, "newCount": 2, "ops": "++"},
        ]))
        .unwrap();
        c.align(
            7,
            msg::CompositeAlign {
                composite: id,
                hunks: more,
            },
            &docs,
        )
        .unwrap();
        let f = view_in(&c, id, SPLIT, None, &docs);
        assert_eq!(f.rows, rows + 1);
        let added: Vec<Option<String>> = f
            .visible
            .iter()
            .filter(|r| r.kind == "addition")
            .map(|r| text(r, 1))
            .collect();
        assert_eq!(
            added,
            [Some("Bee".into()), Some("e".into()), Some("f".into())]
        );
        // A pane of the client's own text reads the text sent for it.
        c.set_source(
            7,
            msg::CompositeSourceText {
                composite: id,
                pane: 0,
                text: "a\nbb\nc\nd\n".into(),
            },
        )
        .unwrap();
        let f = view_in(&c, id, SPLIT, None, &docs);
        assert_eq!(text(&f.visible[2], 0).as_deref(), Some("bb"));
        // A document's pane is followed by the server, not sent.
        let refused = c.set_source(
            7,
            msg::CompositeSourceText {
                composite: id,
                pane: 1,
                text: String::new(),
            },
        );
        assert!(refused.is_err());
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
                split: SPLIT,
                width: None,
                height: None,
                act: Some(msg::CompositeAct::Action {
                    action: "save".into(),
                }),
            },
            keys,
            &no_docs,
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
                split: SPLIT,
                width: None,
                height: None,
                act: None,
            },
            keys,
            &no_docs,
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
        let mut opts = options(hunks());
        opts.initial_focus_hunk = Some(1);
        let id = c
            .create(
                7,
                msg::CompositeCreate {
                    options: opts,
                    sources: texts(OLD, NEW),
                },
                4,
                &no_docs,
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
