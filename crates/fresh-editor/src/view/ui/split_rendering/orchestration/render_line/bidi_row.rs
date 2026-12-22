//! Bidirectional reordering of one rendered row.
//!
//! The cell pass works in logical order: styles, overlays, selection and the
//! cursor are all resolved per character with forward sweeps over byte
//! offsets. This step runs after it, on what it emitted — the row's content
//! spans and the per-screen-cell source-byte map — and puts the cells into
//! visual order (UAX #9, through `fresh_core::bidi`). Because the map is
//! reordered together with the glyphs, everything that reads the map
//! afterwards — the hardware caret, mouse hit-testing, wrap-aware Up/Down —
//! follows the visual layout without knowing about bidi.
//!
//! Right-to-left paragraphs are right-aligned in the content area. The
//! padding cell next to the text's visual end carries the paragraph's
//! end-of-line byte, so a click in the empty space lands at the line end and
//! the end-of-line caret sits just left of the text.

use fresh_core::bidi;
use ratatui::style::Style;
use ratatui::text::Span;
use unicode_segmentation::UnicodeSegmentation;

use crate::primitives::display_width::str_width;

/// What reordering did to a row, for the caret fix-up after the row is done.
pub(crate) struct BidiRow {
    /// Screen x (within the render area) of the cell where the caret goes
    /// when it stands at the paragraph's logical end.
    pub eol_x: u16,
    /// Columns of padding put before the text (right alignment).
    pub pad: usize,
}

struct Unit {
    text: String,
    style: Style,
    map: Vec<Option<usize>>,
}

/// Reorder the row content that starts at `span_start` / `map_start` (i.e.
/// after the gutter). `para_rtl` is the paragraph's base direction;
/// `align_cols` is the width to right-align an RTL row into (None: do not
/// align); `eol_byte` is the byte a caret at the row's logical end sits on.
/// Returns `None` when the row is left exactly as it was.
#[allow(clippy::too_many_arguments)]
pub(crate) fn reorder_row(
    line_spans: &mut Vec<Span<'static>>,
    line_view_map: &mut Vec<Option<usize>>,
    span_start: usize,
    map_start: usize,
    para_rtl: bool,
    align_cols: Option<usize>,
    eol_byte: Option<usize>,
    pad_style: Style,
) -> Option<BidiRow> {
    if span_start > line_spans.len() || map_start > line_view_map.len() {
        return None;
    }
    // Cheap test before touching anything: nothing to do for an LTR
    // paragraph whose text holds no right-to-left character.
    if !para_rtl
        && !line_spans[span_start..]
            .iter()
            .any(|s| bidi::has_rtl(s.content.as_ref()))
    {
        return None;
    }

    let spans = line_spans.split_off(span_start);
    let map = line_view_map.split_off(map_start);

    // Cut the spans back into cell units: one grapheme cluster each, with
    // the map entries it occupies. A nonspacing mark the cell pass split
    // into a span of its own (a style edge between a letter and its niqqud)
    // rejoins its base here, so it is never dropped as a lone zero-width
    // cluster.
    let mut units: Vec<Unit> = Vec::new();
    let mut map_iter = map.iter().copied();
    let mut consumed = 0usize;
    for span in &spans {
        for g in span.content.graphemes(true) {
            let w = str_width(g);
            let first = g.chars().next().unwrap_or(' ');
            if w == 0 && bidi::is_nonspacing_mark(first) {
                if let Some(last) = units.last_mut() {
                    last.text.push_str(g);
                    continue;
                }
            }
            let mut m = Vec::with_capacity(w);
            for _ in 0..w {
                m.push(map_iter.next().unwrap_or(None));
            }
            consumed += w;
            units.push(Unit {
                text: g.to_string(),
                style: span.style,
                map: m,
            });
        }
    }
    if consumed != map.len() {
        // The spans and the map disagree about the row's width (a case the
        // cell pass never produces today); leave the row untouched.
        line_spans.extend(spans);
        line_view_map.extend(map);
        return None;
    }

    // A row wider than the window (no wrap, scrolled or not) holds only the
    // window's logical columns: reordering what lies past the right edge
    // would carry the window's start off screen.
    // (What lies past it goes back after the row as it was, off screen, so
    // the row keeps its width.)
    let mut tail: Vec<Unit> = Vec::new();
    if let Some(cols) = align_cols {
        let mut w = 0usize;
        let mut keep = units.len();
        for (i, u) in units.iter().enumerate() {
            if w + u.map.len() > cols {
                keep = i;
                break;
            }
            w += u.map.len();
        }
        tail = units.split_off(keep);
    }

    let texts: Vec<&str> = units.iter().map(|u| u.text.as_str()).collect();
    // Arabic letters take the form their logical neighbours call for, before
    // the row is turned around.
    let shaped = fresh_ui::render::arabic_shaping::shape_units(&texts);
    // An empty row of an RTL paragraph still aligns right (its caret goes
    // on the right).
    let order = if units.is_empty() && para_rtl {
        bidi::VisualOrder {
            order: Vec::new(),
            levels: Vec::new(),
        }
    } else if let Some(order) = bidi::reorder_units(&texts, para_rtl) {
        order
    } else {
        line_spans.extend(spans);
        line_view_map.extend(map);
        return None;
    };

    let total: usize = units.iter().map(|u| u.map.len()).sum();
    let pad = match align_cols {
        Some(cols) if para_rtl => cols.saturating_sub(total),
        _ => 0,
    };

    if pad > 0 {
        line_spans.push(Span::styled(" ".repeat(pad), pad_style));
        let carries_eol = eol_byte.filter(|b| !map.contains(&Some(*b)));
        for i in 0..pad {
            line_view_map.push(if i + 1 == pad { carries_eol } else { None });
        }
    }

    // Emit in visual order, merging neighbours of the same style.
    let mut cur_text = String::new();
    let mut cur_style: Option<Style> = None;
    for &li in &order.order {
        let unit = &units[li];
        // A direction mark that took no cell (one a plugin put into a
        // replacement to steer the paragraph) has done its job: the
        // terminal is not shown it.
        if unit.map.is_empty()
            && unit
                .text
                .chars()
                .next()
                .is_some_and(|c| bidi::control_name(c).is_some())
        {
            continue;
        }
        let base = shaped
            .as_ref()
            .map_or(unit.text.as_str(), |s| s[li].as_str());
        let text = if order.is_rtl_at(li) {
            bidi::mirror_str(base)
        } else {
            base.to_string()
        };
        if cur_style != Some(unit.style) {
            if let Some(style) = cur_style.take() {
                line_spans.push(Span::styled(std::mem::take(&mut cur_text), style));
            }
            cur_style = Some(unit.style);
        }
        cur_text.push_str(&text);
        line_view_map.extend(unit.map.iter().copied());
    }
    if let Some(style) = cur_style {
        if !cur_text.is_empty() {
            line_spans.push(Span::styled(cur_text, style));
        }
    }
    for unit in tail {
        line_spans.push(Span::styled(unit.text, unit.style));
        line_view_map.extend(unit.map);
    }

    let eol_x = if para_rtl {
        (map_start + pad).saturating_sub(if pad > 0 { 1 } else { 0 })
    } else {
        map_start + pad + total
    };
    Some(BidiRow {
        eol_x: eol_x.min(u16::MAX as usize) as u16,
        pad,
    })
}

/// The base direction of every view row's paragraph. A paragraph is a run of
/// rows joined by soft wraps. Its direction comes from the buffer text of
/// those rows: virtual text, inlay hints and control markers are skipped
/// (a paragraph that is only virtual text reads by that text), so it matches what [`bidi::line_is_rtl`] says for the raw line (which
/// the arrow-key swap uses). When the view starts part-way through a
/// paragraph, `line_rtl` gives the direction of the whole buffer line
/// holding a byte, so scrolling cannot flip it. `mode` is the document's
/// paragraph direction. Under `Auto` a paragraph with no strong letter reads
/// as the nearest one above that has one (`bidi::line_is_rtl_in`): the last
/// such paragraph on screen, or `line_rtl`, which looks above the view.
pub(super) fn paragraph_directions(
    view_lines: &[crate::view::ui::view_pipeline::ViewLine],
    mode: bidi::ParagraphMode,
    line_rtl: impl FnMut(usize) -> bool,
) -> Vec<bool> {
    use crate::view::ui::view_pipeline::LineStart;
    let mut out = vec![false; view_lines.len()];
    if !bidi::enabled() {
        return out;
    }
    let mut line_rtl = line_rtl;
    // The direction of the last paragraph on screen with buffer text and a
    // strong letter of its own.
    let mut last_strong: Option<bool> = None;
    let mut i = 0;
    while i < view_lines.len() {
        let mut j = i + 1;
        while j < view_lines.len() && matches!(view_lines[j].line_start, LineStart::AfterBreak) {
            j += 1;
        }
        let rtl = match mode {
            bidi::ParagraphMode::Ltr => false,
            bidi::ParagraphMode::Rtl => true,
            bidi::ParagraphMode::Auto => {
                let head = (i == 0 && matches!(view_lines[0].line_start, LineStart::AfterBreak))
                    .then(|| {
                        view_lines[i..j]
                            .iter()
                            .find_map(|vl| vl.char_source_bytes.iter().flatten().next().copied())
                    })
                    .flatten();
                let first_byte = || {
                    view_lines[i..j]
                        .iter()
                        .find_map(|vl| vl.char_source_bytes.iter().flatten().next().copied())
                };
                match head {
                    Some(byte) => {
                        let rtl = line_rtl(byte);
                        last_strong = Some(rtl);
                        rtl
                    }
                    // A paragraph of virtual text alone (a plugin's
                    // injected line, such as a table border steered by an
                    // RLM) has no buffer text: it reads by its own text.
                    None if first_byte().is_none() => mode.resolve(
                        view_lines[i..j]
                            .iter()
                            .find_map(|vl| bidi::first_strong_rtl(&vl.text)),
                    ),
                    None => match view_lines[i..j].iter().find_map(source_first_strong) {
                        Some(rtl) => {
                            last_strong = Some(rtl);
                            rtl
                        }
                        None => match (last_strong, first_byte()) {
                            (Some(rtl), _) => rtl,
                            (None, Some(byte)) => line_rtl(byte),
                            (None, None) => mode.resolve(None),
                        },
                    },
                }
            }
        };
        for slot in &mut out[i..j] {
            *slot = rtl;
        }
        i = j;
    }
    out
}

/// The first strong direction among a view row's buffer characters: each
/// character that is the only one drawn for its source byte. Virtual text
/// has no source byte; a marker, tab or byte escape draws several
/// characters for one byte, and none of them is strong text.
pub(crate) fn source_first_strong(vl: &crate::view::ui::view_pipeline::ViewLine) -> Option<bool> {
    // Fast path: an ASCII row whose characters each have a byte of their
    // own is all buffer text. A drawn control marker (`<RLE>`) shares one
    // byte across its characters, so a row with `<` checks for that first.
    if vl.text.is_ascii()
        && vl.char_source_bytes.iter().all(|b| b.is_some())
        && (!vl.text.contains('<') || vl.char_source_bytes.windows(2).all(|w| w[0] != w[1]))
    {
        return bidi::first_strong_rtl(&vl.text);
    }
    let src = &vl.char_source_bytes;
    let mut buf = [0u8; 4];
    let mut text = String::new();
    for (k, ch) in vl.text.chars().enumerate() {
        let Some(b) = src.get(k).copied().flatten() else {
            continue;
        };
        let shared = (k > 0 && src[k - 1] == Some(b)) || src.get(k + 1) == Some(&Some(b));
        if !shared {
            text.push_str(ch.encode_utf8(&mut buf));
        }
    }
    bidi::first_strong_rtl(&text)
}
