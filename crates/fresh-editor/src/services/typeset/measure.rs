//! `typesetMeasure`: paragraphs of styled text shaped into glyphs, cut where
//! lines may break, with what a layout needs to break them well: the white
//! space between pieces, hyphenation points, and each piece's direction.

use super::fonts::{Fonts, Want};
use fresh_core::typeset::{
    TypesetGlyph, TypesetMeasureRequest, TypesetMeasureResult, TypesetMeasuredParagraph,
    TypesetParagraph, TypesetRun, TypesetSegment, TypesetStyle,
};
use std::collections::HashMap;
use std::str::FromStr;

/// The object replacement character: a picture in a line of text, as wide
/// as the layout makes it.
const OBJECT: char = '\u{FFFC}';

/// A style resolved: its faces and features.
struct Resolved {
    chain: Vec<usize>,
    weight: u16,
    italic: bool,
    features: Vec<rustybuzz::Feature>,
}

fn want(style: &TypesetStyle) -> Want {
    Want {
        families: style.families.clone(),
        weight: style.weight.unwrap_or(400).clamp(1, 1000),
        italic: style.italic.unwrap_or(false),
    }
}

/// A piece of a segment: bytes `start..end` of the paragraph, in one span,
/// level and face.
struct Piece {
    start: usize,
    end: usize,
    span: usize,
    level: u8,
    font: usize,
}

/// A segment before shaping.
struct Cut {
    pieces: Vec<Piece>,
    /// Its trailing white space: bytes, and the face it is measured in.
    space: Option<(usize, usize, usize)>,
    space_level: u8,
    hard: bool,
}

/// Measure `req` with `fonts`.
pub fn measure(fonts: &mut Fonts, req: &TypesetMeasureRequest) -> TypesetMeasureResult {
    let mut styles: HashMap<&str, Resolved> = HashMap::new();
    for (name, style) in &req.styles {
        let w = want(style);
        let chain = fonts.chain(&w);
        let features = style
            .features
            .iter()
            .flatten()
            .filter_map(|f| rustybuzz::Feature::from_str(f).ok())
            .collect();
        styles.insert(
            name,
            Resolved {
                chain,
                weight: w.weight,
                italic: w.italic,
                features,
            },
        );
    }
    // A span naming no style is set in the first style's faces, or the
    // last resort's.
    let fallback = Resolved {
        chain: fonts.chain(&Want {
            families: Vec::new(),
            weight: 400,
            italic: false,
        }),
        weight: 400,
        italic: false,
        features: Vec::new(),
    };
    // First every face is chosen (which may load faces), then the text is
    // shaped with them.
    let cut: Vec<(String, bool, Vec<Cut>)> = req
        .paragraphs
        .iter()
        .map(|p| cut_paragraph(fonts, &styles, &fallback, p))
        .collect();
    let fonts: &Fonts = fonts;
    let mut shapers: HashMap<usize, Option<rustybuzz::Face<'_>>> = HashMap::new();
    let mut paragraphs = Vec::with_capacity(cut.len());
    for ((text, rtl, cuts), p) in cut.iter().zip(&req.paragraphs) {
        let hyphenate = p.hyphenate.unwrap_or(false);
        let lang = p
            .lang
            .as_deref()
            .and_then(|l| {
                let b = l.as_bytes();
                (b.len() >= 2).then(|| [b[0].to_ascii_lowercase(), b[1].to_ascii_lowercase()])
            })
            .and_then(hypher::Lang::from_iso);
        let mut segments = Vec::with_capacity(cuts.len());
        for c in cuts {
            let mut runs = Vec::with_capacity(c.pieces.len());
            for piece in &c.pieces {
                let style = p
                    .spans
                    .get(piece.span)
                    .and_then(|s| styles.get(s.style.as_str()))
                    .unwrap_or(&fallback);
                let shaper = shapers
                    .entry(piece.font)
                    .or_insert_with(|| fonts.faces[piece.font].shaper());
                let upem = fonts.faces[piece.font].upem;
                let run_text = &text[piece.start..piece.end];
                let glyphs = shaper.as_ref().map_or_else(Vec::new, |face| {
                    shape(face, upem, run_text, piece.level % 2 == 1, &style.features)
                });
                let hyphen = shaper
                    .as_ref()
                    .and_then(|face| {
                        shape(face, upem, "-", false, &[])
                            .first()
                            .map(|g| (g.0, g.1))
                    })
                    .unwrap_or((0, 0.33));
                runs.push(TypesetRun {
                    font: piece.font as u32,
                    span: piece.span as u32,
                    level: piece.level,
                    text: run_text.to_string(),
                    glyphs,
                    hyphen,
                });
            }
            let hyphens = match lang {
                Some(lang) if hyphenate => hyphenation_points(&runs, lang),
                _ => Vec::new(),
            };
            let space = c.space.map_or(0.0, |(a, b, font)| {
                let shaper = shapers
                    .entry(font)
                    .or_insert_with(|| fonts.faces[font].shaper());
                let upem = fonts.faces[font].upem;
                text[a..b]
                    .chars()
                    .map(|ch| {
                        let s = if ch == '\t' { "    " } else { " " };
                        shaper.as_ref().map_or(0.25, |face| {
                            shape(face, upem, s, false, &[])
                                .iter()
                                .map(|g| g.1)
                                .sum::<f32>()
                        })
                    })
                    .sum()
            });
            // A segment of white space alone (a code line's indentation)
            // is kept: its space is part of the line.
            if !runs.is_empty() || c.hard || space > 0.0 {
                segments.push(TypesetSegment {
                    runs,
                    space,
                    space_level: c.space_level,
                    hyphens,
                    hard: c.hard,
                });
            }
        }
        paragraphs.push(TypesetMeasuredParagraph {
            rtl: *rtl,
            segments,
        });
    }
    drop(shapers);
    let images = req
        .images
        .iter()
        .flatten()
        .map(|src| super::images::size(src))
        .collect();
    TypesetMeasureResult {
        paragraphs,
        fonts: fonts.infos(),
        images,
        files: (req.files == Some(true)).then(|| fonts.files()),
    }
}

/// A paragraph's text, its direction, and its segments with faces chosen.
fn cut_paragraph(
    fonts: &mut Fonts,
    styles: &HashMap<&str, Resolved>,
    fallback: &Resolved,
    p: &TypesetParagraph,
) -> (String, bool, Vec<Cut>) {
    let mut text = String::new();
    let mut span_of = Vec::new();
    for (i, s) in p.spans.iter().enumerate() {
        text.push_str(&s.text);
        span_of.extend(std::iter::repeat_n(i, s.text.len()));
    }
    let level = match p.dir.as_deref() {
        Some("rtl") => Some(unicode_bidi::Level::rtl()),
        Some("ltr") => Some(unicode_bidi::Level::ltr()),
        _ => None,
    };
    let mut bidi = unicode_bidi::BidiInfo::new(&text, level);
    // A hard line break is a paragraph separator to the bidi algorithm,
    // which would give each line its own direction: the paragraph has one,
    // its first line's.
    if level.is_none() && bidi.paragraphs.len() > 1 {
        let first = bidi.paragraphs[0].level;
        bidi = unicode_bidi::BidiInfo::new(&text, Some(first));
    }
    let rtl = bidi
        .paragraphs
        .first()
        .map_or(level.is_some_and(|l| l.is_rtl()), |p| p.level.is_rtl());
    let levels: Vec<u8> = bidi.levels.iter().map(|l| l.number()).collect();
    let style_of = |span: usize| -> &Resolved {
        p.spans
            .get(span)
            .and_then(|s| styles.get(s.style.as_str()))
            .unwrap_or(fallback)
    };
    let mut cuts = Vec::new();
    let mut start = 0;
    for (end, op) in unicode_linebreak::linebreaks(&text) {
        let seg = &text[start..end];
        let body = seg.trim_end_matches(|c: char| c.is_whitespace());
        let body_end = start + body.len();
        let hard = op == unicode_linebreak::BreakOpportunity::Mandatory && end < text.len();
        let mut pieces: Vec<Piece> = Vec::new();
        for (off, c) in body.char_indices() {
            let b = start + off;
            let span = span_of[b];
            let style = style_of(span);
            let level = levels[b];
            // A mark stays in its letter's face; so does white space inside
            // a segment (a no-break space). The object character stands for
            // a picture the layout puts there: it is in the span's own face.
            let font = match pieces.last() {
                _ if c == OBJECT => style.chain.first().copied().unwrap_or(0),
                Some(last)
                    if last.span == span
                        && (c.is_whitespace() || is_mark(c))
                        && last.level == level =>
                {
                    last.font
                }
                _ => fonts.face_for(&style.chain, c, style.weight, style.italic),
            };
            match pieces.last_mut() {
                Some(last) if last.span == span && last.level == level && last.font == font => {
                    last.end = b + c.len_utf8();
                }
                _ => pieces.push(Piece {
                    start: b,
                    end: b + c.len_utf8(),
                    span,
                    level,
                    font,
                }),
            }
        }
        let space = (body_end < end).then(|| {
            let font = pieces.last().map_or_else(
                || {
                    let style = style_of(span_of[body_end]);
                    style.chain.first().copied().unwrap_or(0)
                },
                |p| p.font,
            );
            // A line break's newline is no space.
            let ws_end = start
                + seg
                    .trim_end_matches(['\n', '\r', '\u{2028}', '\u{2029}'])
                    .len();
            (body_end, ws_end.max(body_end), font)
        });
        let space_level = if body_end < end { levels[body_end] } else { 0 };
        cuts.push(Cut {
            pieces,
            space,
            space_level,
            hard,
        });
        start = end;
    }
    (text, rtl, cuts)
}

/// `text` shaped in `face`, advances and offsets in ems.
fn shape(
    face: &rustybuzz::Face<'_>,
    upem: f32,
    text: &str,
    rtl: bool,
    features: &[rustybuzz::Feature],
) -> Vec<TypesetGlyph> {
    let mut buf = rustybuzz::UnicodeBuffer::new();
    buf.push_str(text);
    buf.set_direction(if rtl {
        rustybuzz::Direction::RightToLeft
    } else {
        rustybuzz::Direction::LeftToRight
    });
    buf.guess_segment_properties();
    let out = rustybuzz::shape(face, features, buf);
    out.glyph_infos()
        .iter()
        .zip(out.glyph_positions())
        .map(|(info, pos)| {
            (
                info.glyph_id as u16,
                pos.x_advance as f32 / upem,
                pos.x_offset as f32 / upem,
                pos.y_offset as f32 / upem,
                info.cluster,
            )
        })
        .collect()
}

/// Where the segment's words may be hyphenated: within one run, a word of
/// letters read left to right, at least five long.
fn hyphenation_points(runs: &[TypesetRun], lang: hypher::Lang) -> Vec<(u32, u32)> {
    let mut out = Vec::new();
    for (ri, run) in runs.iter().enumerate() {
        if run.level % 2 == 1 {
            continue;
        }
        // Each word of the run: letters, maybe after leading punctuation.
        let mut word_start = None;
        let bytes: Vec<(usize, char)> = run.text.char_indices().collect();
        for k in 0..=bytes.len() {
            let letter = bytes.get(k).is_some_and(|(_, c)| c.is_alphabetic());
            match (letter, word_start) {
                (true, None) => word_start = Some(k),
                (false, Some(s)) => {
                    let a = bytes[s].0;
                    let b = bytes.get(k).map_or(run.text.len(), |(o, _)| *o);
                    let word = &run.text[a..b];
                    if word.chars().count() >= 5 {
                        let syllables: Vec<&str> = hypher::hyphenate(word, lang).collect();
                        let mut off = a;
                        for s in &syllables[..syllables.len().saturating_sub(1)] {
                            off += s.len();
                            out.push((ri as u32, off as u32));
                        }
                    }
                    word_start = None;
                }
                _ => {}
            }
        }
    }
    out
}

fn is_mark(c: char) -> bool {
    matches!(c as u32,
        0x0300..=0x036F | 0x0483..=0x0489 | 0x0591..=0x05C7 | 0x0610..=0x061A
        | 0x064B..=0x065F | 0x0670 | 0x06D6..=0x06ED | 0x0900..=0x0903
        | 0x093A..=0x094F | 0x1AB0..=0x1AFF | 0x1DC0..=0x1DFF | 0x200C | 0x200D
        | 0x20D0..=0x20FF | 0x3099..=0x309A | 0xFE00..=0xFE0F | 0xFE20..=0xFE2F)
}

#[cfg(test)]
mod tests {
    use super::super::fonts::tests::HEBREW;
    use super::*;
    use fresh_core::typeset::TypesetSpan;

    fn req(dir: Option<&str>, spans: &[(&str, &str)]) -> TypesetMeasureRequest {
        let style = |weight| TypesetStyle {
            families: vec!["JetBrains Mono".into()],
            weight: Some(weight),
            ..Default::default()
        };
        TypesetMeasureRequest {
            styles: [("body".into(), style(400)), ("bold".into(), style(700))]
                .into_iter()
                .collect(),
            paragraphs: vec![TypesetParagraph {
                spans: spans
                    .iter()
                    .map(|(t, s)| TypesetSpan {
                        text: t.to_string(),
                        style: s.to_string(),
                    })
                    .collect(),
                lang: Some("en".into()),
                dir: dir.map(String::from),
                hyphenate: Some(true),
            }],
            images: None,
            files: None,
        }
    }

    #[test]
    fn a_paragraph_is_cut_where_lines_may_break() {
        let mut fonts = Fonts::only(&[]);
        let out = measure(&mut fonts, &req(None, &[("one two\nthree", "body")]));
        let p = &out.paragraphs[0];
        assert!(!p.rtl);
        let texts: Vec<_> = p
            .segments
            .iter()
            .map(|s| s.runs.iter().map(|r| r.text.as_str()).collect::<String>())
            .collect();
        assert_eq!(texts, ["one", "two", "three"]);
        // A space after "one", a forced break after "two" (and no space).
        assert!(
            p.segments[0].space > 0.5 && p.segments[0].space < 0.7,
            "{}",
            p.segments[0].space
        );
        assert!(!p.segments[0].hard);
        assert!(p.segments[1].hard);
        assert_eq!(p.segments[1].space, 0.0);
        // A monospace face: every glyph 0.6 em.
        assert!(p.segments[2].runs[0]
            .glyphs
            .iter()
            .all(|g| (g.1 - 0.6).abs() < 1e-3));
        assert!(out.fonts[0].monospace);
    }

    #[test]
    fn runs_split_where_the_span_changes() {
        let mut fonts = Fonts::only(&[]);
        let out = measure(&mut fonts, &req(None, &[("bold", "bold"), ("ly", "body")]));
        let runs = &out.paragraphs[0].segments[0].runs;
        assert_eq!(runs.len(), 2);
        assert_eq!((runs[0].span, runs[1].span), (0, 1));
        assert_eq!(
            runs[1].glyphs[0].4, 0,
            "clusters count from the run's start"
        );
    }

    #[test]
    fn long_words_get_hyphenation_points() {
        let mut fonts = Fonts::only(&[]);
        let out = measure(&mut fonts, &req(None, &[("hyphenation", "body")]));
        let seg = &out.paragraphs[0].segments[0];
        assert!(!seg.hyphens.is_empty());
        for (run, at) in &seg.hyphens {
            assert_eq!(*run, 0);
            assert!(*at > 0 && (*at as usize) < "hyphenation".len());
        }
    }

    #[test]
    fn hebrew_reads_right_to_left_in_its_own_face() {
        let mut fonts = Fonts::only(&[HEBREW]);
        let out = measure(&mut fonts, &req(None, &[("שלום Fresh", "body")]));
        let p = &out.paragraphs[0];
        assert!(p.rtl);
        let hebrew = &p.segments[0].runs[0];
        assert_eq!(hebrew.level % 2, 1);
        assert!(out.fonts[hebrew.font as usize].name.contains("Hebrew"));
        let latin = &p.segments[1].runs[0];
        assert_eq!(latin.level, 2);
        assert_eq!(p.segments[0].space_level, 1);
    }

    #[test]
    fn latin_words_in_a_right_to_left_paragraph_keep_their_order() {
        // The spaces between them are embedded with them (level 2), so the
        // phrase is turned round as one, not word by word.
        let mut fonts = Fonts::only(&[HEBREW]);
        let out = measure(
            &mut fonts,
            &req(Some("rtl"), &[("third item in English", "body")]),
        );
        let p = &out.paragraphs[0];
        assert!(p.rtl);
        let levels: Vec<u8> = p.segments.iter().map(|s| s.space_level).collect();
        assert_eq!(levels, vec![2, 2, 2, 0]);
    }

    #[test]
    fn a_hard_break_keeps_the_paragraph_direction() {
        // Latin after a forced break in a Hebrew paragraph: still embedded
        // in it (level 2), not a left-to-right paragraph of its own.
        let mut fonts = Fonts::only(&[HEBREW]);
        let out = measure(
            &mut fonts,
            &req(None, &[("שלום עולם\nhello world", "body")]),
        );
        let p = &out.paragraphs[0];
        assert!(p.rtl);
        let hello = p
            .segments
            .iter()
            .find(|s| s.runs.iter().any(|r| r.text == "hello"))
            .unwrap();
        assert_eq!(hello.runs[0].level, 2);
    }

    #[test]
    fn leading_spaces_are_kept() {
        // A code line's indentation: a segment of spaces alone.
        let mut fonts = Fonts::only(&[]);
        let out = measure(&mut fonts, &req(None, &[("  x", "body")]));
        let p = &out.paragraphs[0];
        let total: f32 = p
            .segments
            .iter()
            .map(|s| {
                s.space
                    + s.runs
                        .iter()
                        .flat_map(|r| &r.glyphs)
                        .map(|g| g.1)
                        .sum::<f32>()
            })
            .sum();
        assert!(
            (total - 1.8).abs() < 1e-3,
            "three monospace cells, got {total}"
        );
        assert!(p.segments[0].space > 0.0);
    }

    #[test]
    fn an_object_takes_the_span_face() {
        // U+FFFC stands for a picture in the line: it is measured in the
        // span's own face, whatever face has a glyph for it.
        let mut fonts = Fonts::only(&[HEBREW]);
        let out = measure(&mut fonts, &req(None, &[("a\u{FFFC}b", "body")]));
        let runs = &out.paragraphs[0].segments[0].runs;
        assert_eq!(runs.len(), 1, "one run: {runs:?}");
        assert!(out.fonts[runs[0].font as usize].monospace);
    }
}
