//! `help.manual`: the editor's manual (`docs/fresh.txt`, compiled in) as
//! its Help (`Action::ShowHelp`) shows it. The manual carries ANSI escape
//! codes, which the editor's renderer reads with its `AnsiParser`, a new
//! one for each line, hiding the codes and styling the text after them; a
//! client is given the text as drawn and the styles, read by that parser.

use crate::primitives::ansi::AnsiParser;
use crate::view::theme::TokenColorExt;
use crate::workspace_server::protocol::msg::{HelpManual, StyledRange};
use fresh_core::api::TokenColor;
use ratatui::style::{Modifier, Style};

/// The manual, in the buffer the editor shows it in.
pub fn manual() -> HelpManual {
    let (text, styles) = drawn(&crate::app::help::HELP_MANUAL_CONTENT);
    HelpManual {
        name: crate::app::help::HELP_MANUAL_BUFFER_NAME.to_string(),
        text,
        styles,
    }
}

/// `source` as the editor draws it: its visible text, and each run of it
/// in a style its escape codes gave (text in the default style has none).
pub fn drawn(source: &str) -> (String, Vec<StyledRange>) {
    let mut text = String::with_capacity(source.len());
    let mut styles: Vec<StyledRange> = Vec::new();
    for (i, line) in source.split('\n').enumerate() {
        if i > 0 {
            text.push('\n');
        }
        let mut parser = AnsiParser::new();
        for ch in line.chars() {
            let Some(style) = parser.parse_char(ch) else {
                continue;
            };
            let start = text.len();
            text.push(ch);
            if style == Style::default() {
                continue;
            }
            let range = styled(start, text.len(), style);
            match styles.last_mut() {
                Some(last) if last.end == start && same_style(last, &range) => last.end = range.end,
                _ => styles.push(range),
            }
        }
    }
    (text, styles)
}

/// Bytes `start..end` in `style`.
fn styled(start: usize, end: usize, style: Style) -> StyledRange {
    let has = |m: Modifier| style.add_modifier.contains(m);
    StyledRange {
        start,
        end,
        fg: style.fg.and_then(TokenColor::from_ratatui),
        bg: style.bg.and_then(TokenColor::from_ratatui),
        bold: has(Modifier::BOLD),
        italic: has(Modifier::ITALIC),
        underline: has(Modifier::UNDERLINED),
        reverse: has(Modifier::REVERSED),
        strike: has(Modifier::CROSSED_OUT),
    }
}

/// Whether two ranges are in the same style.
fn same_style(a: &StyledRange, b: &StyledRange) -> bool {
    StyledRange {
        start: 0,
        end: 0,
        ..a.clone()
    } == StyledRange {
        start: 0,
        end: 0,
        ..b.clone()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn escape_codes_are_hidden_and_style_the_text_after_them() {
        let (text, styles) = drawn("a\x1b[1;92mbé\x1b[0mc\n\x1b[4md");
        assert_eq!(text, "abéc\nd");
        assert_eq!(
            styles,
            vec![
                StyledRange {
                    start: 1,
                    end: 4,
                    fg: Some(TokenColor::Named("LightGreen".to_string())),
                    bold: true,
                    ..Default::default()
                },
                StyledRange {
                    start: 6,
                    end: 7,
                    underline: true,
                    ..Default::default()
                },
            ]
        );
    }

    #[test]
    fn a_style_ends_with_its_line_as_the_editor_draws_it() {
        // The renderer reads each line with a new parser.
        let (text, styles) = drawn("\x1b[1ma\nb");
        assert_eq!(text, "a\nb");
        assert_eq!(styles.len(), 1);
        assert_eq!((styles[0].start, styles[0].end), (0, 1));
    }

    #[test]
    fn the_manual_is_the_editors() {
        let m = manual();
        assert_eq!(m.name, crate::app::help::HELP_MANUAL_BUFFER_NAME);
        assert!(!m.text.contains('\x1b'));
        assert!(!m.styles.is_empty());
        assert!(m
            .styles
            .iter()
            .all(|s| s.start < s.end && s.end <= m.text.len()));
    }
}
