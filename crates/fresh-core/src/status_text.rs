//! The text of the editor's status-bar elements from the facts they show:
//! the editor's status bar (`view::ui::status_bar`) and the web client's
//! (through its WebAssembly module) word them here.

/// Minimum column-width to reserve for the column number portion of the
/// cursor indicator. Chosen so the bar stays stable across lines with up
/// to 3-digit column numbers without showing leading padding for the
/// common single-digit case (the text is suffix-padded, not number-padded).
pub const CURSOR_COL_RESERVE: usize = 3;

/// The cursor's column (0-based): the grapheme clusters of `before`, its
/// line's text before it (issue #2090).
pub fn cursor_column(before: &str) -> usize {
    crate::grapheme::grapheme_count(before)
}

/// Format the cursor's `Ln X, Col Y` indicator so its rendered width is
/// stable as the cursor moves. The numbers themselves are emitted with
/// their natural width — preserving the format existing tests and screen-
/// readers rely on — and trailing spaces are appended to reach a minimum
/// width derived from the buffer's total line count and a fixed reserve
/// for the column number. Fixes the status bar shifting reported in
/// issue #1967.
pub fn cursor_position(line: usize, col: usize, line_count: usize) -> String {
    let text = format!("Ln {line}, Col {col}");
    let line_digits = line_count.max(1).to_string().len();
    // "Ln , Col " literals are 9 ASCII chars.
    let min_width = 9 + line_digits + CURSOR_COL_RESERVE;
    if text.len() < min_width {
        format!("{text:<min_width$}")
    } else {
        text
    }
}

/// Compact variant of [`cursor_position`] (`{cursor:compact}`). Renders as
/// `line:col` with the same stable-width trailing-space strategy.
pub fn cursor_position_compact(line: usize, col: usize, line_count: usize) -> String {
    let text = format!("{line}:{col}");
    let line_digits = line_count.max(1).to_string().len();
    // ":" literal is 1 ASCII char.
    let min_width = 1 + line_digits + CURSOR_COL_RESERVE;
    if text.len() < min_width {
        format!("{text:<min_width$}")
    } else {
        text
    }
}

/// The cursor indicator of a buffer whose lines are not counted: its byte.
pub fn cursor_byte(position: usize, compact: bool) -> String {
    if compact {
        position.to_string()
    } else {
        format!("Byte {position}")
    }
}

/// `{filename}`: the buffer's name, `[+]` when modified, `[RO]` when
/// read-only.
pub fn filename(name: &str, modified: bool, read_only: bool) -> String {
    let modified = if modified { " [+]" } else { "" };
    let read_only = if read_only { " [RO]" } else { "" };
    format!("{name}{modified}{read_only}")
}

/// `{diagnostics}`: `E:n W:n I:n`, each count left out when none.
pub fn diagnostic_counts(errors: usize, warnings: usize, infos: usize) -> String {
    [("E", errors), ("W", warnings), ("I", infos)]
        .iter()
        .filter(|(_, n)| *n > 0)
        .map(|(k, n)| format!("{k}:{n}"))
        .collect::<Vec<_>>()
        .join(" ")
}

/// `{chord}`: the keys of a chord being typed.
pub fn chord(keys: &[String]) -> String {
    format!("[{}]", keys.join(" "))
}

/// `{clock}`: `HH:MM`.
pub fn clock(hour: u32, minute: u32) -> String {
    format!("{hour:02}:{minute:02}")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn elements_read_as_the_editor_words_them() {
        assert_eq!(cursor_position(3, 7, 50), "Ln 3, Col 7   ");
        assert_eq!(cursor_position_compact(3, 7, 50), "3:7   ");
        assert_eq!(cursor_byte(12, false), "Byte 12");
        assert_eq!(diagnostic_counts(1, 2, 0), "E:1 W:2");
        assert_eq!(diagnostic_counts(0, 0, 0), "");
        assert_eq!(filename("a.rs", true, false), "a.rs [+]");
        assert_eq!(chord(&["Ctrl+K".into()]), "[Ctrl+K]");
        assert_eq!(clock(9, 5), "09:05");
        assert_eq!(cursor_column("e\u{301}x"), 2);
    }
}
