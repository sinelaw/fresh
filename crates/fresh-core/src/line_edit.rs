//! What the editor's line commands do to a line, as functions of its text:
//! the indentation one level is, how much a dedent or an indentation-aware
//! Backspace takes, the pairs Backspace and Enter treat as one, and how
//! Toggle Comment and Sort Lines rewrite lines. The editor reads the text
//! from its buffer and turns the answers into its edits; the web client's
//! WebAssembly module answers the same questions for the text it holds.

use serde::Serialize;

/// One level of indentation: a tab, or `tab_size` spaces.
pub fn indent_unit(use_tabs: bool, tab_size: usize) -> String {
    if use_tabs {
        "\t".to_string()
    } else {
        " ".repeat(tab_size)
    }
}

/// An indentation `indent_width` columns wide: tabs (then the spaces left
/// over) when `use_tabs`, else spaces.
pub fn indent_to_string(indent_width: usize, use_tabs: bool, tab_size: usize) -> String {
    if use_tabs && tab_size > 0 {
        let num_tabs = indent_width / tab_size;
        let remaining_spaces = indent_width % tab_size;
        let mut result = "\t".repeat(num_tabs);
        if remaining_spaces > 0 {
            result.push_str(&" ".repeat(remaining_spaces));
        }
        result
    } else {
        " ".repeat(indent_width)
    }
}

/// How many bytes a dedent takes from the start of a line whose text starts
/// with `head`: a leading tab, else up to `tab_size` leading spaces.
pub fn dedent_len(head: &[u8], tab_size: usize) -> usize {
    if head.first() == Some(&b'\t') {
        1
    } else {
        head.iter()
            .take(tab_size)
            .take_while(|&&b| b == b' ')
            .count()
    }
}

/// What Backspace takes when only spaces and tabs (`prefix`) are before the
/// cursor on its line: the tab before it, or up to `tab_size` of the spaces
/// before it (one indentation level). `None` when something else is before
/// it, or nothing: Backspace takes one character then.
pub fn backspace_dedent_len(prefix: &[u8], tab_size: usize) -> Option<usize> {
    if prefix.is_empty() || !prefix.iter().all(|&b| b == b' ' || b == b'\t') {
        return None;
    }
    let n = if prefix.last() == Some(&b'\t') {
        1
    } else {
        prefix
            .iter()
            .rev()
            .take_while(|&&b| b == b' ')
            .count()
            .min(tab_size)
    };
    (n > 0).then_some(n)
}

/// Whether the characters either side of the cursor are a pair auto-close
/// made (a bracket or a quote and its closer): Backspace between them takes
/// both.
pub fn is_auto_pair(before: Option<u8>, after: Option<u8>) -> bool {
    matches!(
        (before, after),
        (Some(b'('), Some(b')'))
            | (Some(b'['), Some(b']'))
            | (Some(b'{'), Some(b'}'))
            | (Some(b'"'), Some(b'"'))
            | (Some(b'\''), Some(b'\''))
            | (Some(b'`'), Some(b'`'))
    )
}

/// Whether the cursor is between a bracket and its closer (not quotes):
/// Enter there opens an indented line between them.
pub fn is_bracket_pair(before: Option<u8>, after: Option<u8>) -> bool {
    matches!(
        (before, after),
        (Some(b'('), Some(b')')) | (Some(b'['), Some(b']')) | (Some(b'{'), Some(b'}'))
    )
}

/// Whether the line starting at `line_start` is one of the lines a
/// selection from `start` to `end` covers, for Indent and Dedent: a line
/// the selection ends at the start of has none of it selected (#1304),
/// except the line of a selection that is a single point.
pub fn selection_covers_line(line_start: usize, start: usize, end: usize) -> bool {
    !(line_start > end || (line_start == end && line_start > start))
}

/// How much of each line's start Toggle Comment reads.
pub const COMMENT_HEAD: usize = 100;

/// A language's comment prefix as Toggle Comment writes it: with a space
/// after it.
pub fn comment_prefix(prefix: &str) -> String {
    if prefix.ends_with(' ') {
        prefix.to_string()
    } else {
        format!("{prefix} ")
    }
}

/// An edit of one of the lines a command was given: at byte `at` of line
/// `line`, `delete` bytes go and `insert` comes.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct LinePatch {
    pub line: usize,
    pub at: usize,
    pub delete: usize,
    pub insert: String,
}

/// What Toggle Comment does to some lines: uncomment them (all were
/// commented) or comment them, by its patches.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct CommentToggle {
    pub uncomment: bool,
    pub patches: Vec<LinePatch>,
}

/// Toggle Comment over lines, each given by the text from its start (up to
/// [`COMMENT_HEAD`] bytes, the lines after it included where it is
/// shorter), with `prefix` (as [`comment_prefix`] writes it): when every
/// line starts (after its indentation) with the prefix, it comes off each,
/// with its space where it has one; else it goes in at each line's start.
pub fn toggle_comment(prefix: &str, heads: &[&[u8]]) -> CommentToggle {
    let trimmed = prefix.trim();
    let uncomment = heads.iter().all(|head| {
        let n = head.len().min(prefix.len() + 10);
        String::from_utf8_lossy(&head[..n])
            .trim_start()
            .starts_with(trimmed)
    });
    let patches = heads
        .iter()
        .enumerate()
        .filter_map(|(line, head)| {
            if !uncomment {
                return Some(LinePatch {
                    line,
                    at: 0,
                    delete: 0,
                    insert: prefix.to_string(),
                });
            }
            let text = String::from_utf8_lossy(head);
            // Where the comment prefix starts (after leading whitespace).
            let at: usize = text
                .chars()
                .take_while(|c| c.is_whitespace() && *c != '\n')
                .map(char::len_utf8)
                .sum();
            let rest = &text[at..];
            rest.starts_with(trimmed).then(|| LinePatch {
                line,
                at,
                delete: if rest.starts_with(prefix) {
                    prefix.len()
                } else {
                    trimmed.len()
                },
                insert: String::new(),
            })
        })
        .collect();
    CommentToggle { uncomment, patches }
}

/// Sort Lines over a selection's text: its lines in order (as Rust orders
/// strings), joined by `line_ending`, with a line break at the end when
/// the text had one; `None` when there is nothing to sort (one line) or
/// sorting leaves it as it was.
pub fn sort_lines(text: &str, line_ending: &str) -> Option<String> {
    let mut lines: Vec<&str> = text.lines().collect();
    if lines.len() <= 1 {
        return None;
    }
    lines.sort();
    let mut sorted = lines.join(line_ending);
    if text.ends_with('\n') {
        sorted.push_str(line_ending);
    }
    (sorted != text).then_some(sorted)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dedent_takes_a_tab_or_a_level_of_spaces() {
        assert_eq!(dedent_len(b"\tx", 4), 1);
        assert_eq!(dedent_len(b"      x", 4), 4);
        assert_eq!(dedent_len(b"  x", 4), 2);
        assert_eq!(dedent_len(b"x", 4), 0);
    }

    #[test]
    fn backspace_in_indentation_takes_a_level() {
        assert_eq!(backspace_dedent_len(b"      ", 4), Some(4));
        assert_eq!(backspace_dedent_len(b"  \t", 4), Some(1));
        assert_eq!(backspace_dedent_len(b"  x", 4), None);
        assert_eq!(backspace_dedent_len(b"", 4), None);
    }

    #[test]
    fn toggle_comment_comments_unless_all_are() {
        let t = toggle_comment("// ", &[b"a\n", b"  // b\n"]);
        assert!(!t.uncomment);
        assert_eq!(t.patches.len(), 2);
        assert_eq!(t.patches[1].insert, "// ");
        let t = toggle_comment("// ", &[b"// a\n", b"  //b\n"]);
        assert!(t.uncomment);
        assert_eq!((t.patches[0].at, t.patches[0].delete), (0, 3));
        assert_eq!((t.patches[1].at, t.patches[1].delete), (2, 2));
    }

    #[test]
    fn sort_lines_keeps_the_final_break() {
        assert_eq!(sort_lines("b\na\n", "\n").as_deref(), Some("a\nb\n"));
        assert_eq!(sort_lines("a\nb", "\n"), None);
        assert_eq!(sort_lines("a", "\n"), None);
    }
}
