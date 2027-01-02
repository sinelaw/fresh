//! What the editor's line commands do to a line, as functions of its text:
//! the indentation one level is, how much a dedent or an indentation-aware
//! Backspace takes, the pairs Backspace and Enter treat as one, and how
//! Toggle Comment and Sort Lines rewrite lines. The editor reads the text
//! from its buffer and turns the answers into its edits; the web client's
//! WebAssembly module answers the same questions for the text it holds —
//! all but [`toggle_block_comment`], which the browser's bridge has no op
//! for yet, so Toggle Comment there still does nothing in a language whose
//! comments only come in pairs (#4061).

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

/// The indentation of the line `head` starts with, and the text after it,
/// or `None` for the text when the line is blank.
fn split_indentation(head: &str) -> (&str, Option<&str>) {
    let end = head
        .find(|c: char| !c.is_whitespace() || c == '\n' || c == '\r')
        .unwrap_or(head.len());
    let (indentation, rest) = head.split_at(end);
    // Whitespace all the way to `COMMENT_HEAD` is deep indentation, not a
    // blank last line.
    let blank = rest.starts_with(['\n', '\r']) || (rest.is_empty() && head.len() < COMMENT_HEAD);
    (indentation, (!blank).then_some(rest))
}

/// The whitespace `a` and `b` both start with, which is as wide in one as in
/// the other whatever a tab's width.
fn common_indentation<'a>(a: &'a str, b: &str) -> &'a str {
    let end = a
        .char_indices()
        .zip(b.chars())
        .find(|((_, x), y)| x != y)
        .map_or(a.len().min(b.len()), |((at, _), _)| at);
    &a[..end]
}

/// Toggle Comment over lines, each given by the text from its start (up to
/// [`COMMENT_HEAD`] bytes, the lines after it included where it is
/// shorter), with `prefix` (as [`comment_prefix`] writes it): when every
/// line starts (after its indentation) with the prefix, it comes off each,
/// with its space where it has one; else it goes in at the indentation the
/// lines share, one under the other. Blank lines neither count nor change,
/// unless there are no others.
pub fn toggle_comment(prefix: &str, heads: &[&[u8]]) -> CommentToggle {
    let trimmed = prefix.trim();
    let heads: Vec<_> = heads.iter().map(|h| String::from_utf8_lossy(h)).collect();
    let mut lines: Vec<(usize, &str, Option<&str>)> = heads
        .iter()
        .enumerate()
        .map(|(line, head)| {
            let (indentation, text) = split_indentation(head);
            (line, indentation, text)
        })
        .collect();
    if lines.iter().any(|(_, _, text)| text.is_some()) {
        lines.retain(|(_, _, text)| text.is_some());
    }
    let uncomment = lines
        .iter()
        .all(|(_, _, text)| text.is_some_and(|t| t.starts_with(trimmed)));
    // No deeper than the next toggle can still read the prefix.
    let deepest = COMMENT_HEAD.saturating_sub(prefix.len());
    let shared = lines
        .iter()
        .map(|&(_, indentation, _)| indentation)
        .reduce(|a, b| common_indentation(a, b))
        .map_or(0, |s| s.floor_char_boundary(deepest));
    let patches = lines
        .iter()
        .map(|&(line, indentation, text)| {
            if !uncomment {
                return LinePatch {
                    line,
                    at: shared,
                    delete: 0,
                    insert: prefix.to_string(),
                };
            }
            LinePatch {
                line,
                at: indentation.len(),
                delete: if text.is_some_and(|t| t.starts_with(prefix)) {
                    prefix.len()
                } else {
                    trimmed.len()
                },
                insert: String::new(),
            }
        })
        .collect();
    CommentToggle { uncomment, patches }
}

/// A language's block comment markers as Toggle Comment writes them: the
/// opening one with a space after it, the closing one with a space before
/// it.
fn block_comment_markers(start: &str, end: &str) -> (String, String) {
    let close = if end.starts_with(' ') {
        end.to_string()
    } else {
        format!(" {end}")
    };
    (comment_prefix(start), close)
}

/// One of the lines Toggle Comment's block-comment fallback was given.
///
/// Built by [`BlockLine::new`], which holds the caller to what the fields
/// mean: the head is the line's own first bytes and goes no further than
/// the line does, so the next line's bytes cannot be read as this one's.
#[derive(Debug, Clone, Copy)]
pub struct BlockLine<'a> {
    head: &'a [u8],
    tail: &'a [u8],
    len: usize,
}

/// What a toggle takes off a line that is wrapped already.
#[derive(Debug, Clone, Copy)]
struct Wrapping {
    /// Where the opening marker starts: after the line's indentation.
    at: usize,
    /// The opening marker's length, with its space where it has one.
    front: usize,
    /// The closing marker's length, at the line's end.
    back: usize,
}

/// One line, read once: everything the toggle needs from it.
#[derive(Debug, Clone, Copy)]
struct LineRead {
    /// Where this line's opening marker goes if it is to be wrapped.
    insert_at: usize,
    /// What comes off it if it is wrapped already.
    wrapped: Option<Wrapping>,
}

impl<'a> BlockLine<'a> {
    /// A line from its first bytes, its last bytes and its length without
    /// its line break.
    ///
    /// `head` and `tail` each hold up to [`COMMENT_HEAD`] bytes of the line
    /// (the same bytes where the line is shorter than that). `head` is kept
    /// no further than `len`, so a caller that handed in a longer slice
    /// cannot have the bytes past the line's end read as part of it.
    pub fn new(head: &'a [u8], tail: &'a [u8], len: usize) -> Self {
        BlockLine {
            head: &head[..head.len().min(len)],
            tail,
            len,
        }
    }

    /// The line's own text, as much of it as its head holds.
    fn text(&self) -> std::borrow::Cow<'a, str> {
        String::from_utf8_lossy(self.head)
    }
}

/// How many bytes of indentation `text` starts with, counting no more than
/// `cap` of them and stopping on a character boundary: where a line's
/// comment markers go, or already are.
///
/// The scan itself is [`crate::smart_home::first_non_whitespace_offset`],
/// which both smart-home paths already share; a line that is only
/// whitespace has no such offset, and its indentation is as much of it as
/// `cap` allows.
fn indentation(text: &str, cap: usize) -> usize {
    crate::smart_home::first_non_whitespace_offset(text, cap)
        .unwrap_or_else(|| text.floor_char_boundary(cap.min(text.len())))
}

/// Toggle Comment for a language whose comments only come in pairs, so it
/// has no prefix to put a line behind: CSS's `/* */`, HTML's `<!-- -->`.
/// Each line is wrapped in `start` and `end` (as `block_comment_markers`
/// writes them), after its indentation and at its end; when every line is
/// wrapped already, the markers come off each instead, with their space
/// where they have one. Wrapping a line at a time, rather than the lines
/// together, is what lets a few of them be unwrapped again on their own.
///
/// A line that is wrapped already is left alone when the others are being
/// wrapped. This is where the pair parts company with the line prefix,
/// deliberately (guideline 13): `// // x` is a comment either way, but
/// `/* /* x */ */` ends at the first `*/` and leaves a stray ` */` behind
/// as a parse error — in HTML, a visible `-->`. So a mixed selection is
/// brought up to wrapped rather than nested, and the next toggle takes all
/// of it off.
///
/// The cost is that the next toggle takes off a pair the user wrote too,
/// where the prefix path would have kept it: `// // x` goes back to `// x`,
/// but `/* x */` among newly wrapped lines comes back as `x`. Neither
/// reading is free, and this one is chosen because the file it leaves is
/// always valid: a stray `*/` breaks a stylesheet silently, where an
/// uncommented line is there to be seen.
pub fn toggle_block_comment(start: &str, end: &str, lines: &[BlockLine]) -> CommentToggle {
    let (open, close) = block_comment_markers(start, end);
    let (open_trimmed, close_trimmed) = (open.trim(), close.trim());
    // No deeper than the next toggle can still read the opening marker, as
    // it only reads a line's first [`COMMENT_HEAD`] bytes.
    let deepest = COMMENT_HEAD.saturating_sub(open.len());
    let reads: Vec<LineRead> = lines
        .iter()
        .map(|line| {
            // One decode of the line, for both questions it is asked.
            let text = line.text();
            let at = indentation(&text, usize::MAX);
            let rest = &text[at..];
            let front = if rest.starts_with(&open) {
                Some(open.len())
            } else if rest.starts_with(open_trimmed) {
                Some(open_trimmed.len())
            } else {
                None
            };
            let tail = String::from_utf8_lossy(line.tail);
            let back = if tail.ends_with(&close) {
                Some(close.len())
            } else if tail.ends_with(close_trimmed) {
                Some(close_trimmed.len())
            } else {
                None
            };
            let wrapped = front.zip(back).and_then(|(front, back)| {
                // Not wrapped when the two markers would be the same bytes,
                // as in a line that is only `/*/`.
                (at + front + back <= line.len).then_some(Wrapping { at, front, back })
            });
            LineRead {
                insert_at: indentation(&text, deepest),
                wrapped,
            }
        })
        .collect();
    let uncomment = reads.iter().all(|read| read.wrapped.is_some());
    let patches = reads
        .iter()
        .enumerate()
        .flat_map(|(line, read)| match read.wrapped {
            Some(Wrapping { at, front, back }) if uncomment => vec![
                LinePatch {
                    line,
                    at,
                    delete: front,
                    insert: String::new(),
                },
                LinePatch {
                    line,
                    at: lines[line].len - back,
                    delete: back,
                    insert: String::new(),
                },
            ],
            // Wrapped already, while others are not: left as it is.
            Some(_) => Vec::new(),
            None => vec![
                LinePatch {
                    line,
                    at: read.insert_at,
                    delete: 0,
                    insert: open.clone(),
                },
                LinePatch {
                    line,
                    at: lines[line].len,
                    delete: 0,
                    insert: close.clone(),
                },
            ],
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

    /// The lines as `toggle_block_comment` reads them, and what it does to
    /// them: each line's text in, the text out.
    fn block_toggle(start: &str, end: &str, lines: &[&str]) -> (bool, Vec<String>) {
        fn head(l: &str) -> &[u8] {
            &l.as_bytes()[..l.len().min(COMMENT_HEAD)]
        }
        fn tail(l: &str) -> &[u8] {
            &l.as_bytes()[l.len().saturating_sub(COMMENT_HEAD)..]
        }
        let given: Vec<BlockLine> = lines
            .iter()
            .map(|l| BlockLine::new(head(l), tail(l), l.len()))
            .collect();
        let toggle = toggle_block_comment(start, end, &given);
        let mut out: Vec<String> = lines.iter().map(|l| l.to_string()).collect();
        // The last patch first, so each lands where it was asked.
        for patch in toggle.patches.iter().rev() {
            let line = &mut out[patch.line];
            line.replace_range(patch.at..patch.at + patch.delete, &patch.insert);
        }
        (toggle.uncomment, out)
    }

    #[test]
    fn block_comment_wraps_each_line_after_its_indentation() {
        let (uncomment, out) = block_toggle("/*", "*/", &[".foo {", "    color: red;", "}"]);
        assert!(!uncomment);
        assert_eq!(out, ["/* .foo { */", "    /* color: red; */", "/* } */"]);
    }

    #[test]
    fn block_comment_comes_off_when_every_line_is_wrapped() {
        let (uncomment, out) = block_toggle(
            "/*",
            "*/",
            &["/* .foo { */", "    /* color: red; */", "/* } */"],
        );
        assert!(uncomment);
        assert_eq!(out, [".foo {", "    color: red;", "}"]);
    }

    #[test]
    fn block_comment_leaves_an_already_wrapped_line_alone() {
        let (uncomment, out) = block_toggle("/*", "*/", &["/* a */", "b"]);
        assert!(!uncomment, "one unwrapped line means none come off");
        assert_eq!(
            out,
            ["/* a */", "/* b */"],
            "the unwrapped line is brought up to the others rather than \
             nesting a pair that does not nest"
        );
        // And the next toggle, with every line wrapped, takes them all off.
        let back: Vec<&str> = out.iter().map(String::as_str).collect();
        let (uncomment, out) = block_toggle("/*", "*/", &back);
        assert!(uncomment);
        assert_eq!(out, ["a", "b"]);
    }

    /// `/* */` does not nest: wrapping a wrapped line would end the comment
    /// at the inner closing marker and leave the outer one stranded. In
    /// HTML the stray `-->` is drawn on the page. This is the case the
    /// line-prefix path has no reason to care about, since `// // x` is a
    /// comment whichever way it is read.
    #[test]
    fn block_comment_never_nests_a_pair_inside_itself() {
        let (_, out) = block_toggle(
            "/*",
            "*/",
            &[".foo {", "    /* size */", "    width: 1px;", "}"],
        );
        for line in &out {
            let opens = line.matches("/*").count();
            let closes = line.matches("*/").count();
            assert_eq!(
                (opens, closes),
                (1, 1),
                "{line:?} carries more than the one pair it can"
            );
        }
        assert_eq!(
            out,
            [
                "/* .foo { */",
                "    /* size */",
                "    /* width: 1px; */",
                "/* } */"
            ]
        );
    }

    #[test]
    fn block_comment_without_its_spaces_still_comes_off() {
        let (uncomment, out) = block_toggle("/*", "*/", &["/*a*/", "  /*b*/"]);
        assert!(uncomment);
        assert_eq!(out, ["a", "  b"]);
    }

    #[test]
    fn block_comment_twice_leaves_a_line_as_it_was() {
        let lines = [
            "",
            "    ",
            "a",
            "\ta",
            "  color: red;",
            "  trailing   ",
            "/*/",
            "*/",
            "/*",
            "héllo wörld",
            &" ".repeat(COMMENT_HEAD + 20),
            &format!("{}x", "y".repeat(COMMENT_HEAD * 3)),
        ];
        for markers in [("/*", "*/"), ("<!--", "-->"), ("(*", "*)")] {
            for line in &lines {
                let (on, commented) = block_toggle(markers.0, markers.1, &[line]);
                assert!(!on, "{line:?} with {markers:?} read as already commented");
                let (off, back) = block_toggle(markers.0, markers.1, &[commented[0].as_str()]);
                assert!(off, "{commented:?} not read as commented");
                assert_eq!(&back[0], line, "with {markers:?}");
            }
        }
    }

    #[test]
    fn block_comment_markers_get_one_space_each() {
        assert_eq!(
            block_comment_markers("/*", "*/"),
            ("/* ".to_string(), " */".to_string())
        );
        assert_eq!(
            block_comment_markers("/* ", " */"),
            ("/* ".to_string(), " */".to_string())
        );
    }

    #[test]
    fn toggle_comment_goes_in_at_the_shared_indentation() {
        let at = |heads: &[&[u8]]| -> Vec<usize> {
            let t = toggle_comment("# ", heads);
            assert!(!t.uncomment);
            t.patches.iter().map(|p| p.at).collect()
        };
        assert_eq!(at(&[b"        a\n", b"    b\n"]), [4, 4]);
        assert_eq!(at(&[b"\ta\n", b"\t\tb\n"]), [1, 1]);
        // A tab and spaces have no column in common but the first.
        assert_eq!(at(&[b"\ta\n", b"    b\n"]), [0, 0]);
    }

    #[test]
    fn toggle_comment_passes_over_blank_lines() {
        let lines = |heads: &[&[u8]]| -> (bool, Vec<(usize, usize)>) {
            let t = toggle_comment("# ", heads);
            (
                t.uncomment,
                t.patches.iter().map(|p| (p.line, p.at)).collect(),
            )
        };
        assert_eq!(
            lines(&[b"  a\n\n  b\n", b"\n  b\n", b"  b\n"]),
            (false, vec![(0, 2), (2, 2)])
        );
        assert_eq!(
            lines(&[b"  # a\n\nb", b"\nb"]),
            (true, vec![(0, 2)]),
            "a blank last line does not keep the others commented"
        );
        // On its own it is commented, before its line break.
        assert_eq!(lines(&[b"  \r\n"]), (false, vec![(0, 2)]));
    }

    #[test]
    fn toggle_comment_twice_leaves_deep_lines_as_they_were() {
        for depth in [0, 8, 12, 40, COMMENT_HEAD - 1, COMMENT_HEAD, 300] {
            let line = format!("{}x", " ".repeat(depth));
            let head = |s: &str| s.as_bytes()[..s.len().min(COMMENT_HEAD)].to_vec();
            let on = toggle_comment("// ", &[&head(&line)]);
            assert!(!on.uncomment, "depth {depth}");
            let mut commented = line.clone();
            commented.insert_str(on.patches[0].at, &on.patches[0].insert);
            let off = toggle_comment("// ", &[&head(&commented)]);
            assert!(off.uncomment, "depth {depth}");
            let LinePatch { at, delete, .. } = off.patches[0];
            commented.replace_range(at..at + delete, "");
            assert_eq!(commented, line);
        }
    }

    #[test]
    fn sort_lines_keeps_the_final_break() {
        assert_eq!(sort_lines("b\na\n", "\n").as_deref(), Some("a\nb\n"));
        assert_eq!(sort_lines("a\nb", "\n"), None);
        assert_eq!(sort_lines("a", "\n"), None);
    }
}
