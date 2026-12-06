//! The editor's indentation for a new line where no tree-sitter grammar
//! decides: the language-agnostic bracket/colon heuristics, the line's own
//! indent, and the prose rule for text with no language. The editor runs
//! them over its buffer (`fresh_editor_core::primitives::indent`), the web
//! client over the text it holds (through its WebAssembly module).

use crate::indent_rules::IndentRules;
use crate::indent_text::IndentText;
use crate::line_edit::{indent_to_string, is_bracket_pair};

/// The heuristic indentation tiers (see the module documentation).
pub struct HeuristicIndent;

impl HeuristicIndent {
    /// Indent for a language with neither a bundled tree-sitter grammar nor
    /// regex indent rules (e.g. Rust under a plugin grammar): pattern
    /// matching, then the current line's indent.
    pub fn calculate_indent_no_grammar(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> usize {
        // See `calculate_indent` for the rationale (#1425).
        if let Some(indent) = Self::indent_for_cursor_in_leading_ws(buffer, position, tab_size) {
            return indent;
        }
        Self::pattern_indent_or_current_line(buffer, position, tab_size)
    }

    /// Indent for a buffer with no language at all: as
    /// `calculate_indent_no_grammar`, except that a blank line keeps the
    /// cursor's column (#3165) — in prose a blank line ends a block, so the
    /// previous block's indent must not be copied. Not applied to code,
    /// where a blank line inside an unclosed block keeps the block's indent.
    pub fn calculate_indent_no_language(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> usize {
        if let Some((column, _)) = Self::leading_whitespace_column(buffer, position, tab_size) {
            return column;
        }
        Self::pattern_indent_or_current_line(buffer, position, tab_size)
    }

    pub fn pattern_indent_or_current_line(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> usize {
        // Pattern-based indent (for incomplete syntax)
        if let Some(indent) = Self::calculate_indent_pattern(buffer, position, tab_size) {
            return indent;
        }

        // Final fallback: copy current line's indent
        Self::get_current_line_indent(buffer, position, tab_size)
    }

    /// If `position` is inside (or at the boundary of) the leading whitespace
    /// of a line that has non-whitespace content, return the cursor's column
    /// measured in indent units.
    ///
    /// At such a position, pressing Enter splits the line before (or in the
    /// middle of) the existing leading whitespace. To preserve the existing
    /// content's column on the new line below, the auto-indent inserted
    /// between the new `\n` and the remainder of the line must equal the
    /// cursor's column. Concretely:
    ///
    /// - cursor at col 0 of `unindented line`     → 0 (no displacement)
    /// - cursor at col 0 of `    indented_target` → 0 (the 4 spaces ride
    ///   over with the content untouched)
    /// - cursor at col 2 of `    indented_target` → 2 (line A keeps 2
    ///   spaces; 2 more spaces remain in front of `indented_target`)
    /// - cursor at col 4 of `    foo()` (just before `f`) → 4
    ///
    /// The rule is language-agnostic — it does not look at what character
    /// starts the content (word, `}`, `end`, `</tag>`, `fi`, …) — and it
    /// matches the behaviour of VS Code, Sublime Text, and similar editors.
    /// Returns `None` when the cursor is past any non-whitespace character on
    /// the line, or when the line has no content (empty / whitespace-only);
    /// in those cases the regular smart-indent logic takes over.
    pub fn indent_for_cursor_in_leading_ws(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> Option<usize> {
        Self::leading_whitespace_column(buffer, position, tab_size)
            .filter(|&(_, content_follows)| content_follows)
            .map(|(column, _)| column)
    }

    /// If only whitespace precedes `position` on its line: the cursor's
    /// column in indent units (space 1, tab `tab_size`) and whether content
    /// follows on the line. `None` when the cursor is past content.
    pub fn leading_whitespace_column(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> Option<(usize, bool)> {
        // Find start of the current line.
        let mut line_start = position;
        while line_start > 0 {
            if Self::byte_at(buffer, line_start.saturating_sub(1)) == Some(b'\n') {
                break;
            }
            line_start = line_start.saturating_sub(1);
        }

        // Verify everything from line_start to position is whitespace and
        // accumulate the cursor's column in indent units.
        let mut column = 0;
        let mut pos = line_start;
        while pos < position {
            match Self::byte_at(buffer, pos) {
                Some(b' ') => column += 1,
                Some(b'\t') => column += tab_size,
                Some(b'\r') => {}
                _ => return None, // cursor is past content on this line
            }
            pos += 1;
        }

        let mut pos = position;
        let content_follows = loop {
            match Self::byte_at(buffer, pos) {
                Some(b' ') | Some(b'\t') | Some(b'\r') => pos += 1,
                Some(b'\n') | None => break false,
                Some(_) => break true,
            }
        };
        Some((column, content_follows))
    }

    /// Indent (in columns) of the first non-empty line at or after
    /// `position`, but only if its first non-whitespace character is *not*
    /// a closing delimiter (`}`, `]`, `)`).
    ///
    /// Used by `calculate_indent_pattern` to decide whether the empty
    /// line under the cursor sits inside a still-open block (ignore the
    /// next line — it's the block's closer) or between two siblings (use
    /// the next line's indent if it's smaller). Returns `None` when the
    /// cursor is at end-of-buffer with no following content, so callers
    /// fall back to the previous-line indent.
    pub fn next_non_empty_line_indent_unless_closer(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> Option<usize> {
        let mut pos = position;
        let buf_len = buffer.len();
        while pos < buf_len {
            // Skip over the current empty/whitespace-only line. Stop at
            // the byte after the next `\n`.
            let mut line_indent = 0usize;
            let mut line_pos = pos;
            let mut first_content: Option<u8> = None;
            while line_pos < buf_len {
                match Self::byte_at(buffer, line_pos) {
                    Some(b'\n') => break,
                    Some(b' ') if first_content.is_none() => line_indent += 1,
                    Some(b'\t') if first_content.is_none() => line_indent += tab_size,
                    Some(b'\r') => {}
                    Some(b) => {
                        if first_content.is_none() {
                            first_content = Some(b);
                        }
                    }
                    None => break,
                }
                line_pos += 1;
            }

            if let Some(first) = first_content {
                if matches!(first, b'}' | b']' | b')') {
                    return None;
                }
                return Some(line_indent);
            }

            // Whitespace-only line — advance past the trailing `\n` and
            // keep scanning.
            if line_pos >= buf_len {
                return None;
            }
            pos = line_pos + 1;
        }
        None
    }

    /// Calculate dedent using pattern matching (fallback for incomplete syntax)
    ///
    /// This is the **primary dedent algorithm** used during typing, since tree-sitter
    /// cannot handle incomplete syntax.
    ///
    /// # Algorithm: Nesting Depth Tracking
    ///
    /// Scans backwards line by line, tracking nesting depth to skip over already-matched
    /// delimiter pairs. This ensures we find the **matching** opening delimiter, not just
    /// any opening delimiter.
    ///
    /// ## Depth Counter Logic
    /// - **Closing delimiter** (`}`, `]`, `)`) → increment depth
    ///   - Reason: We need to skip its matching opening delimiter
    /// - **Opening delimiter** (`{`, `[`, `(`) → check depth:
    ///   - If depth > 0: decrement and continue (this open is matched)
    ///   - If depth == 0: **found it!** This is the unmatched opening we're looking for
    ///
    /// ## Example Walkthrough
    /// ```text
    /// if (1) {           // ← target: we want to find this
    ///     if (2) {
    ///         hi
    ///     }              // matched pair
    ///     more
    ///     <cursor>       // typing } here
    /// ```
    ///
    /// Search backwards:
    /// 1. Line "    more" → not a delimiter, continue
    /// 2. Line "    }" → closing delimiter, depth = 1 (skip next opening)
    /// 3. Line "        hi" → not a delimiter, continue
    /// 4. Line "    if (2) {" → opening delimiter, but depth = 1, so decrement to 0, continue
    /// 5. Line "if (1) {" → opening delimiter, depth = 0, **match found!** Return indent = 0
    ///
    /// # Language Agnostic
    /// Works for any language using C-style delimiters: { } [ ] ( )
    pub fn calculate_dedent_pattern(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> Option<usize> {
        let mut depth = 0;
        let mut search_pos = position;

        while search_pos > 0 {
            // Find start of line
            let mut line_start = search_pos;
            while line_start > 0 {
                if Self::byte_at(buffer, line_start.saturating_sub(1)) == Some(b'\n') {
                    break;
                }
                line_start = line_start.saturating_sub(1);
            }

            // Get line content
            let line_bytes = buffer.slice_bytes(line_start..search_pos + 1);
            let last_non_ws = line_bytes
                .iter()
                .rev()
                .find(|&&b| b != b' ' && b != b'\t' && b != b'\r' && b != b'\n');

            if let Some(&last_char) = last_non_ws {
                // Calculate this line's indentation (count leading spaces/tabs)
                let mut line_indent = 0;
                let mut pos = line_start;
                while pos < search_pos {
                    match Self::byte_at(buffer, pos) {
                        Some(b' ') => line_indent += 1,
                        Some(b'\t') => line_indent += tab_size,
                        Some(b'\n') => break,
                        Some(_) => break, // Hit non-whitespace
                        None => break,
                    }
                    pos += 1;
                }

                // Apply nesting depth tracking based on last character
                match last_char {
                    // Closing delimiter: increment depth to skip its matching opening
                    b'}' | b']' | b')' => {
                        depth += 1;
                        tracing::debug!(
                            "Pattern dedent: found closing '{}', depth now {}",
                            last_char as char,
                            depth
                        );
                    }

                    // Opening delimiter: check if it's matched or unmatched
                    b'{' | b'[' | b'(' => {
                        if depth > 0 {
                            // Already matched by a closing delimiter we saw earlier
                            depth -= 1;
                            tracing::debug!(
                                "Pattern dedent: skipping matched '{}' (depth {}→{})",
                                last_char as char,
                                depth + 1,
                                depth
                            );
                        } else {
                            // Unmatched! This is the opening delimiter we're closing
                            tracing::debug!(
                                "Pattern dedent: found unmatched '{}' at indent {}",
                                last_char as char,
                                line_indent
                            );
                            return Some(line_indent);
                        }
                    }

                    // Content line: continue searching
                    _ => {
                        tracing::debug!(
                            "Pattern dedent: line ends with '{}', continuing",
                            last_char as char
                        );
                    }
                }
            }

            // Move to previous line
            if line_start == 0 {
                break;
            }
            search_pos = line_start.saturating_sub(1);
        }

        // No matching opening delimiter found - dedent to column 0
        Some(0)
    }

    /// Calculate indent using simple byte-level pattern matching.
    ///
    /// # Scope
    ///
    /// This function is the heuristic used:
    ///
    /// 1. By `calculate_indent_no_grammar` (a language without a bundled
    ///    grammar or regex rules) and `calculate_indent_no_language` (no
    ///    language at all; never reaches the empty-line branch below, see
    ///    #3165). Without an AST there is nothing better to do.
    /// 2. By `calculate_indent` **only** for tree-sitter-backed C-family
    ///    languages (Rust, JS/TS, C/C++, Java, Go, Python, JSON, HTML, CSS,
    ///    PHP, C#, Odin) when tree-sitter cannot decide — typically because
    ///    the parsed window contains incomplete syntax (e.g. user just typed
    ///    `{` and has not yet typed the matching `}`).
    ///
    /// It is **not** consulted for keyword-delimited languages (Lua, Ruby,
    /// Bash, Pascal). For those, layering this byte heuristic on top of
    /// tree-sitter would produce wrong answers — most notably treating `(` as
    /// an indent trigger when in those languages `(` opens a function call,
    /// not a block.
    ///
    /// # C-family bias (intentional)
    ///
    /// The triggers `{`, `[`, `(`, `:` are baked in. Without a grammar there
    /// is nothing better to do — these are the most common delimiters across
    /// programming and structured-text formats. They line up with C-family
    /// languages' own block openers, which is why we still use this as a
    /// last-resort fallback for those. They are wrong for keyword-delimited
    /// languages, which is why `calculate_indent` suppresses this path for
    /// Lua/Ruby/Bash/Pascal. See issue #1425 and PR #1819.
    pub fn calculate_indent_pattern(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> Option<usize> {
        if position == 0 {
            return None;
        }

        // Find start of the line we're currently on (before pressing Enter)
        let mut line_start = position;
        while line_start > 0 {
            if Self::byte_at(buffer, line_start.saturating_sub(1)) == Some(b'\n') {
                break;
            }
            line_start = line_start.saturating_sub(1);
        }

        // Get the content of the current line (the one we're leaving)
        let line_bytes = buffer.slice_bytes(line_start..position);

        // Find the last non-whitespace character on current line
        let last_non_whitespace = line_bytes
            .iter()
            .rev()
            .find(|&&b| b != b' ' && b != b'\t' && b != b'\r');

        // Check if current line is empty (only whitespace)
        let current_line_is_empty = last_non_whitespace.is_none();

        // Hybrid heuristic: find previous non-empty line for reference
        let reference_indent = if !current_line_is_empty {
            // Current line has content - use its indent as reference
            Self::get_current_line_indent(buffer, position, tab_size)
        } else {
            // Current line is empty - find previous non-empty line and check for indent triggers
            let mut search_pos = if line_start > 0 {
                line_start - 1 // Position of \n before current line
            } else {
                0
            };

            let mut found_reference_indent = 0;
            while search_pos > 0 {
                // Find start of line
                let mut ref_line_start = search_pos;
                while ref_line_start > 0 {
                    if Self::byte_at(buffer, ref_line_start.saturating_sub(1)) == Some(b'\n') {
                        break;
                    }
                    ref_line_start = ref_line_start.saturating_sub(1);
                }

                // Check if this line has non-whitespace content
                let ref_line_bytes = buffer.slice_bytes(ref_line_start..search_pos + 1);
                let ref_last_non_ws = ref_line_bytes
                    .iter()
                    .rev()
                    .find(|&&b| b != b' ' && b != b'\t' && b != b'\r' && b != b'\n');

                if ref_last_non_ws.is_some() {
                    // Found a non-empty reference line - calculate its indent
                    let mut line_indent = 0;
                    let mut pos = ref_line_start;
                    while pos <= search_pos {
                        let byte_opt = Self::byte_at(buffer, pos);
                        match byte_opt {
                            Some(b' ') => line_indent += 1,
                            Some(b'\t') => line_indent += tab_size,
                            Some(b'\n') => break,
                            Some(_) => break, // Hit non-whitespace, done counting indent
                            None => break,
                        }
                        pos += 1;
                    }

                    found_reference_indent = line_indent;

                    // Check if reference line ends with indent trigger
                    if let Some(&last_char) = ref_last_non_ws {
                        match last_char {
                            b'{' | b'[' | b'(' => {
                                tracing::debug!(
                                    "Pattern match: reference line ends with '{}'",
                                    last_char as char
                                );
                                return Some(found_reference_indent + tab_size);
                            }
                            b':' => {
                                tracing::debug!("Pattern match: reference line ends with colon");
                                return Some(found_reference_indent + tab_size);
                            }
                            _ => {}
                        }
                    }
                    break;
                }

                // Move to previous line
                if ref_line_start == 0 {
                    break;
                }
                search_pos = ref_line_start.saturating_sub(1);
            }

            // Forward look-ahead: if the next non-empty line is at a
            // strictly smaller indent and does not begin with a closing
            // delimiter (`}`, `]`, `)`), the surrounding block has already
            // been exited — honour that smaller indent rather than pulling
            // the deeper previous indent onto the new line. Closing
            // delimiters are excluded so that the common
            //
            //     fn main() {
            //         let x = 1;
            //         <cursor on empty line>
            //     }
            //
            // case still indents to 4: `}` is the block's closer, not a
            // sibling at column 0. See issue #1425 (corner case reported
            // after the original fix shipped).
            if let Some(next_indent) =
                Self::next_non_empty_line_indent_unless_closer(buffer, position, tab_size)
            {
                if next_indent < found_reference_indent {
                    found_reference_indent = next_indent;
                }
            }

            // Return the reference indent we found (or 0 if no non-empty line was found)
            found_reference_indent
        };

        // Inside a parenthesis or square bracket opened earlier on this line,
        // split before its closer (`foo(a,│)`): the line opened a group, as
        // when it ends with the opener (#3798).
        if !current_line_is_empty
            && Self::splits_list_pair(&line_bytes, Self::byte_at(buffer, position))
        {
            return Some(reference_indent + tab_size);
        }

        // If current line ends with indent trigger, add to reference
        if let Some(&last_char) = last_non_whitespace {
            tracing::debug!("Pattern match: last char = '{}'", last_char as char);
            match last_char {
                b'{' | b'[' | b'(' => {
                    // Opening braces/brackets/parens: increase indent
                    tracing::debug!("Pattern match: found opening brace/bracket at end of line");
                    return Some(reference_indent + tab_size);
                }
                b':' => {
                    // Colon (for Python, YAML, etc.): increase indent
                    tracing::debug!("Pattern match: found colon at end of line");
                    return Some(reference_indent + tab_size);
                }
                _ => {
                    tracing::debug!("Pattern match: no indent trigger found");
                }
            }
        }

        // Current line is empty and has no indent trigger - use reference indent
        Some(reference_indent)
    }

    /// Whether `closer` closes a `(` or `[` that `line_before` (the line up
    /// to the cursor) leaves open: Enter splitting an argument or element
    /// list (`foo(a,│)`, #3798). Braces are blocks, not lists, and keep
    /// their own rules.
    pub fn splits_list_pair(line_before: &[u8], closer: Option<u8>) -> bool {
        use crate::indent_rules::{closing_bracket, unclosed_bracket};
        let Some(closer @ (b')' | b']')) = closer else {
            return false;
        };
        unclosed_bracket(&String::from_utf8_lossy(line_before)).map(closing_bracket)
            == Some(closer as char)
    }

    /// Get a single byte at a position
    pub fn byte_at(buffer: &dyn IndentText, pos: usize) -> Option<u8> {
        if pos >= buffer.len() {
            return None;
        }
        buffer.slice_bytes(pos..pos + 1).first().copied()
    }

    /// Get the indent of the current line (the line cursor is on)
    pub fn get_current_line_indent(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> usize {
        // Find start of current line
        let mut line_start = position;
        while line_start > 0 {
            if Self::byte_at(buffer, line_start.saturating_sub(1)) == Some(b'\n') {
                break;
            }
            line_start = line_start.saturating_sub(1);
        }

        // Count leading whitespace on current line
        let mut indent = 0;
        let mut pos = line_start;
        while pos < position {
            match Self::byte_at(buffer, pos) {
                Some(b' ') => indent += 1,
                Some(b'\t') => indent += tab_size,
                Some(_) => break, // Hit non-whitespace
                None => break,
            }
            pos += 1;
        }

        indent
    }

    /// Get the indent of the line containing the given position
    /// This is a public API used for bracket expansion
    pub fn get_line_indent_at_position(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> usize {
        // Find start of the line containing position
        let mut line_start = position;
        while line_start > 0 {
            if Self::byte_at(buffer, line_start.saturating_sub(1)) == Some(b'\n') {
                break;
            }
            line_start = line_start.saturating_sub(1);
        }

        // Find end of line or buffer
        let mut line_end = position;
        while line_end < buffer.len() {
            if Self::byte_at(buffer, line_end) == Some(b'\n') {
                break;
            }
            line_end += 1;
        }

        // Count leading whitespace on the line
        let mut indent = 0;
        let mut pos = line_start;
        while pos < line_end {
            match Self::byte_at(buffer, pos) {
                Some(b' ') => indent += 1,
                Some(b'\t') => indent += tab_size,
                Some(_) => break, // Hit non-whitespace
                None => break,
            }
            pos += 1;
        }

        indent
    }

    /// Get the indent of the previous line (line before cursor's line)
    #[cfg(test)]
    pub fn get_previous_line_indent(
        buffer: &dyn IndentText,
        position: usize,
        tab_size: usize,
    ) -> usize {
        // Find start of current line
        let mut line_start = position;
        while line_start > 0 {
            if Self::byte_at(buffer, line_start.saturating_sub(1)) == Some(b'\n') {
                break;
            }
            line_start = line_start.saturating_sub(1);
        }

        // Find start of previous line
        if line_start == 0 {
            return 0;
        }

        let mut prev_line_start = line_start - 1;
        while prev_line_start > 0 {
            if Self::byte_at(buffer, prev_line_start.saturating_sub(1)) == Some(b'\n') {
                break;
            }
            prev_line_start = prev_line_start.saturating_sub(1);
        }

        // Count leading whitespace on previous line
        let mut indent = 0;
        let mut pos = prev_line_start;
        while pos < line_start - 1 {
            match Self::byte_at(buffer, pos) {
                Some(b' ') => indent += 1,
                Some(b'\t') => indent += tab_size,
                Some(_) => break, // Hit non-whitespace
                None => break,
            }
            pos += 1;
        }

        indent
    }
}

/// The indent for a new line split at `position` by the tiers below
/// tree-sitter: `rules` (a language's regex rules, reading only bytes
/// `is_code` says are code), else the language-agnostic heuristic for code
/// (`code`), or the prose one for plain text or no language (#3165).
pub fn indent_without_grammar(
    text: &dyn IndentText,
    position: usize,
    tab_size: usize,
    rules: Option<&IndentRules>,
    code: bool,
    is_code: impl Fn(usize) -> bool,
) -> usize {
    match rules {
        Some(rules) => rules.calculate_indent(text, position, tab_size, is_code),
        None if code => HeuristicIndent::calculate_indent_no_grammar(text, position, tab_size),
        None => HeuristicIndent::calculate_indent_no_language(text, position, tab_size),
    }
}

/// What Enter inserts at a position: `text`, with the caret `caret` bytes
/// into it.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
pub struct NewLine {
    pub text: String,
    pub caret: usize,
}

/// What Enter inserts at `position` of `text`: a line break (`line_ending`),
/// then, with auto-indent (`indent`: the new line's indent width), that
/// indent; and when the caret was between a bracket pair (`{|}`), or splits
/// a `(`/`[` list opened earlier on the line that the new line is indented
/// past (`foo(a,|)`, #3798), with auto-close on, a second line at the
/// opener's line's indent for the closer, the caret left on the first.
pub fn new_line(
    text: &dyn IndentText,
    position: usize,
    line_ending: &str,
    indent: Option<usize>,
    use_tabs: bool,
    tab_size: usize,
    auto_close: bool,
) -> NewLine {
    // A line longer than this is not one anyone splits with Enter expecting
    // its brackets matched; bounding the scan keeps Enter cheap on it.
    const MAX_SCAN: usize = 4096;
    let mut out = line_ending.to_string();
    let Some(width) = indent else {
        let caret = out.len();
        return NewLine { text: out, caret };
    };
    let after = text
        .slice_bytes(position..(position + 1).min(text.len()))
        .first()
        .copied();
    let bracket_expansion = auto_close
        && position > 0
        && is_bracket_pair(
            text.slice_bytes(position - 1..position).first().copied(),
            after,
        );
    let split_pair = auto_close && !bracket_expansion && {
        let bytes = text.slice_bytes(position.saturating_sub(MAX_SCAN)..position);
        let line = match bytes.iter().rposition(|&b| b == b'\n') {
            Some(nl) => &bytes[nl + 1..],
            None => &bytes[..],
        };
        HeuristicIndent::splits_list_pair(line, after)
    };
    out.push_str(&indent_to_string(width, use_tabs, tab_size));
    let caret = out.len();
    let opener_indent =
        HeuristicIndent::get_line_indent_at_position(text, position.saturating_sub(1), tab_size);
    if bracket_expansion || (split_pair && width > opener_indent) {
        out.push_str(line_ending);
        out.push_str(&indent_to_string(opener_indent, use_tabs, tab_size));
    }
    NewLine { text: out, caret }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn text(s: &str) -> Vec<u8> {
        s.as_bytes().to_vec()
    }

    #[test]
    fn enter_between_braces_opens_a_line_for_the_closer() {
        let t = text("fn f() {}");
        let nl = new_line(&t, 8, "\n", Some(4), false, 4, true);
        assert_eq!(
            nl,
            NewLine {
                text: "\n    \n".into(),
                caret: 5
            }
        );
        // Without auto-indent, a bare line break.
        let nl = new_line(&t, 8, "\n", None, false, 4, true);
        assert_eq!(
            nl,
            NewLine {
                text: "\n".into(),
                caret: 1
            }
        );
    }

    #[test]
    fn enter_splitting_a_list_keeps_its_closer_at_the_opener() {
        let t = text("foo(a,)");
        let nl = new_line(&t, 6, "\n", Some(4), false, 4, true);
        assert_eq!(
            nl,
            NewLine {
                text: "\n    \n".into(),
                caret: 5
            }
        );
    }

    #[test]
    fn tiers_without_a_grammar() {
        let t = text("    if x {");
        assert_eq!(
            indent_without_grammar(&t, t.len(), 4, None, true, |_| true),
            8
        );
        let t = text("    prose\n\n");
        assert_eq!(
            indent_without_grammar(&t, t.len(), 4, None, false, |_| true),
            0
        );
    }

    #[test]
    fn test_current_and_previous_line_indent() {
        let buffer = text("fn main() {\n    let x = 1;");
        let tab_size = 4;

        // At end of buffer (end of line 2)
        let current_indent =
            HeuristicIndent::get_current_line_indent(&buffer, buffer.len(), tab_size);
        assert_eq!(current_indent, 4, "Current line (line 2) has 4 spaces");

        let prev_indent =
            HeuristicIndent::get_previous_line_indent(&buffer, buffer.len(), tab_size);
        assert_eq!(prev_indent, 0, "Previous line (line 1) has 0 spaces");
    }
}
