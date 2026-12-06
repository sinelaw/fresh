//! Word boundaries and word motions over text.
//!
//! Each motion works on a window of text around the position it starts
//! from (the editor reads its buffer's, the web client its held text's) and
//! answers an offset into that window. The editor's `Buffer` wrappers
//! (fresh-editor-core `primitives::word_navigation`) read the window and map
//! the answer back to a buffer position.

use crate::grapheme::{next_grapheme_boundary, prev_grapheme_boundary, snap_to_grapheme_boundary};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CharClass {
    Word,
    Whitespace,
    Punctuation,
}

fn get_grapheme_class(g: &str) -> CharClass {
    if g.chars().any(|c| c.is_alphanumeric() || c == '_') {
        CharClass::Word
    } else if g.chars().all(|c| c.is_whitespace()) {
        CharClass::Whitespace
    } else {
        CharClass::Punctuation
    }
}

/// Whether `c` is a word character as the regex `\w` (and so `\b`) counts
/// them: any Unicode letter, mark, digit or connector punctuation.
pub fn is_unicode_word_char(c: char) -> bool {
    regex_syntax::is_word_character(c)
}

/// Whether the grapheme starting at byte 0 of `text` is a word character
/// (alphanumeric or `_`); false for no text.
pub fn starts_with_word_char(text: &str) -> bool {
    let next = next_grapheme_boundary(text, 0);
    next > 0 && get_grapheme_class(&text[..next]) == CharClass::Word
}

// ============================================================================
// Core string word navigation (shared by prompts and text fields)
// ============================================================================
//
// These functions contain the pure logic for finding word boundaries in a
// `&str`. Words are made of whole grapheme clusters, classified with
// [`is_unicode_word_char`], so accented, decomposed, Greek, CJK, ... text
// behaves the same as ASCII and results always land on grapheme boundaries.

/// Whether the grapheme cluster `g` belongs to a word.
fn is_word_grapheme(g: &str) -> bool {
    g.chars().any(is_unicode_word_char)
}

/// The grapheme ending at `pos`, if any, with its start offset.
fn grapheme_before(text: &str, pos: usize) -> Option<(usize, &str)> {
    (pos > 0).then(|| {
        let start = prev_grapheme_boundary(text, pos);
        (start, &text[start..pos])
    })
}

/// The grapheme starting at `pos`, if any, with its end offset.
fn grapheme_after(text: &str, pos: usize) -> Option<(usize, &str)> {
    (pos < text.len()).then(|| {
        let end = next_grapheme_boundary(text, pos);
        (end, &text[pos..end])
    })
}

/// Clamp `pos` to the text and snap it back to a grapheme boundary.
fn snap_pos(text: &str, pos: usize) -> usize {
    snap_to_grapheme_boundary(text, pos.min(text.len()))
}

/// Find the start of the word at or before `pos` in `text`.
///
/// # Returns
/// Position of the word start (always <= pos)
pub fn find_word_start_str(text: &str, pos: usize) -> usize {
    let mut new_pos = snap_pos(text, pos);

    // If we're at the end or on a non-word grapheme, step left once
    let on_word = grapheme_after(text, new_pos).is_some_and(|(_, g)| is_word_grapheme(g));
    if !on_word {
        if let Some((start, _)) = grapheme_before(text, new_pos) {
            new_pos = start;
        }
    }

    // Scan left while the preceding grapheme is a word grapheme
    while let Some((start, g)) = grapheme_before(text, new_pos) {
        if !is_word_grapheme(g) {
            break;
        }
        new_pos = start;
    }

    new_pos
}

/// Find the end of the word at or after `pos` in `text`.
///
/// # Returns
/// Position of the word end (always >= pos)
pub fn find_word_end_str(text: &str, pos: usize) -> usize {
    let mut new_pos = snap_pos(text, pos);

    // Skip to the start of the next word if we're on a non-word grapheme
    while let Some((end, g)) = grapheme_after(text, new_pos) {
        if is_word_grapheme(g) {
            break;
        }
        new_pos = end;
    }

    // Find the end of the word
    while let Some((end, g)) = grapheme_after(text, new_pos) {
        if !is_word_grapheme(g) {
            break;
        }
        new_pos = end;
    }

    new_pos
}

/// Start of the previous word: skip non-word graphemes before `pos`, then the
/// word graphemes before those (the Ctrl+Left motion).
pub fn find_prev_word_start_str(text: &str, pos: usize) -> usize {
    let mut new_pos = snap_pos(text, pos);

    while let Some((start, g)) = grapheme_before(text, new_pos) {
        if is_word_grapheme(g) {
            break;
        }
        new_pos = start;
    }
    while let Some((start, g)) = grapheme_before(text, new_pos) {
        if !is_word_grapheme(g) {
            break;
        }
        new_pos = start;
    }

    new_pos
}

/// Start of the next word: skip the word graphemes at `pos`, then the
/// non-word graphemes after them (the Ctrl+Right motion).
pub fn find_next_word_start_str(text: &str, pos: usize) -> usize {
    let mut new_pos = snap_pos(text, pos);

    while let Some((end, g)) = grapheme_after(text, new_pos) {
        if !is_word_grapheme(g) {
            break;
        }
        new_pos = end;
    }
    while let Some((end, g)) = grapheme_after(text, new_pos) {
        if is_word_grapheme(g) {
            break;
        }
        new_pos = end;
    }

    new_pos
}

// ============================================================================
// Motions over a window (the editor's Ctrl+arrows, word end, vi's `e`)
// ============================================================================

/// The completion word before the end of `before` (a window ending at the
/// cursor): its start in `before`. It stops at delimiters like `.` and
/// `::` rather than taking them in.
pub fn completion_word_start_in(before: &str) -> usize {
    let mut idx = before.len();
    while let Some((prev, g)) = grapheme_before(before, idx) {
        if !is_word_grapheme(g) {
            break;
        }
        idx = prev;
    }
    idx
}

/// The start of the word at or before byte `offset` of `text` (a window
/// around the position): its offset in `text`. At the end, or on a
/// character that is not a word's, it looks from the character before.
pub fn word_start_in(text: &str, offset: usize) -> usize {
    let mut current_idx = offset;

    // If we're at the end or at a non-word character, step left once
    let is_non_word = current_idx >= text.len() || {
        let next = next_grapheme_boundary(text, current_idx);
        get_grapheme_class(&text[current_idx..next]) != CharClass::Word
    };
    if is_non_word && current_idx > 0 {
        current_idx = prev_grapheme_boundary(text, current_idx);
    }

    // Scan left while we're on word characters
    while current_idx > 0 {
        let prev = prev_grapheme_boundary(text, current_idx);
        if get_grapheme_class(&text[prev..current_idx]) == CharClass::Word {
            current_idx = prev;
        } else {
            break;
        }
    }
    current_idx
}

/// The end of the word at or after the start of `after` (a window starting
/// at the position): past what is not a word, then the word; its offset in
/// `after`.
pub fn word_end_in(after: &str) -> usize {
    let text = after;
    let mut current_idx = 0;

    // Skip non-word characters to find start of next word
    while current_idx < text.len() {
        let next = next_grapheme_boundary(text, current_idx);
        if get_grapheme_class(&text[current_idx..next]) != CharClass::Word {
            current_idx = next;
        } else {
            break;
        }
    }

    // Consume word characters
    while current_idx < text.len() {
        let next = next_grapheme_boundary(text, current_idx);
        if get_grapheme_class(&text[current_idx..next]) == CharClass::Word {
            current_idx = next;
        } else {
            break;
        }
    }

    current_idx
}

/// Ctrl+Left from the end of `before` (a window ending at the position):
/// back over whitespace, then over the run of word characters or of
/// punctuation found there; its offset in `before`.
pub fn word_start_left_in(before: &str) -> usize {
    let text = before;
    let mut current_idx = text.len();

    // 1. Consume whitespace to the left
    while current_idx > 0 {
        let prev = prev_grapheme_boundary(text, current_idx);
        let g = &text[prev..current_idx];
        if get_grapheme_class(g) == CharClass::Whitespace {
            current_idx = prev;
        } else {
            break;
        }
    }

    if current_idx == 0 {
        // Everything back to the window's start was whitespace (a run
        // longer than the window is rare): the window's start.
        return 0;
    }

    // 2. Identify class of the token we hit
    let prev = prev_grapheme_boundary(text, current_idx);
    let target_class = get_grapheme_class(&text[prev..current_idx]);

    // 3. Consume all characters of the same class
    while current_idx > 0 {
        let prev = prev_grapheme_boundary(text, current_idx);
        let g = &text[prev..current_idx];
        if get_grapheme_class(g) == target_class {
            current_idx = prev;
        } else {
            break;
        }
    }

    current_idx
}

/// Ctrl+Right's word end from the start of `after` (a window starting at
/// the position); its offset in `after`:
/// - From within a word: the end of the word
/// - From whitespace: past it, then to the end of the token after it (word
///   or punctuation)
/// - From punctuation: past all of it
pub fn word_end_right_in(after: &str) -> usize {
    let text = after;
    let mut current_idx = 0;
    if text.is_empty() {
        return 0;
    }

    // Look at the grapheme at current position
    let next_bound = next_grapheme_boundary(text, current_idx);
    let start_class = get_grapheme_class(&text[current_idx..next_bound]);

    match start_class {
        CharClass::Word => {
            // In a word: jump to end of current word
            while current_idx < text.len() {
                let next = next_grapheme_boundary(text, current_idx);
                let g = &text[current_idx..next];
                if get_grapheme_class(g) == CharClass::Word {
                    current_idx = next;
                } else {
                    break;
                }
            }
        }
        CharClass::Whitespace => {
            // On whitespace: skip whitespace, then consume next token
            while current_idx < text.len() {
                let next = next_grapheme_boundary(text, current_idx);
                let g = &text[current_idx..next];
                if get_grapheme_class(g) == CharClass::Whitespace {
                    current_idx = next;
                } else {
                    break;
                }
            }
            // Consume the token we landed on (word or punctuation)
            if current_idx < text.len() {
                let next = next_grapheme_boundary(text, current_idx);
                let landed_class = get_grapheme_class(&text[current_idx..next]);
                while current_idx < text.len() {
                    let next = next_grapheme_boundary(text, current_idx);
                    let g = &text[current_idx..next];
                    if get_grapheme_class(g) == landed_class {
                        current_idx = next;
                    } else {
                        break;
                    }
                }
            }
        }
        CharClass::Punctuation => {
            // On punctuation: consume all punctuation, then stop
            while current_idx < text.len() {
                let next = next_grapheme_boundary(text, current_idx);
                let g = &text[current_idx..next];
                if get_grapheme_class(g) == CharClass::Punctuation {
                    current_idx = next;
                } else {
                    break;
                }
            }
        }
    }

    current_idx
}

/// vi's `e` from the start of `after` (a window starting at the position):
/// onto the last character of the word, or of the next one when already on
/// a word's last; its offset in `after`.
///
/// - From 'h' in "hello world": lands on 'o' (offset 4)
/// - From 'o' in "hello world": lands on 'd' (offset 10)
/// - From space in "hello world": lands on 'd' (offset 10)
pub fn vi_word_end_in(after: &str) -> usize {
    let text = after;
    if text.is_empty() {
        return 0;
    }

    let mut idx = 0;

    // Step 1: advance past the current character (so 'e' at word-end moves forward)
    if text.len() > 1 {
        idx = next_grapheme_boundary(text, idx);
    }

    // Step 2: skip any whitespace
    while idx < text.len() {
        let next = next_grapheme_boundary(text, idx);
        let g = &text[idx..next];
        if get_grapheme_class(g) == CharClass::Whitespace {
            idx = next;
        } else {
            break;
        }
    }

    // Step 3: consume word/punctuation characters of the same class
    if idx < text.len() {
        let next = next_grapheme_boundary(text, idx);
        let target_class = get_grapheme_class(&text[idx..next]);
        while idx < text.len() {
            let next = next_grapheme_boundary(text, idx);
            if next >= text.len() {
                break;
            }
            let next_g = &text[next..next_grapheme_boundary(text, next).min(text.len())];
            if next_g.is_empty() {
                break;
            }
            if get_grapheme_class(next_g) == target_class {
                idx = next;
            } else {
                break;
            }
        }
    }

    idx
}

/// Ctrl+Right from the start of `after` (a window starting at the
/// position): from whitespace, past it; from a word or punctuation, past
/// its run and the whitespace after it; its offset in `after`.
pub fn word_start_right_in(after: &str) -> usize {
    let text = after;
    let mut current_idx = 0;
    if text.is_empty() {
        return 0;
    }

    // Look at the grapheme at current position
    let next_bound = next_grapheme_boundary(text, current_idx);
    let start_class = get_grapheme_class(&text[current_idx..next_bound]);

    // 1. If starting on whitespace, just consume it and stop
    if start_class == CharClass::Whitespace {
        while current_idx < text.len() {
            let next = next_grapheme_boundary(text, current_idx);
            let g = &text[current_idx..next];
            if get_grapheme_class(g) == CharClass::Whitespace {
                current_idx = next;
            } else {
                break;
            }
        }
        return current_idx;
    }

    // 2. Otherwise (Word or Punctuation), consume all characters of same class
    while current_idx < text.len() {
        let next = next_grapheme_boundary(text, current_idx);
        let g = &text[current_idx..next];
        if get_grapheme_class(g) == start_class {
            current_idx = next;
        } else {
            break;
        }
    }

    // 3. Then consume subsequent whitespace to land at start of next token
    while current_idx < text.len() {
        let next = next_grapheme_boundary(text, current_idx);
        let g = &text[current_idx..next];
        if get_grapheme_class(g) == CharClass::Whitespace {
            current_idx = next;
        } else {
            break;
        }
    }

    current_idx
}

/// The longest stretch, either side of a cursor, [`word_around`] takes as
/// one word.
pub const MAX_WORD: usize = 1000;

/// The word under a cursor that has `before` behind it and `after` ahead
/// of it (windows of the text, each at least [`MAX_WORD`] bytes and a
/// character long where the text is): how far it reaches back and on, in
/// bytes; `None` when the cursor is not on a word character (nor, with
/// nothing ahead, just after one). A word is a run of Unicode word
/// characters as the regex `\w` counts them ([`is_unicode_word_char`]), so
/// `caf` is not a word inside `café`. The occurrence highlight's word.
pub fn word_around(before: &str, after: &str) -> Option<(usize, usize)> {
    let on_word = match after.chars().next() {
        Some(c) => is_unicode_word_char(c),
        None => before.chars().next_back().is_some_and(is_unicode_word_char),
    };
    if !on_word {
        return None;
    }
    // Out from the cursor a character at a time, as far as a long word can
    // be; a character that is no word's (U+FFFD for an invalid byte) ends it.
    let mut back = 0;
    for c in before.chars().rev() {
        if !is_unicode_word_char(c) || back >= MAX_WORD {
            break;
        }
        back += c.len_utf8();
    }
    let mut on = 0;
    for c in after.chars() {
        if !is_unicode_word_char(c) || on >= MAX_WORD {
            break;
        }
        on += c.len_utf8();
    }
    (back + on > 0).then_some((back, on))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn word_around_the_cursor() {
        assert_eq!(word_around("hel", "lo world"), Some((3, 2)));
        assert_eq!(word_around("hello", ""), Some((5, 0)));
        assert_eq!(word_around("hello", " world"), None);
        assert_eq!(word_around("caf", "é!"), Some((3, 2)));
    }

    #[test]
    fn window_motions() {
        let t = "hello world test";
        assert_eq!(word_start_left_in(&t[..6]), 0);
        assert_eq!(word_start_left_in(&t[..12]), 6);
        assert_eq!(word_start_right_in(t), 6);
        assert_eq!(word_end_right_in(t), 5);
        assert_eq!(word_end_right_in(&t[5..]), 6);
        assert_eq!(vi_word_end_in(t), 4);
        assert_eq!(word_end_in(&t[3..]), 2);
        assert_eq!(word_start_in(t, 8), 6);
        assert_eq!(completion_word_start_in("args.som"), 5);
    }
}
