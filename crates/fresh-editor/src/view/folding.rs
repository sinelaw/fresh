//! Folding range infrastructure
//!
//! Provides a marker-based system for tracking collapsed folding ranges.
//! Fold ranges are stored as byte markers so they auto-adjust on edits.

use crate::model::buffer::Buffer;
use fresh_markers::marker::{MarkerId, MarkerList};

/// A collapsed fold range tracked by markers.
#[derive(Debug, Clone)]
pub struct FoldRange {
    /// Marker at the first byte of the header line — the visible line that
    /// owns the fold. Recorded at creation rather than re-derived from
    /// `start_marker` on every query, so the fold keeps an identity for the
    /// line it was collapsed on and [`FoldManager::prune_orphaned`] can tell
    /// when that line is gone.
    header_marker: MarkerId,
    /// Marker at the first hidden byte (start of line after header)
    start_marker: MarkerId,
    /// Marker at the end of the hidden range (start of line after fold end)
    end_marker: MarkerId,
    /// Optional placeholder text for the folded range
    placeholder: Option<String>,
}

/// A resolved fold range with computed line/byte info.
#[derive(Debug, Clone)]
pub struct ResolvedFoldRange {
    /// Header line number (the visible line that owns the fold)
    pub header_line: usize,
    /// First hidden line number (header_line + 1)
    pub start_line: usize,
    /// Last hidden line number (inclusive)
    pub end_line: usize,
    /// Start byte of hidden range
    pub start_byte: usize,
    /// End byte of hidden range (exclusive)
    pub end_byte: usize,
    /// Line-start byte of the fold header
    pub header_byte: usize,
    /// Optional placeholder text
    pub placeholder: Option<String>,
}

/// Collapsed fold range represented by line numbers for persistence/cloning.
#[derive(Debug, Clone)]
pub struct CollapsedFoldLineRange {
    /// Header line number (visible line that owns the fold)
    pub header_line: usize,
    /// Last hidden line number (inclusive)
    pub end_line: usize,
    /// Optional placeholder text
    pub placeholder: Option<String>,
    /// Header line text at the time this snapshot was taken (used by
    /// session restore to detect stale line numbers, issue #1568).
    pub header_text: Option<String>,
}

/// A fold header's text as a snapshot records it (`header_text`): line
/// `header_line` without its line ending; none when there is no such line.
pub fn fold_header_text(buffer: &Buffer, header_line: usize) -> Option<String> {
    buffer.get_line(header_line).map(|bytes| {
        String::from_utf8_lossy(&bytes)
            .trim_end_matches('\n')
            .trim_end_matches('\r')
            .to_string()
    })
}

/// Whether the line starting at `line_start` has no non-whitespace content.
///
/// Shared by [`FoldManager::prune_orphaned`] and session restore, which
/// enforce the same invariant from opposite ends: a blank line never owns a
/// fold, whether it got there by an edit or by stale saved coordinates.
fn header_line_is_blank(buffer: &Buffer, line_start: usize) -> bool {
    // A line whose end is out of reach is far too long to be blank.
    let Some(line_end) = indent_folding::find_line_end_byte(buffer, line_start) else {
        return false;
    };
    let bytes = buffer.slice_bytes(line_start..line_end);
    indent_folding::slice_indent(&bytes, 1).1
}

/// Manages collapsed fold ranges for a buffer.
#[derive(Debug, Clone)]
pub struct FoldManager {
    ranges: Vec<FoldRange>,
}

impl FoldManager {
    /// Create a new empty fold manager.
    pub fn new() -> Self {
        Self { ranges: Vec::new() }
    }

    /// Returns true if there are no collapsed folds.
    pub fn is_empty(&self) -> bool {
        self.ranges.is_empty()
    }

    /// Add a collapsed fold range.
    ///
    /// The header is the line immediately before the hidden range — that is
    /// what every creation path (indent folding, LSP ranges, plugin
    /// `addFold`) means by a fold's header — and it is pinned with its own
    /// marker here so later edits can be told apart: one that merely moves
    /// the header keeps the fold, one that deletes it retires the fold (see
    /// [`Self::prune_orphaned`]).
    pub fn add(
        &mut self,
        buffer: &Buffer,
        marker_list: &mut MarkerList,
        start: usize,
        end: usize,
        placeholder: Option<String>,
    ) {
        if end <= start {
            return;
        }

        // Right gravity, like every `MarkerList::create` marker, except the
        // end: `end` is the first byte of the visible line after the fold,
        // and text typed there (or a line break opened there) belongs to that
        // line. A right-gravity end was pushed past it, so the fold grew over
        // what was just typed and hid it.
        let header_marker = marker_list.create(
            indent_folding::find_line_start_byte(buffer, start.saturating_sub(1))
                .unwrap_or(start.saturating_sub(1)),
        );
        let start_marker = marker_list.create(start);
        let end_marker = marker_list.create_left_gravity(end);

        self.ranges.push(FoldRange {
            header_marker,
            start_marker,
            end_marker,
            placeholder,
        });
    }

    /// Remove all fold ranges and their markers.
    pub fn clear(&mut self, marker_list: &mut MarkerList) {
        for range in &self.ranges {
            marker_list.delete(range.header_marker);
            marker_list.delete(range.start_marker);
            marker_list.delete(range.end_marker);
        }
        self.ranges.clear();
    }

    /// Retire folds whose header line no longer exists, expanding them.
    ///
    /// A collapsed fold is a statement about one line: "the block opening
    /// here is folded away". Delete that line and the statement has no
    /// subject left — but the markers on the *hidden* range survive the
    /// edit (the interval tree clamps markers into a deletion rather than
    /// dropping them), so without this the fold silently adopts whatever
    /// line now precedes the body and keeps someone's code hidden under a
    /// header they never folded (#3031).
    ///
    /// Two shapes of "the opener is gone", both retired:
    ///
    /// * the header line was deleted outright — its marker has collapsed
    ///   into the hidden range's start, so the fold no longer has a visible
    ///   line of its own;
    /// * the header line survives but its text does not. A blank line can
    ///   never own a fold — indent folding refuses a blank header outright,
    ///   and an LSP range starts on the construct it folds — so a fold that
    ///   ends up on one is tracking something that has been edited away.
    ///
    /// Returns true when anything was retired, so callers can flag a redraw.
    pub fn prune_orphaned(&mut self, buffer: &Buffer, marker_list: &mut MarkerList) -> bool {
        if self.ranges.is_empty() {
            return false;
        }

        let mut to_delete = Vec::new();

        self.ranges.retain(|range| {
            let header_byte = marker_list.get_position(range.header_marker);
            let start_byte = marker_list.get_position(range.start_marker);
            let orphaned = match (header_byte, start_byte) {
                // The header line was deleted: its marker has been clamped
                // to (or past) the first hidden byte, so no visible line is
                // left to own the fold.
                (Some(header), Some(start)) => {
                    header >= start || header_line_is_blank(buffer, header)
                }
                // A marker that no longer resolves cannot be re-anchored.
                _ => true,
            };
            if orphaned {
                to_delete.push((range.header_marker, range.start_marker, range.end_marker));
            }
            !orphaned
        });

        for (header, start, end) in &to_delete {
            marker_list.delete(*header);
            marker_list.delete(*start);
            marker_list.delete(*end);
        }

        !to_delete.is_empty()
    }

    /// Remove any fold that contains the given byte position.
    /// Returns true if a fold was removed.
    pub fn remove_if_contains_byte(&mut self, marker_list: &mut MarkerList, byte: usize) -> bool {
        let mut to_delete = Vec::new();

        self.ranges.retain(|range| {
            let Some(start_byte) = marker_list.get_position(range.start_marker) else {
                return true;
            };
            let Some(end_byte) = marker_list.get_position(range.end_marker) else {
                return true;
            };
            if start_byte <= byte && byte < end_byte {
                to_delete.push((range.header_marker, range.start_marker, range.end_marker));
                false
            } else {
                true
            }
        });

        for (header, start, end) in &to_delete {
            marker_list.delete(*header);
            marker_list.delete(*start);
            marker_list.delete(*end);
        }

        !to_delete.is_empty()
    }

    /// Resolve all fold ranges into line/byte ranges, filtering invalid entries.
    pub fn resolved_ranges(
        &self,
        buffer: &Buffer,
        marker_list: &MarkerList,
    ) -> Vec<ResolvedFoldRange> {
        let mut ranges = Vec::new();

        for range in &self.ranges {
            let Some(start_byte) = marker_list.get_position(range.start_marker) else {
                continue;
            };
            let Some(end_byte) = marker_list.get_position(range.end_marker) else {
                continue;
            };
            if end_byte <= start_byte {
                continue;
            }

            let start_line = buffer.get_line_number(start_byte);
            if start_line == 0 {
                continue;
            }
            let end_line = buffer.get_line_number(end_byte.saturating_sub(1));
            if end_line < start_line {
                continue;
            }

            // The recorded header, not one re-derived from `start_byte`: the
            // two agree while the fold is intact, and when they don't the
            // fold is stale and `prune_orphaned` retires it.
            let Some(header_byte) = marker_list.get_position(range.header_marker) else {
                continue;
            };
            if header_byte >= start_byte {
                continue;
            }

            ranges.push(ResolvedFoldRange {
                header_line: buffer.get_line_number(header_byte),
                start_line,
                end_line,
                start_byte,
                end_byte,
                header_byte,
                placeholder: range.placeholder.clone(),
            });
        }

        ranges
    }

    /// The nearest position to `pos` that is not hidden by a collapsed fold,
    /// looking past the fold when `forward` and back to its header otherwise.
    ///
    /// A position is hidden when the line it is on is: `start_byte <= pos <
    /// end_byte`, and also `end_byte` itself when the fold runs to the end of
    /// a buffer with no trailing newline — that last byte position is the end
    /// of the last hidden line, not the start of a visible one. Past the fold
    /// is its `end_byte`, the start of the first line after it; when there is
    /// no such line, or going back, it is the end of the header line (on its
    /// line terminator, where End puts the cursor).
    pub fn nearest_visible_position(
        &self,
        buffer: &Buffer,
        marker_list: &MarkerList,
        pos: usize,
        forward: bool,
    ) -> usize {
        if self.ranges.is_empty() {
            return pos;
        }
        let len = buffer.len();
        let ends_with_newline = len > 0 && buffer.slice_bytes(len - 1..len) == b"\n";
        let ranges = self.resolved_ranges(buffer, marker_list);
        let hides = |r: &ResolvedFoldRange, p: usize| {
            r.start_byte <= p
                && (p < r.end_byte || (p == len && r.end_byte == len && !ends_with_newline))
        };
        let header_end = |r: &ResolvedFoldRange| {
            let nl = r.start_byte - 1;
            if nl > 0 && buffer.slice_bytes(nl - 1..nl) == b"\r" {
                nl - 1
            } else {
                nl
            }
        };
        let mut pos = pos;
        // Folds can nest or abut, so landing past one may land in another;
        // each step leaves one fold for good, so this ends.
        for _ in 0..=ranges.len() {
            let Some(range) = ranges.iter().find(|r| hides(r, pos)) else {
                break;
            };
            pos = if forward && !hides(range, range.end_byte) {
                range.end_byte
            } else {
                // The outermost fold hiding this header end, if any, is
                // found on the next pass.
                header_end(range)
            };
        }
        pos
    }

    /// Return a map of header_byte -> placeholder for collapsed folds.
    pub fn collapsed_header_bytes(
        &self,
        buffer: &Buffer,
        marker_list: &MarkerList,
    ) -> std::collections::BTreeMap<usize, Option<String>> {
        let mut map = std::collections::BTreeMap::new();
        for range in self.resolved_ranges(buffer, marker_list) {
            map.insert(range.header_byte, range.placeholder);
        }
        map
    }

    /// Remove the fold range whose header byte matches `target_header_byte`.
    /// Returns true if a fold was removed.
    pub fn remove_by_header_byte(
        &mut self,
        _buffer: &Buffer,
        marker_list: &mut MarkerList,
        target_header_byte: usize,
    ) -> bool {
        let mut to_delete = Vec::new();

        self.ranges.retain(|range| {
            let Some(current_header) = marker_list.get_position(range.header_marker) else {
                return true;
            };
            if current_header == target_header_byte {
                to_delete.push((range.header_marker, range.start_marker, range.end_marker));
                false
            } else {
                true
            }
        });

        for (header, start, end) in &to_delete {
            marker_list.delete(*header);
            marker_list.delete(*start);
            marker_list.delete(*end);
        }

        !to_delete.is_empty()
    }

    /// Return collapsed fold ranges as line-based data (for persistence/cloning).
    ///
    /// Each entry captures the header line's text so session restore can
    /// detect external edits that shifted line numbers (issue #1568).
    pub fn collapsed_line_ranges(
        &self,
        buffer: &Buffer,
        marker_list: &MarkerList,
    ) -> Vec<CollapsedFoldLineRange> {
        self.resolved_ranges(buffer, marker_list)
            .into_iter()
            .map(|range| {
                let header_text = fold_header_text(buffer, range.header_line);
                CollapsedFoldLineRange {
                    header_line: range.header_line,
                    end_line: range.end_line,
                    placeholder: range.placeholder,
                    header_text,
                }
            })
            .collect()
    }
}

// ---------------------------------------------------------------------------
// LSP-provided foldable ranges, stored as markers so they auto-adjust on edits
// ---------------------------------------------------------------------------

/// One LSP fold range, tracked by byte markers that follow buffer edits.
#[derive(Debug, Clone)]
struct LspFoldEntry {
    /// Marker at the first byte of the fold's header line.
    /// Right affinity: text inserted at the line start pushes the marker down
    /// with the content, so line_number(marker) keeps pointing at the code
    /// that used to be at header_line.
    start_marker: MarkerId,
    /// Marker at the first byte of the fold's end line.
    /// Right affinity for the same reason as start_marker.
    end_marker: MarkerId,
    /// Optional kind forwarded from the LSP response (comment, imports, region …).
    kind: Option<lsp_types::FoldingRangeKind>,
    /// Optional placeholder text shown when the fold is collapsed.
    collapsed_text: Option<String>,
}

/// Store for LSP-provided fold ranges. Ranges are tracked as byte markers on
/// the shared [`MarkerList`], so inserting or deleting lines around (or
/// inside) a fold re-aligns its header line number automatically — no manual
/// shifting required. Fixes the "fold indicator lag" from issue #1571.
#[derive(Debug, Clone, Default)]
pub struct LspFoldRanges {
    ranges: Vec<LspFoldEntry>,
}

impl LspFoldRanges {
    /// Create an empty store.
    pub fn new() -> Self {
        Self::default()
    }

    /// Returns true if no LSP fold ranges are currently tracked.
    pub fn is_empty(&self) -> bool {
        self.ranges.is_empty()
    }

    /// Number of tracked ranges.
    pub fn len(&self) -> usize {
        self.ranges.len()
    }

    /// Drop every tracked range and release its markers.
    pub fn clear(&mut self, marker_list: &mut MarkerList) {
        for range in &self.ranges {
            marker_list.delete(range.start_marker);
            marker_list.delete(range.end_marker);
        }
        self.ranges.clear();
    }

    /// Replace the tracked set with fresh LSP-provided ranges (line-based).
    ///
    /// Each range's start/end lines are translated to byte offsets via
    /// [`Buffer::line_start_offset`]; ranges that can't be resolved (e.g. line
    /// numbers past EOF) are silently dropped.
    pub fn set_from_lsp(
        &mut self,
        buffer: &Buffer,
        marker_list: &mut MarkerList,
        ranges: impl IntoIterator<Item = lsp_types::FoldingRange>,
    ) {
        self.clear(marker_list);
        for r in ranges {
            let Some(start_byte) = buffer.line_start_offset(r.start_line as usize) else {
                continue;
            };
            let Some(end_byte) = buffer.line_start_offset(r.end_line as usize) else {
                continue;
            };
            // Right affinity: text inserted at the line start pushes the marker
            // down with the content (so it keeps pointing at the same *code*,
            // not the same *byte offset*).
            let start_marker = marker_list.create(start_byte);
            let end_marker = marker_list.create(end_byte);
            self.ranges.push(LspFoldEntry {
                start_marker,
                end_marker,
                kind: r.kind,
                collapsed_text: r.collapsed_text,
            });
        }
    }

    /// Resolve to the current line-based LSP-style ranges (post-edit).
    ///
    /// Ranges whose markers have been invalidated (e.g. the header line was
    /// deleted out from under them such that end comes before start) are
    /// filtered out.
    pub fn resolved(
        &self,
        buffer: &Buffer,
        marker_list: &MarkerList,
    ) -> Vec<lsp_types::FoldingRange> {
        self.ranges
            .iter()
            .filter_map(|r| {
                let start_byte = marker_list.get_position(r.start_marker)?;
                let end_byte = marker_list.get_position(r.end_marker)?;
                let start_line = buffer.get_line_number(start_byte);
                let end_line = buffer.get_line_number(end_byte);
                if end_line <= start_line {
                    return None;
                }
                Some(lsp_types::FoldingRange {
                    start_line: start_line as u32,
                    end_line: end_line as u32,
                    start_character: None,
                    end_character: None,
                    kind: r.kind.clone(),
                    collapsed_text: r.collapsed_text.clone(),
                })
            })
            .collect()
    }
}

impl Default for FoldManager {
    fn default() -> Self {
        Self::new()
    }
}

/// Indent-based folding fallback for when LSP folding ranges are not available.
///
/// Computes foldable ranges by analyzing indentation levels, reusing the same
/// indent measurement logic as the auto-indent feature
/// ([`PatternIndentCalculator::count_leading_indent`]).
pub mod indent_folding {
    use crate::model::buffer::Buffer;

    /// Chunk size for the line-boundary scans below.  Scanning via
    /// per-byte `byte_at` calls costs a full `slice_bytes` round-trip
    /// per byte, which is what made cursor movement inside a very long
    /// line slow (these scans run per rendered frame); block reads make
    /// the scans effectively memchr-speed.
    const LINE_SCAN_CHUNK: usize = 4096;

    /// How far either scan looks before giving up.
    ///
    /// These run per rendered frame — the active indentation guide probes the
    /// cursor's line on every one — and they answer a question about
    /// *indentation structure*. A line longer than this has none worth
    /// drawing: no guide, no fold, no header. Scanning on regardless is how a
    /// frame on a file that is one 19 MB line came to walk the file twice
    /// looking for a newline that isn't there.
    ///
    /// Matches `primitives::line_iterator::LINE_START_SEARCH_BYTES`, which
    /// bounds the same search on the text-reading path.
    const LINE_SCAN_LIMIT: usize = 64 * 1024;

    /// Byte offset of the start of the line containing `pos`, or `None` when
    /// no line start lies within [`LINE_SCAN_LIMIT`] bytes above it.
    pub fn find_line_start_byte(buffer: &Buffer, pos: usize) -> Option<usize> {
        let mut end = pos.min(buffer.len());
        let floor = end.saturating_sub(LINE_SCAN_LIMIT);
        if floor > 0 && buffer.known_newline_free(floor..end) {
            return None;
        }
        while end > floor {
            let start = end.saturating_sub(LINE_SCAN_CHUNK).max(floor);
            let bytes = buffer.slice_bytes(start..end);
            if let Some(i) = bytes.iter().rposition(|&b| b == b'\n') {
                return Some(start + i + 1);
            }
            if start == 0 {
                return Some(0);
            }
            end = start;
        }
        (floor == 0).then_some(0)
    }

    /// [`find_line_start_byte`], falling back to the far end of the search
    /// window when no line start is within reach.
    ///
    /// For callers that want a *range* rather than a structural decision — the
    /// current-line highlight, a margin key — where "as far back as we looked"
    /// is a serviceable answer and `None` is not.
    pub fn line_start_byte_or_floor(buffer: &Buffer, pos: usize) -> usize {
        find_line_start_byte(buffer, pos).unwrap_or_else(|| pos.saturating_sub(LINE_SCAN_LIMIT))
    }

    /// [`find_line_end_byte`], falling back to the far end of the search window.
    pub fn line_end_byte_or_ceiling(buffer: &Buffer, pos: usize) -> usize {
        find_line_end_byte(buffer, pos)
            .unwrap_or_else(|| pos.saturating_add(LINE_SCAN_LIMIT).min(buffer.len()))
    }

    /// Exclusive byte offset just past the line containing `pos` (one byte past
    /// its terminating `\n`, or the buffer length if the line ends the buffer),
    /// or `None` when the line runs past [`LINE_SCAN_LIMIT`].
    pub fn find_line_end_byte(buffer: &Buffer, pos: usize) -> Option<usize> {
        let buf_len = buffer.len();
        let mut start = pos.min(buf_len);
        let ceiling = start.saturating_add(LINE_SCAN_LIMIT).min(buf_len);
        // A stretch this buffer has already walked and found no break in is not
        // walked again: on a file with no line structure this scan runs every
        // frame and always fails.
        if ceiling < buf_len && buffer.known_newline_free(start..ceiling) {
            return None;
        }
        while start < ceiling {
            let end = (start + LINE_SCAN_CHUNK).min(ceiling);
            let bytes = buffer.slice_bytes(start..end);
            if let Some(i) = bytes.iter().position(|&b| b == b'\n') {
                return Some(start + i + 1);
            }
            start = end;
        }
        (ceiling == buf_len).then_some(buf_len)
    }

    /// Measure leading indent of a line. The slice may carry its trailing line
    /// terminator (`\n` / `\r\n`); the newline ends the scan without counting as
    /// content. Returns `(indent_width, all_blank)` where `all_blank` is true
    /// when the line has no non-whitespace character. Tabs expand against
    /// `tab_size`.
    ///
    /// Treating `\n` as a terminator (rather than as ordinary non-whitespace) is
    /// what lets callers pass a `ViewLine::text` — which keeps its `\n` — and
    /// still have an empty or whitespace-only line correctly read as blank. Get
    /// this wrong and a bare `"\n"` measures as indent-0 *content*, which makes
    /// blank lines masquerade as fold headers and resets indent-guide staircases.
    pub fn slice_indent(line: &[u8], tab_size: usize) -> (usize, bool) {
        let mut indent = 0;
        let mut all_blank = true;
        for &b in line {
            match b {
                b' ' => indent += 1,
                b'\t' => {
                    if tab_size > 0 {
                        indent += tab_size - (indent % tab_size);
                    } else {
                        indent += 1;
                    }
                }
                b'\r' => {}
                // End of line: everything before was whitespace, so the line is
                // blank. Stop before scanning into any following line's bytes.
                b'\n' => break,
                _ => {
                    all_blank = false;
                    break;
                }
            }
        }
        (indent, all_blank)
    }

    /// Check if the first line in the given slice is foldable.
    /// Uses subsequent lines in the slice for lookahead.
    pub fn is_line_foldable_in_bytes(lines: &[&[u8]], tab_size: usize) -> bool {
        if lines.is_empty() {
            return false;
        }

        let (header_indent, header_blank) = slice_indent(lines[0], tab_size);
        if header_blank {
            return false;
        }

        // Find next non-blank line within the provided lines.
        let mut next = 1;
        while next < lines.len() {
            let (_, blank) = slice_indent(lines[next], tab_size);
            if !blank {
                break;
            }
            next += 1;
        }

        if next >= lines.len() {
            return false;
        }

        let (next_indent, _) = slice_indent(lines[next], tab_size);
        next_indent > header_indent
    }

    /// Bytes read per step by the streaming fold-end scan.
    const FOLD_SCAN_CHUNK: usize = 64 * 1024;

    /// Result of scanning forward from a fold header for the end of its
    /// indent block.
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub enum FoldEndScan {
        /// The header line is blank, or the next non-blank line is not more
        /// indented than it.
        NotFoldable,
        /// The block ends; the value is the start byte of its last non-blank
        /// line.
        End(usize),
        /// The scan stopped (byte limit reached, or data unavailable) while
        /// still inside the block; the value is the start byte of the last
        /// non-blank block line seen. The block continues past it.
        Truncated(usize),
    }

    /// Incremental indent-block scanner. Bytes are fed in order, in chunks of
    /// any size, so the scan holds one chunk in memory at a time and stops as
    /// soon as the block ends instead of reading a fixed window.
    struct FoldEndScanner {
        tab_size: usize,
        /// Absolute start byte of the line being scanned.
        line_start: usize,
        /// Still inside the current line's leading whitespace.
        measuring: bool,
        indent: usize,
        header_indent: Option<usize>,
        last_body_line: Option<usize>,
    }

    impl FoldEndScanner {
        fn new(header_byte: usize, tab_size: usize) -> Self {
            Self {
                tab_size,
                line_start: header_byte,
                measuring: true,
                indent: 0,
                header_indent: None,
                last_body_line: None,
            }
        }

        /// A line whose first non-whitespace byte sits at `self.indent`.
        fn content_line(&mut self) -> Option<FoldEndScan> {
            let Some(header_indent) = self.header_indent else {
                self.header_indent = Some(self.indent);
                return None;
            };
            if self.indent <= header_indent {
                return Some(match self.last_body_line {
                    Some(last) => FoldEndScan::End(last),
                    None => FoldEndScan::NotFoldable,
                });
            }
            self.last_body_line = Some(self.line_start);
            None
        }

        /// Feed `bytes`, which start at absolute offset `at` and continue
        /// directly from the previously fed bytes. Returns the outcome once
        /// it is decided.
        fn feed(&mut self, at: usize, bytes: &[u8]) -> Option<FoldEndScan> {
            let mut i = 0;
            while i < bytes.len() {
                if !self.measuring {
                    // Skip the rest of the line.
                    match bytes[i..].iter().position(|&b| b == b'\n') {
                        Some(p) => {
                            i += p + 1;
                            self.line_start = at + i;
                            self.measuring = true;
                            self.indent = 0;
                        }
                        None => return None,
                    }
                    continue;
                }
                // Same rules as `slice_indent`.
                match bytes[i] {
                    b' ' => self.indent += 1,
                    b'\t' => {
                        if self.tab_size > 0 {
                            self.indent += self.tab_size - (self.indent % self.tab_size);
                        } else {
                            self.indent += 1;
                        }
                    }
                    b'\r' => {}
                    b'\n' => {
                        // Blank line: a blank header is not foldable; blank
                        // body lines never end the block.
                        if self.header_indent.is_none() {
                            return Some(FoldEndScan::NotFoldable);
                        }
                        self.line_start = at + i + 1;
                        self.indent = 0;
                    }
                    _ => {
                        if let Some(outcome) = self.content_line() {
                            return Some(outcome);
                        }
                        self.measuring = false;
                    }
                }
                i += 1;
            }
            None
        }

        /// The outcome when no more bytes follow. `at_eof` says whether the
        /// scan reached the end of the buffer (the block ends there) or
        /// stopped early (the block may continue).
        fn finish(&self, at_eof: bool) -> FoldEndScan {
            match self.last_body_line {
                Some(last) if at_eof => FoldEndScan::End(last),
                Some(last) => FoldEndScan::Truncated(last),
                None => FoldEndScan::NotFoldable,
            }
        }
    }

    /// Where the fold-end scan reads its bytes from.
    pub trait FoldScanSource {
        fn buffer(&self) -> &Buffer;
        /// Bytes of `range`, or `None` when they are not available.
        fn read(&mut self, range: std::ops::Range<usize>) -> Option<Vec<u8>>;
    }

    /// Reads only what is already in memory: a lazily loaded region that
    /// isn't loaded ends the scan. For per-frame callers that must not do
    /// I/O.
    impl FoldScanSource for &Buffer {
        fn buffer(&self) -> &Buffer {
            self
        }
        fn read(&mut self, range: std::ops::Range<usize>) -> Option<Vec<u8>> {
            let bytes = self.slice_bytes(range);
            (!bytes.is_empty()).then_some(bytes)
        }
    }

    /// Loads lazily loaded chunks as the scan reaches them. For user-triggered
    /// actions such as Toggle Fold.
    impl FoldScanSource for &mut Buffer {
        fn buffer(&self) -> &Buffer {
            self
        }
        fn read(&mut self, range: std::ops::Range<usize>) -> Option<Vec<u8>> {
            let bytes = self
                .get_text_range_mut(range.start, range.end - range.start)
                .ok()?;
            (!bytes.is_empty()).then_some(bytes)
        }
    }

    /// Scan forward from `header_byte` (a line start) for the end of its
    /// indent block, reading at most `max_scan_bytes`. Reads in chunks and
    /// stops where the block ends, so the cost is the size of the block, not
    /// of the limit.
    pub fn scan_fold_end<S: FoldScanSource>(
        src: &mut S,
        header_byte: usize,
        tab_size: usize,
        max_scan_bytes: usize,
    ) -> FoldEndScan {
        let buf_len = src.buffer().len();
        let limit = buf_len.min(header_byte.saturating_add(max_scan_bytes));
        let mut scanner = FoldEndScanner::new(header_byte, tab_size);
        let mut pos = header_byte;
        while pos < limit {
            let end = limit.min(pos + FOLD_SCAN_CHUNK);
            let Some(bytes) = src.read(pos..end) else {
                return scanner.finish(false);
            };
            if let Some(outcome) = scanner.feed(pos, &bytes) {
                return outcome;
            }
            pos += bytes.len();
        }
        scanner.finish(limit == buf_len)
    }

    /// Byte-based fold-end search for a single header line.
    ///
    /// Reads up to `max_scan_bytes` forward from `header_byte` and determines
    /// whether the line at that offset is foldable (next non-blank line is more
    /// indented).  Returns `Some(end_byte)` where `end_byte` is the start of
    /// the last non-blank line still inside the fold, or `None`.
    ///
    /// A block that runs past `max_scan_bytes` is cut at the last non-blank
    /// line within reach; use [`scan_fold_end`] to tell the two apart.
    pub fn indent_fold_end_byte(
        buffer: &Buffer,
        header_byte: usize,
        tab_size: usize,
        max_scan_bytes: usize,
    ) -> Option<usize> {
        match scan_fold_end(&mut &*buffer, header_byte, tab_size, max_scan_bytes) {
            FoldEndScan::NotFoldable => None,
            FoldEndScan::End(end) | FoldEndScan::Truncated(end) => Some(end),
        }
    }

    /// Byte offset of the start of the *next* line after `pos`, or `None` when
    /// the line containing `pos` runs past the scan limit.
    pub fn find_next_line_start_byte(buffer: &Buffer, pos: usize) -> Option<usize> {
        find_line_end_byte(buffer, pos)
    }

    /// Outcome of [`find_fold_range`].
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub enum FoldRangeSearch {
        /// `(header_byte, start_byte, end_byte)`; see [`find_fold_range_at_byte`].
        Found(usize, usize, usize),
        /// No enclosing fold within the search limits.
        NotFound,
        /// The enclosing block runs past `max_scan_bytes`. Only returned when
        /// `truncated_is_end` is false.
        TooLarge,
    }

    /// Byte-range of a fold that contains `target_byte`.
    ///
    /// Walks backward (up to `max_upward_lines` lines) from the line
    /// containing `target_byte`, trying each candidate as a fold header via
    /// [`scan_fold_end`]. When a fold is found whose hidden range reaches at
    /// least `target_byte`, returns its range (see
    /// [`find_fold_range_at_byte`]).
    ///
    /// A block that runs past `max_scan_bytes` is cut at the limit when
    /// `truncated_is_end` is true, and reported as
    /// [`FoldRangeSearch::TooLarge`] otherwise.
    pub fn find_fold_range<S: FoldScanSource>(
        src: &mut S,
        target_byte: usize,
        tab_size: usize,
        max_scan_bytes: usize,
        max_upward_lines: usize,
        truncated_is_end: bool,
    ) -> FoldRangeSearch {
        use FoldRangeSearch::{Found, NotFound, TooLarge};

        // No line start within reach means no indentation structure to fold:
        // the position sits inside a line longer than the scan limit.
        let Some(mut header_byte) = find_line_start_byte(src.buffer(), target_byte) else {
            return NotFound;
        };

        for _ in 0..=max_upward_lines {
            let fold_end_byte = match scan_fold_end(src, header_byte, tab_size, max_scan_bytes) {
                FoldEndScan::NotFoldable => None,
                FoldEndScan::End(end) => Some(end),
                FoldEndScan::Truncated(end) if truncated_is_end => Some(end),
                // A block cut off by the limit runs past `target_byte`
                // as long as the cut is past it, which it nearly always
                // is: it is `max_scan_bytes` away from a header above.
                FoldEndScan::Truncated(end) if end >= target_byte => return TooLarge,
                FoldEndScan::Truncated(_) => None,
            };
            if let Some(fold_end_byte) = fold_end_byte {
                if fold_end_byte >= target_byte {
                    let buffer = src.buffer();
                    let (Some(eb), Some(sb)) = (
                        find_next_line_start_byte(buffer, fold_end_byte),
                        find_next_line_start_byte(buffer, header_byte),
                    ) else {
                        return NotFound;
                    };
                    if sb < eb {
                        return Found(header_byte, sb, eb);
                    }
                }
            }
            if header_byte == 0 {
                break;
            }
            let Some(prev) = find_line_start_byte(src.buffer(), header_byte.saturating_sub(1))
            else {
                return NotFound;
            };
            header_byte = prev;
        }

        NotFound
    }

    /// Byte-range of a fold that contains `target_byte`.
    ///
    /// Walks backward (up to `max_upward_lines` lines) from the line
    /// containing `target_byte`, trying each candidate as a fold header via
    /// [`indent_fold_end_byte`].  When a fold is found whose hidden range
    /// reaches at least `target_byte`, returns `(header_byte, start_byte,
    /// end_byte)` where:
    ///
    /// * `header_byte` – first byte of the fold header line
    /// * `start_byte`  – first hidden byte (start of the line after the header)
    /// * `end_byte`    – one past the last hidden byte (start of the line
    ///   *after* the last hidden line, or `buffer.len()`)
    ///
    /// Returns `None` if no enclosing fold is found within the search limit.
    /// Reads only loaded data, and cuts a block that runs past
    /// `max_scan_bytes` at the limit — fine for drawing, not for folding.
    pub fn find_fold_range_at_byte(
        buffer: &Buffer,
        target_byte: usize,
        tab_size: usize,
        max_scan_bytes: usize,
        max_upward_lines: usize,
    ) -> Option<(usize, usize, usize)> {
        match find_fold_range(
            &mut &*buffer,
            target_byte,
            tab_size,
            max_scan_bytes,
            max_upward_lines,
            true,
        ) {
            FoldRangeSearch::Found(h, s, e) => Some((h, s, e)),
            FoldRangeSearch::NotFound | FoldRangeSearch::TooLarge => None,
        }
    }

    /// Every indent block in `text`, nested ones included, as
    /// `(header_byte, start_byte, end_byte)` in the sense of
    /// [`find_fold_range_at_byte`], sorted by header.
    ///
    /// A block is what [`scan_fold_end`] finds from its header line: the
    /// header is followed by a more indented non-blank line, and the block
    /// runs to the last non-blank line before the next line indented no more
    /// than the header. One pass over the lines with a stack of open headers,
    /// rather than a scan per header. A block whose hidden bytes run past
    /// `max_fold_bytes` is left out, as Toggle Fold refuses it.
    pub fn all_fold_ranges(
        text: &[u8],
        tab_size: usize,
        max_fold_bytes: usize,
    ) -> Vec<(usize, usize, usize)> {
        let mut starts = vec![0];
        starts.extend(
            text.iter()
                .enumerate()
                .filter(|&(i, &b)| b == b'\n' && i + 1 < text.len())
                .map(|(i, _)| i + 1),
        );
        let line_end = |line: usize| starts.get(line + 1).copied().unwrap_or(text.len());

        let mut ranges = Vec::new();
        // A header closes on its last body line; with none, it is not a fold.
        let mut close = |header: usize, last: usize| {
            if last > header {
                let (start, end) = (starts[header + 1], line_end(last));
                if end - start <= max_fold_bytes {
                    ranges.push((starts[header], start, end));
                }
            }
        };

        // Open headers, innermost last, each with its indent.
        let mut open: Vec<(usize, usize)> = Vec::new();
        let mut last_content = 0;
        for line in 0..starts.len() {
            let (indent, blank) = slice_indent(&text[starts[line]..line_end(line)], tab_size);
            if blank {
                continue;
            }
            // Every non-blank line since a header still open is more indented
            // than it, so the last one is where a header this line closes ends.
            while let Some(&(header, header_indent)) = open.last() {
                if header_indent < indent {
                    break;
                }
                open.pop();
                close(header, last_content);
            }
            open.push((line, indent));
            last_content = line;
        }
        while let Some((header, _)) = open.pop() {
            close(header, last_content);
        }

        ranges.sort_unstable();
        ranges
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        /// `all_fold_ranges` finds, for every line, the block Toggle Fold's
        /// scan finds from that line as a header, and no others.
        fn assert_all_fold_ranges_match_scan(text: &str, tab_size: usize) {
            let buffer = Buffer::from_str_test(text);
            let mut expected = Vec::new();
            let mut header = 0;
            loop {
                if let FoldEndScan::End(end) =
                    scan_fold_end(&mut &buffer, header, tab_size, usize::MAX)
                {
                    let start = find_next_line_start_byte(&buffer, header).unwrap();
                    let end = find_next_line_start_byte(&buffer, end).unwrap();
                    expected.push((header, start, end));
                }
                match text[header..].find('\n') {
                    Some(i) if header + i + 1 < text.len() => header += i + 1,
                    _ => break,
                }
            }
            assert_eq!(
                all_fold_ranges(text.as_bytes(), tab_size, usize::MAX),
                expected,
                "{text:?}"
            );
        }

        #[test]
        fn test_all_fold_ranges_match_the_toggle_fold_scan() {
            for text in [
                "",
                "a\nb\n",
                "fn a() {\n    one\n\n  \t two\n    three\n}\nnext\n",
                "class A:\n    def f(self):\n        pass\n\n    def g(self):\n        return 1\n\nx = 1\n",
                "a\n  b\n    c\n  d\ne\n  f",
                "a\r\n  b\r\n\r\n  c\r\nd\r\n",
                "\tif x {\n\t\ty()\n\t}\n",
                "  \n  a\n    b\n   \n",
                "a\n  b\n    c\n",
            ] {
                assert_all_fold_ranges_match_scan(text, 4);
            }
        }

        #[test]
        fn test_all_fold_ranges_nested_and_size_limit() {
            let text = "outer\n  inner\n    body\n  tail\nnext\n";
            let inner = text.find("  inner").unwrap();
            let body = text.find("    body").unwrap();
            let tail = text.find("  tail").unwrap();
            let next = text.find("next").unwrap();
            assert_eq!(
                all_fold_ranges(text.as_bytes(), 4, usize::MAX),
                vec![(0, inner, next), (inner, body, tail)]
            );
            // The outer block hides more than 20 bytes, the inner one fewer.
            assert_eq!(
                all_fold_ranges(text.as_bytes(), 4, 20),
                vec![(inner, body, tail)]
            );
        }

        /// Run the scanner over `text` (header at byte 0) fed `piece` bytes
        /// at a time.
        fn feed_in_pieces(text: &[u8], piece: usize, tab_size: usize) -> FoldEndScan {
            let mut scanner = FoldEndScanner::new(0, tab_size);
            for (i, chunk) in text.chunks(piece).enumerate() {
                if let Some(outcome) = scanner.feed(i * piece, chunk) {
                    return outcome;
                }
            }
            scanner.finish(true)
        }

        #[test]
        fn test_fold_end_scanner_is_independent_of_chunking() {
            let text = b"fn a() {\n    one\n\n  \t two\n    three\n}\nnext\n";
            let last = text.windows(9).position(|w| w == b"    three").unwrap();
            for piece in 1..=text.len() {
                assert_eq!(
                    feed_in_pieces(text, piece, 4),
                    FoldEndScan::End(last),
                    "piece size {piece}"
                );
            }
        }

        #[test]
        fn test_fold_end_scanner_not_foldable() {
            assert_eq!(feed_in_pieces(b"a\nb\n", 1, 4), FoldEndScan::NotFoldable);
            assert_eq!(
                feed_in_pieces(b"   \n  b\n", 3, 4),
                FoldEndScan::NotFoldable
            );
            assert_eq!(feed_in_pieces(b"a\n\n\n", 2, 4), FoldEndScan::NotFoldable);
        }

        #[test]
        fn test_fold_end_scanner_block_runs_to_eof() {
            // No closing line: the block ends at the last non-blank line.
            assert_eq!(feed_in_pieces(b"a\n  b\n  c", 2, 4), FoldEndScan::End(6));
        }

        #[test]
        fn test_scan_fold_end_reports_truncation_at_limit() {
            let mut text = String::from("[\n");
            for i in 0..1000 {
                text.push_str(&format!("  {i},\n"));
            }
            text.push_str("]\n");
            let buffer = Buffer::from_str_test(&text);
            let end_of_block = text.rfind("  999,").unwrap();

            assert_eq!(
                scan_fold_end(&mut &buffer, 0, 4, usize::MAX),
                FoldEndScan::End(end_of_block)
            );
            assert!(matches!(
                scan_fold_end(&mut &buffer, 0, 4, 100),
                FoldEndScan::Truncated(end) if end < 100
            ));
            // The drawing helper keeps cutting at the limit ...
            assert!(indent_fold_end_byte(&buffer, 0, 4, 100).is_some_and(|e| e < 100));
            // ... while the fold search can report the block as too large.
            assert_eq!(
                find_fold_range(&mut &buffer, 0, 4, 100, 10, false),
                FoldRangeSearch::TooLarge
            );
            assert_eq!(
                find_fold_range(&mut &buffer, 0, 4, usize::MAX, 10, false),
                FoldRangeSearch::Found(0, 2, text.rfind(']').unwrap())
            );
        }

        #[test]
        fn test_slice_indent_spaces() {
            assert_eq!(slice_indent(b"    hello", 4), (4, false));
            assert_eq!(slice_indent(b"hello", 4), (0, false));
            assert_eq!(slice_indent(b"        deep", 4), (8, false));
        }

        #[test]
        fn test_slice_indent_tabs() {
            assert_eq!(slice_indent(b"\thello", 4), (4, false));
            assert_eq!(slice_indent(b"\t\thello", 4), (8, false));
            // Mixed: 2 spaces + tab (tab_size=4) → 2 + (4-2) = 4
            assert_eq!(slice_indent(b"  \thello", 4), (4, false));
        }

        #[test]
        fn test_slice_indent_blank() {
            assert_eq!(slice_indent(b"", 4), (0, true));
            assert_eq!(slice_indent(b"   ", 4), (3, true));
            assert_eq!(slice_indent(b"  \r", 4), (2, true));
        }

        #[test]
        fn test_slice_indent_newline_terminated() {
            // A trailing newline (as kept by `ViewLine::text`) terminates the
            // line and does not count as content: empty/whitespace-only lines
            // stay blank, and real content is still detected past its indent.
            assert_eq!(slice_indent(b"\n", 4), (0, true));
            assert_eq!(slice_indent(b"    \n", 4), (4, true));
            assert_eq!(slice_indent(b"  \r\n", 4), (2, true));
            assert_eq!(slice_indent(b"    code\n", 4), (4, false));
        }

        #[test]
        fn test_is_line_foldable_basic() {
            let lines: Vec<&[u8]> = vec![b"fn main() {", b"    println!();", b"}"];
            assert!(is_line_foldable_in_bytes(&lines, 4));
        }

        #[test]
        fn test_is_line_foldable_not_foldable() {
            let lines: Vec<&[u8]> = vec![b"line1", b"line2", b"line3"];
            assert!(!is_line_foldable_in_bytes(&lines, 4));
        }

        #[test]
        fn test_is_line_foldable_blank_lines_skipped() {
            let lines: Vec<&[u8]> = vec![b"fn main() {", b"", b"    println!();", b"}"];
            assert!(is_line_foldable_in_bytes(&lines, 4));
        }
    }
}
