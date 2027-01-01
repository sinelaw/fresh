use crate::model::buffer::Buffer;
use crate::model::cursor::Cursor;
use crate::primitives::line_iterator::MAX_LINE_BYTES;
use crate::primitives::line_wrapping::WrapConfig;
use crate::view::ui::view_pipeline::{LineStart, ViewLine};
/// The first visible row, as a buffer byte.
///
/// `row_offset` is a signed displacement from the row `byte` addresses. Zero for
/// ordinary rows. It goes negative when the viewport starts on an injected row —
/// a plugin virtual line drawn above its anchor — because such a row owns no
/// byte of its own and can only be described relative to one.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ViewAnchor {
    pub byte: usize,
    pub row_offset: isize,
}

/// Whether the next placement brings the cursor into view.
///
/// One value, so a full hold and a row hold cannot both be pending: the last
/// thing to scroll the view decides. The transitions are the viewport's
/// `set_skip_ensure_visible` (→ `Hold`), `hold_rows_while_head_at`
/// (→ `HoldRows`), `clear_skip_ensure_visible` (→ `Follow`),
/// `release_hold_for_key` (`Hold` → `Follow`), and `spend_row_hold`, which a
/// placement runs to drop a row hold whose head the cursor has left.
/// Everything else only asks.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
enum EnsureVisible {
    /// Rows and columns follow the cursor.
    #[default]
    Follow,
    /// Leave the view where a scroll put it (the wheel, the scrollbar,
    /// Ctrl+Up/Down, a recenter), until a key or a jump moves the cursor.
    Hold,
    /// While the cursor is at `head`, the rows get no scroll-off margin: they
    /// move only if the cursor would otherwise be off screen, and the columns
    /// still follow it. Set where the pointer put the cursor — a click, or a
    /// drag-select level with the text rows — on a row already on screen,
    /// which the user can see and pointed at; the head of a drag may still be
    /// in a column scrolled out of view.
    ///
    /// Keyed to the head so it ends with the pointer's say: once anything
    /// moves the cursor — a key, a paste, a plugin's or LSP's jump — the next
    /// placement drops it and places the rows with the margin as usual. A key
    /// that leaves the cursor where it is leaves the hold too (see
    /// `Viewport::release_hold_for_key`). Ending it on release instead would
    /// apply the scroll-off margin to a head left on an edge row, and the
    /// view would jump as the button came up (#3329); applying it to a click
    /// scrolled the text the user had just pointed at (#3407).
    HoldRows { head: usize },
    /// While the cursor is at `head`, its row is placed in the middle of the
    /// pane, at every placement. Set by a recenter (Go to Line, Ctrl+L).
    /// Kept rather than done once because the rows it counts can still
    /// change after it: in compose mode the lines a jump lands among are
    /// decorated a frame later, and a picture drawn above the target then
    /// pushes it down, off a view a one-time centre had left held. Ends,
    /// like a row hold, when anything moves the cursor; a scroll replaces it.
    Center { head: usize },
}

impl EnsureVisible {
    /// Nothing moves, rows or columns.
    fn holds_all(self) -> bool {
        self == Self::Hold
    }

    /// The rows stay put for a cursor at `cursor_byte`.
    fn holds_rows_at(self, cursor_byte: usize) -> bool {
        self == Self::HoldRows { head: cursor_byte }
    }
}

/// The viewport - what portion of the buffer is visible
#[derive(Debug, Clone)]
pub struct Viewport {
    /// Where the viewport starts, as one coordinate.
    ///
    /// The pair it replaces — a logical-line byte plus a row offset inside that
    /// line — is the root of this module's remaining complexity. `top_byte` had
    /// to be a *line start*, so on a file that is one enormous line it was
    /// pinned at 0 and the whole scroll position lived in the offset, which the
    /// renderer could only satisfy by building every row from byte 0 and
    /// discarding the ones above the viewport. Two coordinates also need
    /// reconciling with each other, which is what `snap_to_logical_line_start`,
    /// `scrolled_up_in_wrap` and the fresh#1574 patch pair all are.
    ///
    /// One coordinate has nothing to reconcile. See `wrap_model/viewport.py`.
    pub anchor: ViewAnchor,

    /// Left column offset (horizontal scroll position)
    pub left_column: usize,

    /// Terminal dimensions
    pub width: u16,
    pub height: u16,

    /// Scroll offset (lines to keep visible above/below cursor)
    pub scroll_offset: usize,

    /// True while the row-space pass places this viewport vertically — set
    /// each frame by the pre-frame reconcile (`orchestration::reconcile`)
    /// when a wrap index exists for the split's geometry. While set, the byte-oriented `ensure_visible` yields its
    /// vertical half entirely: two passes deciding vertical placement is
    /// fresh#1574, and the byte pass's wrap counting is the one that
    /// disagrees with what is drawn. It stays for two jobs only — horizontal
    /// column scroll with wrap off, and vertical placement on files beyond
    /// the index's size ceilings, where no row space exists to decide in.
    pub(crate) row_pass_owns_placement: bool,

    /// Horizontal scroll offset (columns to keep visible left/right of cursor)
    pub horizontal_scroll_offset: usize,

    /// Whether line wrapping is enabled
    /// When true, horizontal scrolling is disabled
    pub line_wrap_enabled: bool,

    /// Whether the view may scroll sideways to follow the cursor.
    ///
    /// False for a buffer rendered by a mounted widget panel: the widget
    /// runtime already lays its rows out to the panel's exact width and
    /// clips them, and the "cursor" there is a focus marker rather than a
    /// text caret. Letting it drag the view sideways shifts the whole
    /// panel — header included — by however far past the edge the focused
    /// row happens to end.
    pub horizontal_scroll_enabled: bool,

    /// Terminal-grid wrap mode (fresh#2649): with `line_wrap_enabled`,
    /// rows break at exact column boundaries every `wrap_column` columns
    /// (no word-boundary preference, no gutter, no hanging indent),
    /// matching the live PTY grid so entering terminal scroll-back never
    /// reflows. Only terminal buffers set this.
    pub grid_wrap: bool,

    /// Whether wrapped continuation lines should be indented to match leading whitespace
    pub wrap_indent: bool,

    /// The displayed buffer's tab size, which tabs are measured with when
    /// deciding where wrapped rows end and how wide a hanging indent is.
    /// Mirrors `BufferSettings::display_tab_size`, synced each frame when the
    /// pane is placed (`place_pane`), so the scroll math agrees with the rows
    /// the renderer draws.
    ///
    /// Until that first sync it holds the default of 4: a viewport that has
    /// not been drawn yet does its wrap and scroll math with 4 even if the
    /// buffer's tab size differs. Seeding it at creation would not remove the
    /// need for the sync — the viewport is built without seeing the buffer
    /// (`BufferViewState::new`), and Set Tab Size, a language change or an
    /// `.editorconfig` re-resolve change the size under it later — so the
    /// per-frame sync is the source of truth.
    pub tab_size: usize,

    /// Column at which to wrap lines (None = viewport width)
    pub wrap_column: Option<usize>,

    /// Compose-mode page width override.  When `Some(cw)` and the
    /// viewport is wider than `cw`, the renderer wraps content at
    /// `cw` columns and centers it inside the split.  Mirrors
    /// `SplitViewState::compose_width`.
    ///
    /// Scroll math (`Viewport::scroll_*`,
    /// `scrollbar_math::ensure_index`) reads this so per-line visual
    /// row counts are computed at the renderer's effective wrap
    /// width, not the raw split width.  Without that, on a wide
    /// terminal with `compose_width` set, mouse wheel and scrollbar
    /// drag stop short of the buffer's tail because each long
    /// paragraph is counted as 1–2 rows by scroll math but drawn as
    /// 3–4 rows by the renderer.
    pub compose_width: Option<u16>,

    /// Whether line numbers are visible in this viewport.  When
    /// hidden (typical in compose mode), `gutter_width` returns 0
    /// instead of `digits + 4` — keeping scroll math's wrap budget
    /// in sync with the renderer's, which uses
    /// `state.margins.left_total_width()` and gives 0 when the line
    /// number column is suppressed.  Mirrors
    /// `SplitViewState::show_line_numbers`.
    pub show_line_numbers: bool,
    /// Whether the gutter draws its separator line (the theme's
    /// `chrome.gutter_separator`), settled with the pane's margins before each
    /// frame. The wrap and scroll math measure the gutter with it.
    pub gutter_separator: bool,

    /// Whether viewport needs synchronization with cursor positions
    /// When true, ensure_visible needs to be called before rendering
    /// This allows batching multiple cursor movements into a single viewport update
    needs_sync: bool,

    /// Whether to skip viewport sync on next resize
    /// This is set when restoring a session to prevent the restored scroll position
    /// from being overwritten by ensure_visible during the first render
    skip_resize_sync: bool,

    /// Whether the next placement brings the cursor into view — see
    /// [`EnsureVisible`].
    ensure_visible: EnsureVisible,

    /// Maximum line length encountered so far (in display columns).
    /// Updated incrementally as visible lines are rendered, avoiding full-file scans.
    pub max_line_length_seen: usize,

    /// When true, the next frame should scroll to show the last line at the
    /// bottom of the viewport.  Set by same-buffer scroll sync when the
    /// active split is at the end of the document.  Consumed (cleared) by the
    /// pre-frame reconcile, which applies it in row space
    /// ([`Self::scroll_to_end_in_rows`]).
    pub sync_scroll_to_end: bool,

    /// Small per-viewport row-count cache used by the scroll hot paths
    /// (`scroll_down_visual`, `apply_visual_scroll_limit`, etc.) to
    /// avoid re-running `apply_wrapping_transform` on the same logical
    /// line for every mouse-wheel tick. Particularly important for
    /// buffers with a single very long wrapped line — without this,
    /// each tick pays the O(n²) word-boundary wrap cost over the whole
    /// line.
    ///
    /// Distinct from the cross-consumer cache on `EditorState`: that
    /// one is shared between the renderer and scroll math, while this
    /// one is purely a local memoization for the viewport's own
    /// per-tick counting. The keys use `buffer.version()` as the
    /// version; plugin-driven (soft-break / conceal) changes aren't
    /// detected here, but in the absence of plugins the per-line row
    /// count depends only on buffer content + geometry, which is what
    /// this cache covers.
    pub(crate) wrap_row_cache: crate::view::line_wrap_cache::RowCountCache,
}

/// Scanning budget for the unwrapped scroll clamp.
///
/// The clamp asks how many rows lie below a candidate top, and with soft wrap
/// off a row is a line — so on a file whose next line break is megabytes away
/// the honest answer is "not many, and finding out costs what we let it". A
/// screenful of ordinary lines is a few tens of kilobytes; past this the clamp
/// concludes the rows are not there, which for such a file is correct.
const CLAMP_SCAN_BYTES: usize = 256 * 1024;

/// How much scanning a row-counting walk gets per row it is counting.
///
/// The question is "how many rows lie between these two bytes", and with soft
/// wrap off a row is a line, so the answer costs the line breaks between them.
/// Budgeting per row rather than for the walk as a whole is what makes the
/// bound scale with the pane: a forty-row viewport over a file of ten-kilobyte
/// lines must look at four hundred kilobytes to count its own rows, and under a
/// flat quarter-megabyte budget it gives up two thirds of the way down and
/// concludes the rows are not there — a viewport that refuses to scroll where
/// it was pointed.
///
/// Each individual search is still capped at [`CLAMP_SCAN_BYTES`]: a line
/// longer than that has no row below it worth finding, and the piece tree
/// remembers what it walked, so a second frame over the same region asks the
/// tree instead of the file.
const ROW_SCAN_BYTES_PER_ROW: usize = 64 * 1024;

/// Start of the line above the one containing `byte`, or `None` at the start of
/// the buffer / when no line start is within reach.
///
/// Bounded like every other line-start search: a file that is one long line has
/// no previous line, and discovering that must not cost the file.
fn previous_line_start(buffer: &mut Buffer, byte: usize) -> Option<usize> {
    if byte == 0 {
        return None;
    }
    // The buffer's own bounded search, which faults in the chunks it crosses.
    // The `&Buffer` probes in `folding` read through `slice_bytes`, which is
    // silent about a region that has not been loaded — on a lazily-loaded large
    // file that reads as "no line break here", and the clamp would place the
    // viewport on the strength of it.
    buffer.prev_line_start_within(byte.saturating_sub(1), CLAMP_SCAN_BYTES)
}

/// The width of the line-number gutter for `buffer`.
///
/// Format: `"[indicator]{:>N} │ "` — a 1-char indicator column (space, or
/// `●`/`✗`/`⚠`), N right-aligned digits, and a 3-char `" │ "` separator. Total
/// `1 + N + 3`, with N one more than the longest number's digits so that a
/// number never touches the indicator (`margin::line_number_column_width`,
/// floored at `MIN_LINE_NUMBER_DIGITS`), and the buffer's own line count
/// deciding the rest — a small file does not pay for a four-digit column. In byte-offset
/// mode (a buffer with no line count) the gutter shows byte offsets, so the
/// file's length decides the digits.
///
/// **One statement, because everything that wraps text has to agree.** The
/// renderer (`render_buffer`), the scrollbar's row count
/// (`split_rendering::scrollbar`), the viewport's own wrap config and the
/// scroll math (`app::scrollbar_math`) all build a `WrapConfig` around this
/// number; a gutter one cell wider in one of them wraps at a different column
/// than the renderer, and the scrollbar then points at a row the pane does not
/// have. `app::scrollbar_math` kept its own copy of the formula — one that
/// missed the byte-offset case — under a doc admitting exactly that risk.
///
/// `separator_drawn` is the theme's `chrome.gutter_separator`: without the
/// line the separator is one cell of padding, and every reader has to know,
/// or it wraps two columns narrower than the pane paints.
pub fn gutter_width(buffer: &Buffer, separator_drawn: bool) -> usize {
    let byte_offset_mode = buffer.line_count().is_none();
    let gutter_estimate = if byte_offset_mode {
        // In byte offset mode, gutter shows byte offsets up to file size
        buffer.len().max(1)
    } else {
        buffer.line_count().unwrap_or(1)
    };
    let digits = if gutter_estimate == 0 {
        1
    } else {
        ((gutter_estimate as f64).log10().floor() as usize) + 1
    };
    1 + crate::view::margin::line_number_column_width(digits)
        + crate::view::margin::gutter_separator_cols(separator_drawn)
}

impl Viewport {
    /// Byte the viewport starts at.
    ///
    /// Still a logical-line start everywhere except an anchored render, which is
    /// the migration this pair is being collapsed into: once every consumer
    /// reads `anchor` directly these two accessors go away.
    #[inline]
    pub fn top_byte(&self) -> usize {
        self.anchor.byte
    }

    #[inline]
    pub fn set_top_byte(&mut self, byte: usize) {
        self.anchor.byte = byte;
    }

    /// Rows into the logical line at [`Self::top_byte`] that the viewport starts.
    #[inline]
    pub fn top_view_line_offset(&self) -> usize {
        self.anchor.row_offset.max(0) as usize
    }

    #[inline]
    pub fn set_top_view_line_offset(&mut self, rows: usize) {
        self.anchor.row_offset = rows as isize;
    }

    /// Create a new viewport
    pub fn new(width: u16, height: u16) -> Self {
        Self {
            anchor: ViewAnchor::default(),
            left_column: 0,
            width,
            height,
            scroll_offset: 3,
            row_pass_owns_placement: false,
            horizontal_scroll_offset: 5,
            line_wrap_enabled: false,
            horizontal_scroll_enabled: true,
            grid_wrap: false,
            wrap_indent: true,
            tab_size: 4,
            wrap_column: None,
            compose_width: None,
            show_line_numbers: true,
            gutter_separator: true,
            needs_sync: false,
            skip_resize_sync: false,
            ensure_visible: EnsureVisible::Follow,
            max_line_length_seen: 0,
            sync_scroll_to_end: false,
            // The scroll hot paths only ever touch a handful of nearby
            // lines per event, so this memo doesn't need to remember
            // every line of every buffer.
            wrap_row_cache: crate::view::line_wrap_cache::RowCountCache::with_capacity(2048),
        }
    }

    /// If `pos` falls inside a hidden fold range, return that range.
    fn containing_hidden_range(
        hidden_ranges: &[(usize, usize)],
        pos: usize,
    ) -> Option<(usize, usize)> {
        hidden_ranges
            .iter()
            .find(|&&(start, end)| pos >= start && pos < end)
            .copied()
    }

    /// First byte at or after `pos` that the renderer actually draws.
    /// A collapsed body occupies no rows, so a scroll walk must step over
    /// it wholesale instead of paying a row per hidden line. Loops because
    /// folds can be adjacent or nested; each jump strictly advances.
    fn skip_hidden_forward(hidden_ranges: &[(usize, usize)], pos: usize) -> usize {
        let mut p = pos;
        while let Some((_, end)) = Self::containing_hidden_range(hidden_ranges, p) {
            p = end;
        }
        p
    }

    /// Line start of the row the reader sees for `pos`: a position inside a
    /// collapsed body maps back to that fold's header line, the one row the
    /// whole region draws. Each jump strictly retreats, so this terminates.
    fn visible_row_start(buffer: &Buffer, hidden_ranges: &[(usize, usize)], pos: usize) -> usize {
        let mut p = pos;
        while let Some((start, _)) = Self::containing_hidden_range(hidden_ranges, p) {
            if start == 0 {
                return 0;
            }
            p = crate::view::folding::indent_folding::line_start_byte_or_floor(buffer, start - 1);
        }
        p
    }

    /// Walk `lines` rendered rows down from `start`, skipping collapsed bodies.
    fn walk_down_visible_lines(
        buffer: &mut Buffer,
        hidden_ranges: &[(usize, usize)],
        start: usize,
        lines: usize,
    ) -> usize {
        let mut position = Self::skip_hidden_forward(hidden_ranges, start);
        for _ in 0..lines {
            let mut iter = buffer.line_iterator(position, 80);
            if iter.next_line().is_none() {
                break;
            }
            position = Self::skip_hidden_forward(hidden_ranges, iter.current_position());
        }
        position
    }

    /// Walk `lines` rendered rows up from `start`, collapsing each hidden
    /// body to the single header row it draws.
    fn walk_up_visible_lines(
        buffer: &mut Buffer,
        hidden_ranges: &[(usize, usize)],
        start: usize,
        lines: usize,
    ) -> usize {
        let mut position = Self::visible_row_start(buffer, hidden_ranges, start);
        for _ in 0..lines {
            let mut iter = buffer.line_iterator(position, 80);
            if iter.prev().is_none() {
                return 0;
            }
            let pos = iter.current_position();
            position = Self::visible_row_start(buffer, hidden_ranges, pos);
        }
        position
    }

    /// Mark viewport to skip sync on next resize (used after session restore)
    pub fn set_skip_resize_sync(&mut self) {
        self.skip_resize_sync = true;
    }

    /// Check and clear the skip_resize_sync flag
    /// Returns true if sync should be skipped
    pub fn should_skip_resize_sync(&mut self) -> bool {
        let skip = self.skip_resize_sync;
        self.skip_resize_sync = false;
        skip
    }

    /// Mark viewport to skip ensure_visible on next render
    /// This is used after scroll actions to prevent the scroll from being undone
    pub fn set_skip_ensure_visible(&mut self) {
        tracing::trace!("set_skip_ensure_visible: holding the view");
        self.ensure_visible = EnsureVisible::Hold;
    }

    /// Check if ensure_visible should be skipped (does NOT consume the flag)
    /// Returns true if ensure_visible should be skipped
    pub fn should_skip_ensure_visible(&self) -> bool {
        self.ensure_visible.holds_all()
    }

    /// Hold the rows while the cursor stays at `head`, but let the
    /// horizontal scroll follow it (see [`EnsureVisible::HoldRows`]).
    /// Replaces a full hold.
    pub fn hold_rows_while_head_at(&mut self, head: usize) {
        self.ensure_visible = EnsureVisible::HoldRows { head };
    }

    /// Keep the cursor's row in the middle of the pane while the cursor
    /// stays at `head` (see [`EnsureVisible::Center`]). Replaces a hold.
    pub fn center_while_head_at(&mut self, head: usize) {
        self.ensure_visible = EnsureVisible::Center { head };
    }

    /// The row the view should start at for the cursor's row, counted in the
    /// same rows as `top_row`, or `None` when the view is fine where it is:
    /// the cursor's row in the middle while a recenter holds
    /// ([`EnsureVisible::Center`]), else just enough scroll to keep `margin`
    /// rows between it and either edge. The rule both placements, wrapped
    /// and flat, apply.
    fn row_target_top(
        &self,
        cursor_byte: usize,
        cursor_row: usize,
        top_row: usize,
        margin: usize,
        viewport_height: usize,
    ) -> Option<usize> {
        if self.ensure_visible == (EnsureVisible::Center { head: cursor_byte }) {
            return Some(cursor_row.saturating_sub(viewport_height / 2));
        }
        if cursor_row < top_row + margin {
            Some(cursor_row.saturating_sub(margin))
        } else if cursor_row + margin + 1 > top_row + viewport_height {
            Some((cursor_row + margin + 1).saturating_sub(viewport_height))
        } else {
            None
        }
    }

    /// End a row hold or a centring the cursor has left: what set it is
    /// over, and something else moved the cursor. Run by a placement before
    /// it asks whether the rows are held.
    fn spend_row_hold(&mut self, cursor_byte: usize) {
        if let EnsureVisible::HoldRows { head } | EnsureVisible::Center { head } =
            self.ensure_visible
        {
            if head != cursor_byte {
                self.ensure_visible = EnsureVisible::Follow;
            }
        }
    }

    /// Let the next placement bring the cursor into view again: a key press
    /// or a jump is new intent, which no earlier scroll may suppress.
    pub fn clear_skip_ensure_visible(&mut self) {
        self.ensure_visible = EnsureVisible::Follow;
    }

    /// What a key press does to the view's hold, before the key runs.
    ///
    /// A scroll's full hold ends: the key is new intent, and the cursor it
    /// acts on must come back into view. A row hold stays, because it ends by
    /// itself as soon as the cursor leaves the pointer's head: a key that
    /// moves the cursor then gets the scroll-off margin, like any keyboard
    /// motion, and a key that does not (Esc, a save, a toggle) leaves the
    /// rows the user pointed at where they are. Clearing it here made the
    /// first key after a click or drag on an edge row scroll the view by the
    /// margin whatever it was (#3407).
    pub fn release_hold_for_key(&mut self) {
        if self.ensure_visible.holds_all() {
            self.ensure_visible = EnsureVisible::Follow;
        }
    }

    /// Set the scroll offset
    pub fn set_scroll_offset(&mut self, offset: usize) {
        self.scroll_offset = offset;
    }

    /// Update terminal dimensions
    pub fn resize(&mut self, width: u16, height: u16) {
        self.width = width;
        self.height = height;
    }

    /// Effective wrap width for compose-aware scroll math.  Returns
    /// the viewport width clamped to `compose_width` when set.  The
    /// renderer wraps at this width; scroll math must match or
    /// `max_scroll_row` ends up wrong on wide viewports with a narrow
    /// page width.
    ///
    /// Also capped by `wrap_column`, as the renderer caps it — see
    /// [`Self::wrap_area_width`], which is why this needs the pane's
    /// `gutter_width`.
    #[inline]
    pub fn effective_width(&self, gutter_width: usize) -> u16 {
        let width = match self.compose_width {
            Some(cw) => cw.min(self.width).max(1),
            None => self.width,
        };
        self.wrap_area_width(width as usize, gutter_width) as u16
    }

    /// The width a wrapped row is laid out in, gutter included, for a pane
    /// `width` columns wide whose gutter is `gutter_width` columns.
    ///
    /// `wrap_column` counts *text* columns, the way a fill column does in
    /// other editors: `wrap_column: 80` fits 80 characters on a row whatever
    /// the gutter's width (issue #3405). So the area is capped at the gutter,
    /// plus `wrap_column`, plus the one column every wrapped row keeps free
    /// for the end-of-line cursor (see `WrapConfig::new` and
    /// `view_data::effective_wrap_width`). A pane narrower than that wraps
    /// at its own width, as without `wrap_column`.
    ///
    /// The one statement of what `wrap_column` does to the wrap. The
    /// renderer (`view_data::effective_wrap_width`) and every scroll and
    /// visibility count (`make_wrap_config`, the wrap index geometry, the
    /// scrollbar) go through here; when the renderer honoured `wrap_column`
    /// and the scroll math did not, a line that wrapped on screen counted as
    /// one row, and the cursor walked off the bottom of the view (issue
    /// #3294). Terminal-grid wrap keeps its grid width in `wrap_column` and
    /// reads it through [`Self::grid_cols`] instead, so it is not capped here.
    #[inline]
    pub fn wrap_area_width(&self, width: usize, gutter_width: usize) -> usize {
        match self.wrap_column {
            Some(col) if !self.grid_wrap => col
                .saturating_add(gutter_width)
                .saturating_add(Self::EOL_CURSOR_COLUMNS)
                .min(width),
            _ => width,
        }
    }

    /// Columns a wrapped row keeps free past its last character, where the
    /// cursor sits at the end of a full row.
    const EOL_CURSOR_COLUMNS: usize = 1;

    /// Get the number of visible lines
    pub fn visible_line_count(&self) -> usize {
        self.height as usize
    }

    /// The gutter's width for `buffer` — see the free [`gutter_width`], which
    /// is the one statement of it — with this pane's separator setting.
    pub fn gutter_width(&self, buffer: &Buffer) -> usize {
        gutter_width(buffer, self.gutter_separator)
    }

    /// Smallest read budget [`row_budget_bytes`](Self::row_budget_bytes) will
    /// hand out. Below a few KB the bounded read stops paying for itself.
    const MIN_ROW_BUDGET_BYTES: usize = 4096;

    /// Bytes-per-column headroom in [`row_budget_bytes`](Self::row_budget_bytes).
    ///
    /// Four bytes is the densest UTF-8 spends on a one-column character;
    /// doubling that lands the prefix past `cap` rows rather than exactly on
    /// the boundary, where it would fall through to the whole-line path.
    const ROW_BUDGET_BYTES_PER_COLUMN: usize = 8;

    /// How many bytes of a logical line are worth reading to decide whether it
    /// wraps past `cap` visual rows.
    ///
    /// Hard-capped at [`MAX_LINE_BYTES`], for two independent reasons. `cap` is
    /// not always screen-bounded — two callers add `top_view_line_offset`, which
    /// grows without limit as you page into one enormous line — so an uncapped
    /// budget would ask for tens of megabytes a keystroke, worse than the
    /// whole-line read it replaces since a saturating count is not cached. And
    /// `LineIterator` decodes each piece separately, so a budget spanning
    /// several would take a lossy cut at every boundary instead of the single
    /// one [`next_line_visual_rows_capped`](Self::next_line_visual_rows_capped)
    /// allows a row of slack for.
    ///
    /// A budget, not a proof: a `cap` too large for 100 KB to settle, or
    /// pathologically narrow content, falls through to the whole-line read —
    /// which is what this did before the cap existed, and is still cached.
    fn row_budget_bytes(cap: usize, wrap_config: &WrapConfig) -> usize {
        let width = wrap_config
            .grid_cols
            .unwrap_or_else(|| {
                wrap_config
                    .first_line_width
                    .saturating_add(wrap_config.gutter_width)
            })
            .max(1);
        cap.saturating_mul(width)
            .saturating_mul(Self::ROW_BUDGET_BYTES_PER_COLUMN)
            .clamp(Self::MIN_ROW_BUDGET_BYTES, MAX_LINE_BYTES)
    }

    /// Visual rows of the next logical line, saturating at `cap`.
    ///
    /// Returns `(line_start, rows, line_end)`. When `line_end` is `Some`,
    /// `rows` is the line's exact row count and `iter` sits on the next line,
    /// exactly as if the caller had used `next_logical_line` itself. When it
    /// is `None` the line was shown to reach `cap` rows from a bounded prefix:
    /// `rows` is reported as `cap`, and `iter` is parked mid-line and must not
    /// be advanced again — every caller has its answer at that point and
    /// returns.
    ///
    /// Scroll math never needs more than a viewport's worth of rows out of one
    /// line; counting them unconditionally wrapped all 53 MB of a single-line
    /// file, several times, before the first frame (issue #1806).
    fn next_line_visual_rows_capped(
        iter: &mut crate::primitives::line_iterator::LineIterator<'_>,
        cap: usize,
        wrap_config: &WrapConfig,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        cache: Option<(&mut crate::view::line_wrap_cache::RowCountCache, u64)>,
    ) -> Option<(usize, usize, Option<usize>)> {
        let cap = cap.max(1);
        let budget = Self::row_budget_bytes(cap, wrap_config);
        let (line_start, mut content, complete) = iter.next_logical_line_budgeted(budget)?;

        if !complete {
            // Sound because word wrap is greedy left to right: appending text
            // never removes a wrap, so a prefix filling `cap` rows means the
            // whole line does. Not cached — the count is a floor, not the
            // line's height.
            //
            // A row of slack for the byte cut: a character split across it
            // decodes to replacement characters a column or two wider, which
            // can add a row the real line lacks. Exactly one such cut, since
            // `row_budget_bytes` never exceeds one `LineIterator` piece.
            //
            // The prefix ends where the *reader* stopped, not where the decoded
            // string does — U+FFFD is wider than what it replaces, so
            // `content.len()` would pull in soft breaks and virtual lines from
            // beyond the prefix.
            let prefix_end = iter.current_position();
            let rows = Self::count_visual_rows_for_line(
                line_start,
                prefix_end,
                content.trim_end_matches(['\n', '\r']),
                wrap_config,
                soft_breaks,
                virtual_lines,
                None,
            );
            if rows > cap {
                return Some((line_start, cap, None));
            }
            // The budget didn't settle it: pay for the whole line, as before.
            iter.finish_logical_line(&mut content);
        }

        let line_end = iter.current_position();
        let rows = Self::count_visual_rows_for_line(
            line_start,
            line_end,
            content.trim_end_matches(['\n', '\r']),
            wrap_config,
            soft_breaks,
            virtual_lines,
            cache,
        );
        Some((line_start, rows, Some(line_end)))
    }

    /// Count visual rows for a single logical line, accounting for plugin soft
    /// breaks (e.g. markdown_compose's hanging-indent wrapping).
    ///
    /// `soft_breaks` is a sorted slice of `(byte_position, indent)` pairs
    /// describing plugin-injected line breaks.  When any fall in
    /// `[line_start, line_end)` we run the renderer's full wrap pipeline
    /// per soft-break-bounded segment (`apply_soft_breaks` →
    /// `apply_wrapping_transform`) so the scroll math agrees row-for-row
    /// with the rendered output even when individual segments still
    /// need word-wrap (markdown_compose's wide tables, very long
    /// paragraphs).  Without breaks we run word-wrap on the whole line.
    ///
    /// Lock-step with the renderer (see `apply_soft_breaks` /
    /// `apply_wrapping_transform` in `split_rendering::transforms`).
    fn count_visual_rows_for_line(
        line_start: usize,
        line_end: usize,
        line_text: &str,
        wrap_config: &WrapConfig,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        cache: Option<(&mut crate::view::line_wrap_cache::RowCountCache, u64)>,
    ) -> usize {
        // Plugin virtual lines (e.g. markdown_compose's `┌─┬─┐` table
        // borders) draw real rows the renderer paints; without them
        // here, mouse wheel / PageDown clamp short of the buffer's
        // tail.
        let v_lo = virtual_lines.partition_point(|p| *p < line_start);
        let v_hi = virtual_lines.partition_point(|p| *p < line_end);
        let extra_virtual_rows = v_hi - v_lo;
        // Terminal-grid wrap: exact-column count, allocation-free. Soft
        // breaks / the shared cache don't apply to terminal buffers, and
        // the count is cheap enough to recompute per call (fresh#2649).
        if let Some(cols) = wrap_config.grid_cols {
            return crate::view::line_wrap_cache::count_visual_rows_for_text_grid(line_text, cols)
                as usize
                + extra_virtual_rows;
        }
        let lo = soft_breaks.partition_point(|p| p.0 < line_start);
        let hi = soft_breaks.partition_point(|p| p.0 < line_end);
        let line_breaks = &soft_breaks[lo..hi];
        if !line_breaks.is_empty() {
            // Run the renderer's full pipeline per segment so segments
            // that still need word-wrap (long paragraph text after a
            // narrow soft-break wrap) are counted at their true row
            // count, not assumed to be one row each.  Skips the cache
            // (the count is already cheap and the soft-break-aware
            // helper isn't keyed for the per-line cache).
            let effective_width = wrap_config
                .first_line_width
                .saturating_add(wrap_config.gutter_width)
                .max(2);
            return crate::view::line_wrap_cache::count_visual_rows_for_text_with_soft_breaks(
                line_text,
                line_start,
                line_breaks,
                effective_width,
                wrap_config.gutter_width,
                wrap_config.hanging_indent,
                wrap_config.tab_size,
            ) as usize
                + extra_virtual_rows;
        }
        {
            // Run the renderer's wrap function on a single-Text-token view of
            // the line.  This matches `apply_wrapping_transform`'s word-
            // boundary semantics and uses the same effective width the
            // renderer uses — no more char-wrap-vs-word-wrap drift.
            // See docs/internal/line-wrap-cache-plan.md.
            // `apply_wrapping_transform`'s available text width is
            //   effective_width - gutter_width
            // where `effective_width` is the value passed as its
            // `content_width` parameter.
            //
            // We want the inner `available_width` to equal
            // `wrap_config.first_line_width` — that IS the text column
            // budget the renderer uses (its content_width is
            // `viewport.width - 1` for EOL-cursor reservation, and
            // viewport.width already excludes the scrollbar; WrapConfig
            // happens to encode the same end result because its caller
            // doubles the scrollbar subtraction).
            //
            // So: effective_width = first_line_width + gutter_width.
            let effective_width = wrap_config
                .first_line_width
                .saturating_add(wrap_config.gutter_width)
                .max(2);

            // The viewport-local cache is a count-only memoization for
            // the scroll hot paths — it holds row counts, not layout.
            // The cross-consumer cache on `EditorState` is the one that
            // holds real `ViewLine`s from the full pipeline.
            let compute = || {
                crate::view::line_wrap_cache::count_visual_rows_for_text(
                    line_text,
                    effective_width,
                    wrap_config.gutter_width,
                    wrap_config.hanging_indent,
                    wrap_config.tab_size,
                )
            };
            // The cache is keyed by `line_start`, so an entry is only
            // reusable if `line_text` really is that whole line. Callers
            // that pass a prefix (cursor-row math) or a `LineIterator`
            // piece cut at the read budget would otherwise store a short
            // count under the line's key and every later lookup — from
            // the wheel, the scrollbar clamp, ensure-visible — would read
            // it back (issue #2843: a 100 KB piece of a 441 KB line
            // cached 916 rows for a 4130-row line). Trailing `\r\n` is
            // trimmed off `line_text`, hence the 2-byte slack.
            let covers_whole_line = line_text.len() + 2 >= line_end.saturating_sub(line_start);
            if let Some((cache, pipeline_inputs_ver)) = cache.filter(|_| covers_whole_line) {
                use crate::view::line_wrap_cache::{CacheViewMode, LineWrapKey};
                let key = LineWrapKey {
                    pipeline_inputs_version: pipeline_inputs_ver,
                    view_mode: CacheViewMode::Source,
                    line_start,
                    effective_width: effective_width as u32,
                    gutter_width: wrap_config.gutter_width as u16,
                    wrap_column: None,
                    hanging_indent: wrap_config.hanging_indent,
                    tab_size: wrap_config.tab_size.min(u16::MAX as usize) as u16,
                    line_wrap_enabled: true,
                    // Grid mode returns before this cache path.
                    grid_wrap: false,
                    // Scroll math is cursor-blind by convention (matches
                    // `WrapIndex` and its own cursor-free inputs).
                    cursor_sig: 0,
                };
                return cache.get_or_insert_with(key, compute) as usize + extra_virtual_rows;
            }
            compute() as usize + extra_virtual_rows
        }
    }
}

impl Viewport {
    /// Source byte of the visual row currently shown at the top of the
    /// viewport, accounting for `top_view_line_offset` rows into the
    /// soft-wrapped logical line at `top_byte`.
    ///
    /// Mirrors the scroll primitives' notion of position: `scroll_*_visual`
    /// keep `top_byte` at a logical-line start and stash the wrap-segment
    /// index in `top_view_line_offset`.  PageUp/PageDown need the *byte* of
    /// that row to land the cursor where the user is looking; using
    /// `top_byte` alone teleports the cursor to the logical-line start,
    /// which on a single hugely-wrapped file is the very top of the buffer.
    ///
    /// Returns `top_byte` when the offset is 0, when wrapping is off, or
    /// when plugin soft-breaks / virtual lines intersect the line (those
    /// rows aren't plain word-wrap segments — their byte mapping is owned
    /// by the render pipeline, so we conservatively defer to `top_byte`).
    pub fn top_visual_row_source_byte(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        hidden_ranges: &[(usize, usize)],
    ) -> usize {
        if !self.line_wrap_enabled || self.top_view_line_offset() == 0 {
            return self.top_byte();
        }

        let line_start = self.top_byte();
        let offset = self.top_view_line_offset();

        // Walk the rows as one continuous run. Wrapping each `MAX_LINE_BYTES`
        // read piece on its own restarts the machine at column 0 and re-measures
        // a hanging indent from mid-line content, so it gained a row per piece
        // against `top_view_line_offset`, which is counted over the joined line.
        let rule = self.wrap_rule(buffer);
        let folds = Self::fold_skip(hidden_ranges);
        let starts = crate::view::row_walk::row_starts_from(
            buffer,
            line_start,
            rule,
            offset.saturating_add(1),
            &folds,
        );
        let walk_end = starts.last().copied().unwrap_or(line_start);

        // Plugin soft-breaks and virtual rows make `top_view_line_offset` count
        // rows that are not plain word-wrap segments; their byte mapping lives
        // in the render pipeline, so defer to the old behaviour for such lines.
        // Tested over the span actually walked — asking where the logical line
        // *ends* would read all of it, which is the cost this branch removes.
        let touches_soft_break = soft_breaks
            .iter()
            .any(|(p, _)| *p >= line_start && *p <= walk_end);
        let touches_virtual = virtual_lines
            .iter()
            .any(|p| *p >= line_start && *p <= walk_end);
        if touches_soft_break || touches_virtual {
            return self.top_byte();
        }

        starts.get(offset).copied().unwrap_or(walk_end)
    }

    /// The byte a page motion lands the caret on: on the row `rows` rows
    /// below the row that starts at `from` (the new top row), at visual
    /// column `goal_col` of that row, or at the row's end when the row is
    /// shorter — past its last character on a row a wrap broke inside a run,
    /// where `End` and a click past the row's content leave the cursor too.
    ///
    /// Walks the rows the frame draws (`row_walk`, over the same collapsed
    /// folds), so the caret lands on the screen row asked for. Plugin soft
    /// breaks and virtual lines are invisible to the walk, as they are to
    /// [`Self::top_visual_row_source_byte`], and shift the landing by the
    /// rows they add. The column is counted as the vertical motions' own
    /// off-screen fallback counts it: a continuation row's hanging indent is
    /// padding before its text.
    pub fn byte_at_row_below(
        &mut self,
        buffer: &mut Buffer,
        from: usize,
        rows: usize,
        goal_col: usize,
        hidden_ranges: &[(usize, usize)],
    ) -> usize {
        use crate::primitives::display_width::byte_offset_at_visual_column;
        use crate::view::row_walk;
        use crate::view::wrap_machine::WrapRule;

        let rule = if self.grid_wrap || self.line_wrap_enabled {
            self.wrap_rule(buffer)
        } else {
            WrapRule::Chop {
                chars: crate::view::ui::split_rendering::MAX_SAFE_LINE_WIDTH,
            }
        };
        let folds = Self::fold_skip(hidden_ranges);
        let starts = row_walk::row_starts_from(buffer, from, rule, rows.saturating_add(2), &folds);
        let idx = rows.min(starts.len().saturating_sub(1));
        let row_start = starts.get(idx).copied().unwrap_or(from);
        let next_row = starts.get(idx + 1).copied();

        // The row's text, cut at its line's end.
        let read_end = next_row
            .unwrap_or_else(|| row_start.saturating_add(MAX_LINE_BYTES))
            .min(buffer.len());
        let bytes = buffer.slice_bytes(row_start..read_end);
        let Ok(text) = std::str::from_utf8(&bytes) else {
            return row_start;
        };
        let (text, row_continues) = match text.find(['\n', '\r']) {
            Some(end) => (&text[..end], false),
            // No line break before the next row: the line wraps there, and the
            // next row draws the byte it starts with.
            None => (text, next_row.is_some()),
        };
        // Where the row ends: past its last character, except where the wrap
        // consumed a separator there (`row_walk::continued_row_end`). Clamping
        // to the last character's own byte instead left a page motion ON that
        // character while `End`, a click past the row and a vertical step all
        // go past it (issue #4073).
        let row_end = if row_continues {
            row_walk::continued_row_end(text)
        } else {
            text.len()
        };
        let indent = row_walk::carry_at(buffer, row_start, rule).line_indent;
        let offset = byte_offset_at_visual_column(text, goal_col.saturating_sub(indent));
        row_start + offset.min(row_end)
    }

    /// Scroll by `delta` visual rows using the wrap index — the whole of wheel
    /// scrolling, as arithmetic.
    ///
    /// Replaces what `scroll_up_visual` / `scroll_down_visual` /
    /// `apply_visual_scroll_limit` do by reading text: each of those walks the
    /// logical line counting wrap segments, so a wheel event on a file that is
    /// one enormous line reads and re-decodes that line twice. Here the index
    /// already knows which row is where, so nothing is read at all.
    ///
    /// The viewport keeps its `(top_byte, top_view_line_offset)` pair; the new
    /// absolute row is converted back through `byte_of_row`.
    pub fn scroll_visual_rows(
        &mut self,
        index: &crate::view::wrap_index::WrapIndex,
        buffer: &Buffer,
        delta: isize,
    ) {
        let top_line = buffer.get_line_number(self.top_byte());
        let top_row =
            index.line_first_row(top_line) as isize + self.top_view_line_offset() as isize;
        let total = index.total_rows() as isize;
        let max_top = (total - self.visible_line_count() as isize).max(0);
        let new_top = (top_row + delta).clamp(0, max_top);
        if new_top == top_row {
            return;
        }
        let (line, rows_into) = index.anchor_of_row(buffer, new_top as u32);
        self.set_top_byte(buffer.line_start_offset(line).unwrap_or(0));
        self.set_top_view_line_offset(rows_into);
    }

    /// Scroll an unwrapped pane by `delta` of the rows `rows` counts, its
    /// virtual lines' rows included — the arithmetic
    /// [`Self::scroll_visual_rows`] does off the wrap index, for a pane that
    /// may have none.
    pub fn scroll_flat_rows(
        &mut self,
        rows: &crate::view::flat_rows::FlatRows<'_>,
        buffer: &Buffer,
        delta: isize,
    ) {
        let top_line = buffer.get_line_number(self.top_byte());
        let top = rows.first_row(top_line) + self.top_view_line_offset();
        let max_top = rows
            .max_top(self.visible_line_count())
            .max(top.min(rows.total_rows()));
        let new_top = top.saturating_add_signed(delta).min(max_top);
        let (line, offset) = rows.locate(new_top);
        self.set_top_byte(buffer.line_start_offset(line).unwrap_or(0));
        self.set_top_view_line_offset(offset);
    }

    /// Scroll up by N lines (byte-based)
    /// When line_wrap_enabled is true, scrolls by visual rows instead of logical lines
    ///
    /// `soft_breaks` is a sorted slice of plugin-injected break byte positions.
    /// Pass an empty slice when there are no plugin breaks (raw mode, etc.).
    ///
    /// `hidden_ranges` holds `(start_byte, end_byte)` for collapsed folds so the
    /// walk counts rendered rows, not logical lines. Without it a page of scroll
    /// budget is spent on lines nobody can see and the viewport barely moves.
    pub fn scroll_up(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        hidden_ranges: &[(usize, usize)],
        lines: usize,
    ) {
        if self.line_wrap_enabled {
            self.scroll_up_visual(buffer, soft_breaks, virtual_lines, hidden_ranges, lines);
        } else {
            let new_position = if hidden_ranges.is_empty() {
                // With wrap off a row is a logical line, so scrolling by rows
                // is walking line starts. Walking the *reader* instead hands
                // back the previous piece of the line the viewport is already
                // on, and its backward search gives up after 64 KB — so a page
                // up on a file that is one long line moved the top by that
                // bound rather than by a screenful of anything.
                let mut pos = self.top_byte();
                for _ in 0..lines {
                    if pos == 0 {
                        break;
                    }
                    match buffer.prev_line_start_within(pos - 1, CLAMP_SCAN_BYTES) {
                        Some(prev) => pos = prev,
                        None => break,
                    }
                }
                pos
            } else {
                Self::walk_up_visible_lines(buffer, hidden_ranges, self.top_byte(), lines)
            };
            self.set_top_byte_with_limit(buffer, soft_breaks, virtual_lines, new_position);
        }
    }

    /// Vertically center the viewport on `position`.
    ///
    /// In wrap mode this centers the *visual row* containing `position`,
    /// not its logical line: wrapped lines above the target (and a target
    /// buried deep inside one long wrapped line) are counted in real
    /// visual rows so the match lands mid-pane. Centering by logical line
    /// (the naive `line - height/2`) drifts badly in heavily-wrapped files
    /// because each logical line above can occupy many rows.
    ///
    /// Soft breaks / virtual lines are assumed absent (the Live Grep
    /// preview's only caller loads plain file buffers), so an empty slice
    /// is passed to the visual-row scroll.
    pub fn center_on_position(&mut self, buffer: &mut Buffer, position: usize) {
        let half = self.visible_line_count() / 2;

        if !self.line_wrap_enabled {
            // Unwrapped: one visual row per logical line, so walk back
            // `half` logical lines from the target.
            let mut iter = buffer.line_iterator(position, 80);
            for _ in 0..half {
                if iter.prev().is_none() {
                    break;
                }
            }
            self.set_top_byte(iter.current_position());
            self.set_top_view_line_offset(0);
            return;
        }

        // Wrapped: find which visual row inside its logical line the
        // target sits on, anchor the viewport top to that row, then
        // scroll up `half` real visual rows (which walks back through any
        // wrapped lines above).
        let line = buffer.get_line_number(position);
        let line_start = buffer.line_start_offset(line).unwrap_or(position);
        let wrap_config = self.make_wrap_config(buffer);
        let match_row_in_line = if position > line_start {
            let prefix = buffer
                .get_text_range_mut(line_start, position - line_start)
                .ok()
                .and_then(|b| String::from_utf8(b).ok())
                .unwrap_or_default();
            // Rows the pre-match text occupies; the target is on the last
            // of them (`saturating_sub(1)` maps a 1-row prefix to row 0).
            Self::count_visual_rows_for_line(
                line_start,
                position,
                &prefix,
                &wrap_config,
                &[],
                &[],
                None,
            )
            .saturating_sub(1)
        } else {
            0
        };

        self.set_top_byte(line_start);
        self.set_top_view_line_offset(match_row_in_line);
        self.scroll_up(buffer, &[], &[], &[], half);
    }

    /// Scroll down by N lines (byte-based)
    /// When line_wrap_enabled is true, scrolls by visual rows instead of logical lines
    ///
    /// `soft_breaks` is a sorted slice of plugin-injected break byte positions.
    /// Pass an empty slice when there are no plugin breaks (raw mode, etc.).
    ///
    /// `hidden_ranges` holds `(start_byte, end_byte)` for collapsed folds so the
    /// walk counts rendered rows, not logical lines. Without it a page of scroll
    /// budget is spent on lines nobody can see and the viewport barely moves.
    pub fn scroll_down(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        hidden_ranges: &[(usize, usize)],
        lines: usize,
    ) {
        if self.line_wrap_enabled {
            self.scroll_down_visual(buffer, soft_breaks, virtual_lines, hidden_ranges, lines);
        } else {
            let new_position = if hidden_ranges.is_empty() {
                // The mirror of `scroll_up`: line starts, not the reader's
                // pieces. A piece boundary is a read budget, so paging down a
                // file that is one long line moved the viewport a hundred
                // kilobytes per row — the pane's height times a constant, and
                // nothing to do with the document.
                let mut pos = self.top_byte();
                for _ in 0..lines {
                    match buffer.next_line_start_within(pos, CLAMP_SCAN_BYTES) {
                        Some(next) => pos = next,
                        None => break,
                    }
                }
                pos
            } else {
                Self::walk_down_visible_lines(buffer, hidden_ranges, self.top_byte(), lines)
            };
            self.set_top_byte_with_limit(buffer, soft_breaks, virtual_lines, new_position);
        }
    }

    /// Scroll up by N visual rows (for line-wrapped content)
    /// This counts wrapped segments, not logical lines
    fn scroll_up_visual(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        hidden_ranges: &[(usize, usize)],
        visual_rows: usize,
    ) {
        if visual_rows == 0 {
            return;
        }

        // Addressed by byte: scrolling reads the rows it moves over and nothing
        // else. The walk below counts from the logical line's start, which on a
        // one-line file is every row above the viewport.
        if crate::view::row_walk::addresses_rows_by_byte(buffer, self.line_wrap_enabled) {
            let rule = self.wrap_rule(buffer);
            let folds = Self::fold_skip(hidden_ranges);
            let top = self.top_byte();
            let new_top =
                crate::view::row_walk::row_start_before(buffer, top, visual_rows, rule, &folds);
            self.set_anchored_top(buffer, rule, &folds, new_top);
            return;
        }

        let buffer_version = buffer.version();
        let wrap_config = self.make_wrap_config(buffer);

        // We need to move backwards through visual rows
        // Start from current top_byte and count backwards
        let mut rows_remaining = visual_rows;
        let mut current_byte = self.top_byte();

        // First, check if we have a top_view_line_offset (mid-line position)
        // If so, we can scroll up within the current line first
        if self.top_view_line_offset() > 0 {
            let rows_in_offset = self.top_view_line_offset().min(rows_remaining);
            self.set_top_view_line_offset(self.top_view_line_offset() - rows_in_offset);
            rows_remaining -= rows_in_offset;
            if rows_remaining == 0 {
                return;
            }
        }

        // Now scroll backwards through logical lines, counting visual rows
        let mut iter = buffer.line_iterator(current_byte, 80);

        while rows_remaining > 0 {
            // Move to previous line
            if iter.prev().is_none() {
                // Hit beginning of buffer
                self.set_top_byte(0);
                self.set_top_view_line_offset(0);
                return;
            }

            // A collapsed body draws as its header row, so land on the header
            // and charge the whole region one row rather than one per line.
            let raw_start = iter.current_position();
            let line_start = Self::visible_row_start(buffer, hidden_ranges, raw_start);
            iter = buffer.line_iterator(line_start, 80);

            // Get the line content to calculate how many visual rows it has
            let (line_end, line_content) = if let Some((_, content)) = iter.next_logical_line() {
                let end = iter.current_position();
                (end, content.trim_end_matches(['\n', '\r']).to_string())
            } else {
                (line_start, String::new())
            };
            // Move back to the line start position
            iter = buffer.line_iterator(line_start, 80);

            let visual_rows_in_line = Self::count_visual_rows_for_line(
                line_start,
                line_end,
                &line_content,
                &wrap_config,
                soft_breaks,
                virtual_lines,
                Some((&mut self.wrap_row_cache, buffer_version)),
            );

            if visual_rows_in_line >= rows_remaining {
                // This line has enough visual rows to satisfy the remaining scroll
                // Position at the appropriate segment within this line
                self.set_top_byte(line_start);
                self.set_top_view_line_offset(visual_rows_in_line - rows_remaining);
                return;
            }

            // This line doesn't have enough rows, continue to previous line
            rows_remaining -= visual_rows_in_line;
            current_byte = line_start;
        }

        self.set_top_byte(current_byte);
        self.set_top_view_line_offset(0);
    }

    /// Scroll down by N visual rows (for line-wrapped content)
    /// This counts wrapped segments, not logical lines
    fn scroll_down_visual(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        hidden_ranges: &[(usize, usize)],
        visual_rows: usize,
    ) {
        if visual_rows == 0 {
            return;
        }

        // Mirror of `scroll_up_visual`'s anchored branch.
        if crate::view::row_walk::addresses_rows_by_byte(buffer, self.line_wrap_enabled) {
            let rule = self.wrap_rule(buffer);
            let folds = Self::fold_skip(hidden_ranges);
            let top = self.top_byte();
            let new_top =
                crate::view::row_walk::row_start_after(buffer, top, rule, visual_rows, &folds);
            self.set_anchored_top(buffer, rule, &folds, new_top);
            return;
        }

        let buffer_version = buffer.version();
        let wrap_config = self.make_wrap_config(buffer);
        let buffer_len = buffer.len();

        let mut rows_remaining = visual_rows;
        let current_top = self.top_byte();
        let mut iter = buffer.line_iterator(current_top, 80);

        // First, handle any existing top_view_line_offset
        // Get current line's visual row count to see how many rows are left in
        // it. Only `top_view_line_offset + rows_remaining + 1` rows can change
        // the outcome below, so the count stops there — a line taller than that
        // absorbs the whole scroll wherever its real bottom is.
        let current_visual_rows = match Self::next_line_visual_rows_capped(
            &mut iter,
            self.top_view_line_offset() + rows_remaining + 1,
            &wrap_config,
            soft_breaks,
            virtual_lines,
            Some((&mut self.wrap_row_cache, buffer_version)),
        ) {
            Some((_, rows, _)) => rows,
            // Past the end of the buffer: no line to count, which the row
            // counter has always reported as the one row an empty line draws.
            None => 1,
        };
        // Reset iterator to start of this line for later use
        iter = buffer.line_iterator(current_top, 80);
        let rows_left_in_current = current_visual_rows.saturating_sub(self.top_view_line_offset());

        if rows_remaining < rows_left_in_current {
            // Can satisfy scroll within current line, but we still
            // need to reclamp: if the current line is the last line
            // of the buffer, advancing `top_view_line_offset` can push
            // the viewport past the point where it can be filled with
            // real content, leaving past-EOF `~` rows below.
            self.set_top_view_line_offset(self.top_view_line_offset() + rows_remaining);
            self.apply_visual_scroll_limit(buffer, soft_breaks, virtual_lines, &wrap_config);
            return;
        }

        // Move past the current line
        rows_remaining -= rows_left_in_current;
        self.set_top_view_line_offset(0);

        // Move to next line
        if iter.next_logical_line().is_none() {
            // Already at end of buffer
            return;
        }

        // Continue scrolling through subsequent lines
        loop {
            let raw_start = iter.current_position();
            let line_start = Self::skip_hidden_forward(hidden_ranges, raw_start);
            if line_start != raw_start {
                // Collapsed body: no rows drawn, so step past it for free.
                iter = buffer.line_iterator(line_start, 80);
            }

            // Starting a new line iterator at EOF can rewind to the last
            // line and count its wrapped virtual rows a second time.
            if line_start >= buffer_len {
                let (byte, offset) = self.find_max_visual_scroll_position(
                    buffer,
                    soft_breaks,
                    virtual_lines,
                    &wrap_config,
                    self.visible_line_count().max(1),
                );
                self.set_top_byte(byte);
                self.set_top_view_line_offset(offset);
                return;
            }

            let Some((_, visual_rows_in_line, _)) = Self::next_line_visual_rows_capped(
                &mut iter,
                rows_remaining + 1,
                &wrap_config,
                soft_breaks,
                virtual_lines,
                Some((&mut self.wrap_row_cache, buffer_version)),
            ) else {
                // End of buffer
                self.set_top_byte_with_limit(buffer, soft_breaks, virtual_lines, line_start);
                return;
            };

            if rows_remaining < visual_rows_in_line {
                // This line has enough visual rows to satisfy the scroll
                self.set_top_byte(line_start);
                self.set_top_view_line_offset(rows_remaining);
                // Apply visual-row-aware scroll limit
                self.apply_visual_scroll_limit(buffer, soft_breaks, virtual_lines, &wrap_config);
                return;
            }

            // Not enough rows in this line, continue to next
            rows_remaining -= visual_rows_in_line;

            if rows_remaining == 0 && iter.current_position() < buffer_len {
                // Exactly consumed this line, position at start of next
                let next_pos = iter.current_position();
                self.set_top_byte(next_pos);
                self.set_top_view_line_offset(0);
                // Apply visual-row-aware scroll limit
                self.apply_visual_scroll_limit(buffer, soft_breaks, virtual_lines, &wrap_config);
                return;
            }
        }
    }

    /// Apply visual-row-aware scroll limit to prevent over-scrolling.
    /// This ensures the viewport is always filled with content when possible.
    /// Returns true if position was adjusted, false if no adjustment needed.
    fn apply_visual_scroll_limit(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        wrap_config: &WrapConfig,
    ) {
        let viewport_height = self.visible_line_count();
        if viewport_height == 0 {
            return;
        }

        let buffer_version = buffer.version();
        // Count visual rows from current position to end of buffer
        let mut visual_rows_remaining = 0;
        let mut iter = buffer.line_iterator(self.top_byte(), 80);
        let top_offset = self.top_view_line_offset();

        // First, count rows in current line (from top_view_line_offset to end).
        // The rows above the offset are scrolled off, so this line has to
        // reach `viewport_height + top_offset` before it can fill the viewport
        // on its own.
        if let Some((_, rows, line_end)) = Self::next_line_visual_rows_capped(
            &mut iter,
            viewport_height + top_offset,
            wrap_config,
            soft_breaks,
            virtual_lines,
            Some((&mut self.wrap_row_cache, buffer_version)),
        ) {
            visual_rows_remaining += rows.saturating_sub(top_offset);
            if line_end.is_none() {
                // Saturated: this line alone fills the viewport.
                return;
            }
        }

        // Count rows in subsequent lines
        while visual_rows_remaining < viewport_height {
            let Some((_, rows, line_end)) = Self::next_line_visual_rows_capped(
                &mut iter,
                viewport_height - visual_rows_remaining,
                wrap_config,
                soft_breaks,
                virtual_lines,
                Some((&mut self.wrap_row_cache, buffer_version)),
            ) else {
                break;
            };
            visual_rows_remaining += rows;

            // Early exit if we have enough rows
            if visual_rows_remaining >= viewport_height {
                return; // No need to adjust
            }
            if line_end.is_none() {
                break;
            }
        }

        // If we don't have enough rows to fill viewport, find the max scroll position
        // and set it directly (instead of calling scroll_up_visual which can be jumpy)
        if visual_rows_remaining < viewport_height {
            // Find the max scroll position by scanning from the beginning
            let (max_byte, max_offset) = self.find_max_visual_scroll_position(
                buffer,
                soft_breaks,
                virtual_lines,
                wrap_config,
                viewport_height,
            );
            self.set_top_byte(max_byte);
            self.set_top_view_line_offset(max_offset);
        }
    }

    /// Find the maximum scroll position that still shows viewport_height visual rows.
    /// Returns (top_byte, top_view_line_offset) for the max scroll position.
    fn find_max_visual_scroll_position(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        wrap_config: &WrapConfig,
        viewport_height: usize,
    ) -> (usize, usize) {
        let buffer_version = buffer.version();
        let buffer_len = buffer.len();
        if buffer_len == 0 {
            return (0, 0);
        }

        // Scan backward from the end to find a starting point, then scan forward.
        // This is O(viewport_height) instead of O(total_lines), avoiding a full-file
        // scan that hangs on large files.
        let scan_start = {
            let mut iter = buffer.line_iterator(buffer_len, 80);
            // Go back 2x viewport_height logical lines — each line produces at least
            // 1 visual row, so this guarantees enough visual rows.
            for _ in 0..(viewport_height * 2) {
                if iter.prev().is_none() {
                    break;
                }
            }
            iter.current_position()
        };

        // Build visual row positions from scan_start to end of file
        let mut positions: Vec<(usize, usize)> = Vec::new();
        let mut iter = buffer.line_iterator(scan_start, 80);
        while let Some((line_start, content)) = iter.next_logical_line() {
            let line_end = iter.current_position();
            let line_content = content.trim_end_matches(['\n', '\r']).to_string();
            let visual_rows_in_line = Self::count_visual_rows_for_line(
                line_start,
                line_end,
                &line_content,
                wrap_config,
                soft_breaks,
                virtual_lines,
                Some((&mut self.wrap_row_cache, buffer_version)),
            );

            for offset in 0..visual_rows_in_line {
                positions.push((line_start, offset));
            }
        }

        let total_rows = positions.len();
        if total_rows <= viewport_height {
            // Everything from scan_start fits — the whole file fits in the viewport
            return (0, 0);
        }

        let max_scroll_row = total_rows - viewport_height;
        positions[max_scroll_row]
    }

    /// Find the view line index that contains a source byte position
    /// Returns the line where the byte falls within its range, not just the first line
    /// starting at or after the byte.
    fn find_view_line_for_byte(&self, view_lines: &[ViewLine], target_byte: usize) -> usize {
        // Find the line that contains the target byte by checking if target is
        // between this line's start and the next line's start
        let mut best_match = 0;

        for (idx, line) in view_lines.iter().enumerate() {
            if let Some(first_source) = line.char_source_bytes.iter().find_map(|m| *m) {
                if first_source <= target_byte {
                    // This line starts at or before target, so it might contain it
                    best_match = idx;
                } else {
                    // This line starts after target, so previous line contains it
                    break;
                }
            }
        }

        // If the cursor is past the last source-mapped byte, check whether there
        // is a trailing empty view line (after a source newline) that the cursor
        // belongs on — e.g. the empty line after a file's trailing '\n'.
        if let Some(last) = view_lines.last() {
            let last_idx = view_lines.len() - 1;
            if last_idx > best_match
                && last.char_source_bytes.is_empty()
                && matches!(last.line_start, LineStart::AfterSourceNewline)
            {
                let best_max = view_lines[best_match]
                    .char_source_bytes
                    .iter()
                    .filter_map(|b| *b)
                    .max()
                    .unwrap_or(0);
                if target_byte > best_max {
                    return last_idx;
                }
            }
        }

        best_match
    }

    /// Ensure cursor is visible using view lines (Layout-aware)
    ///
    /// This method uses view lines to check visibility, correctly handling
    /// view transforms that inject headers or other virtual content.
    ///
    /// # Arguments
    /// * `view_lines` - The current display lines (from ViewLineIterator)
    /// * `cursor` - The cursor to ensure is visible
    /// * `gutter_width` - Width of the gutter (for cursor positioning)
    ///
    /// Returns true if scrolling occurred.
    /// Scroll the cursor into view using **absolute visual rows**, before any
    /// rows are built.
    ///
    /// The layout-based [`Self::ensure_visible_in_layout`] can only run *after*
    /// `build_view_data`, so a frame that placed there had to build rows to
    /// discover it needed to scroll and then rebuild because it did — the
    /// up-to-three builds per frame `compute_buffer_layout` used to carry.
    /// Deciding in row space needs no rows at all: the wrap index answers
    /// "which row is the cursor on" with a binary search. This runs from the
    /// pre-frame reconcile (`orchestration::reconcile::place_pane`), before
    /// anything is built.
    ///
    /// Returns whether this pass **owns vertical placement** for the frame —
    /// not whether it moved anything. Always true: every buffer that reaches
    /// here has an index, and the byte pass defers for all of them.
    ///
    /// The viewport keeps its `(top_byte, top_view_line_offset)` pair — a new
    /// absolute top row is converted back through `byte_of_row`, so this changes
    /// *how* the decision is made, not what the viewport is.
    ///
    /// Only the margin phase lives here. Revealing virtual lines above the
    /// cursor and horizontal column scrolling still need materialised rows and
    /// stay in the layout pass, which finds the cursor already in range and does
    /// nothing further.
    pub fn ensure_visible_in_rows(
        &mut self,
        index: &crate::view::wrap_index::WrapIndex,
        buffer: &crate::model::buffer::Buffer,
        cursor_byte: usize,
        expansion: Option<&CursorLineExpansion>,
    ) -> bool {
        if self.should_skip_resize_sync() || self.should_skip_ensure_visible() {
            return false;
        }
        self.spend_row_hold(cursor_byte);
        let rows_held = self.ensure_visible.holds_rows_at(cursor_byte);
        let viewport_height = self.visible_line_count();
        if viewport_height == 0 {
            return false;
        }

        // Effective rows: the canonical index with the cursor's one divergent
        // line expanded to its drawn row count. Placement must target the row
        // the cursor is *drawn* on, and clamp against the rows that will
        // actually exist — a document that fits the window canonically can
        // exceed it revealed, and the canonical clamp would forbid the scroll
        // that shows the cursor at all. See the model's
        // `EditorModel.ensure_cursor_visible`, which this mirrors exactly.
        let (exp_line_start, exp_first, exp_canonical, exp_drawn) = match expansion {
            Some(e) => (
                e.line_start,
                e.first_row as usize,
                e.canonical_rows,
                e.drawn_rows,
            ),
            None => (usize::MAX, 0, 0, 0),
        };
        let delta = exp_drawn.saturating_sub(exp_canonical);

        let total_rows = index.total_rows() as usize + delta;
        let top_line = buffer.get_line_number(self.top_byte());
        let canonical_top = index.line_first_row(top_line) as usize + self.top_view_line_offset();
        let top_row = if delta > 0 && self.top_byte() == exp_line_start {
            // An anchor inside the divergent line counts drawn rows — that is
            // how the anchored build slices the cursor-aware stream.
            exp_first + self.top_view_line_offset()
        } else if delta > 0 && canonical_top >= exp_first + exp_canonical {
            canonical_top + delta
        } else {
            canonical_top
        };
        let cursor_row = match expansion {
            Some(e) => e.cursor_row_drawn as usize,
            None => index.row_of_byte(buffer, cursor_byte) as usize,
        };

        // Unconditional, and the byte pass's own rule: that pass defers to this
        // one for every indexed buffer, so a margin skipped here is a margin
        // nobody applies. None while the rows are held: the cursor is where
        // the pointer put it, on a row the user can see.
        let margin = if rows_held {
            0
        } else {
            self.scroll_offset.min(viewport_height / 2)
        };
        let max_top = total_rows.saturating_sub(viewport_height);

        let Some(target_top) =
            self.row_target_top(cursor_byte, cursor_row, top_row, margin, viewport_height)
        else {
            return true;
        };

        let new_top = target_top.min(max_top);
        if new_top == top_row {
            return true;
        }

        if delta > 0 && new_top >= exp_first && new_top < exp_first + exp_drawn {
            // Target lands inside the expanded line: anchor at its start with a
            // drawn-row offset, which the anchored build interprets directly.
            self.set_top_byte(exp_line_start);
            self.set_top_view_line_offset(new_top - exp_first);
        } else {
            let canonical_target = if delta > 0 && new_top >= exp_first + exp_drawn {
                new_top - delta
            } else {
                new_top
            };
            let (line, rows_into) = index.anchor_of_row(buffer, canonical_target as u32);
            self.set_top_byte(buffer.line_start_offset(line).unwrap_or(0));
            self.set_top_view_line_offset(rows_into);
        }
        true
    }

    /// [`Self::ensure_visible_in_rows`] for an unwrapped pane, in the rows
    /// [`FlatRows`](crate::view::flat_rows::FlatRows) counts: the same rule,
    /// so the frame's own placement, run after it, finds nothing to move. For
    /// the focused pane of a scroll-synced pair, placed before the sync reads
    /// its top, and for a pane past the wrap index's size ceilings, which has
    /// no index to place it by.
    pub fn ensure_visible_in_flat_rows(
        &mut self,
        rows: &crate::view::flat_rows::FlatRows<'_>,
        buffer: &Buffer,
        cursor_byte: usize,
    ) {
        if self.skip_resize_sync || self.should_skip_ensure_visible() {
            return;
        }
        self.spend_row_hold(cursor_byte);
        let viewport_height = self.visible_line_count();
        if viewport_height == 0 {
            return;
        }
        let top_line = buffer.get_line_number(self.top_byte());
        let top_row = rows.first_row(top_line) + self.top_view_line_offset();
        let cursor_row = rows.text_row(buffer.get_line_number(cursor_byte));
        let margin = if self.ensure_visible.holds_rows_at(cursor_byte) {
            0
        } else {
            self.scroll_offset.min(viewport_height / 2)
        };
        let Some(target_top) =
            self.row_target_top(cursor_byte, cursor_row, top_row, margin, viewport_height)
        else {
            return;
        };
        let (line, offset) = rows.locate(target_top.min(rows.max_top(viewport_height)));
        self.set_top_byte(buffer.line_start_offset(line).unwrap_or(0));
        self.set_top_view_line_offset(offset);
    }

    /// Horizontal placement only.
    ///
    /// Vertical placement lives in [`Self::ensure_visible_in_rows`], which runs
    /// before any row is built and decides in absolute rows. This pass used to
    /// do it too, from the window it was handed — and the two disagreed
    /// structurally, because a window that starts at a logical line cannot
    /// express a viewport parked inside one. That disagreement is fresh#1574.
    ///
    pub fn ensure_visible_in_layout(
        &mut self,
        view_lines: &[ViewLine],
        cursor: &Cursor,
        gutter_width: usize,
    ) -> bool {
        let render_width = self.width as usize;
        self.ensure_visible_in_layout_with_render_width(
            view_lines,
            cursor,
            render_width,
            gutter_width,
        )
    }

    pub(crate) fn ensure_visible_in_layout_with_render_width(
        &mut self,
        view_lines: &[ViewLine],
        cursor: &Cursor,
        render_width: usize,
        gutter_width: usize,
    ) -> bool {
        self.left_column =
            self.layout_column_scroll(view_lines, cursor, render_width, gutter_width);
        // The pure form above reads the resize-sync flag; this, the writing
        // form, consumes it as the layout pass always has.
        let _ = self.should_skip_resize_sync();
        false
    }

    /// The horizontal scroll this frame's rows call for — the pure form of
    /// [`Self::ensure_visible_in_layout`].
    ///
    /// Returns the `left_column` the frame should draw with, from the rows
    /// that were built: the cursor's visual column needs the row's own
    /// char→column map (tabs, wide characters, spliced inlay hints), so this
    /// is the one placement decision that cannot move ahead of the build.
    /// Nothing is written; the pane's paint stores the value afterwards, with
    /// [`Self::should_skip_resize_sync`] consumed then, so the frame paints
    /// what the writing form used to paint.
    pub(crate) fn layout_column_scroll(
        &self,
        view_lines: &[ViewLine],
        cursor: &Cursor,
        render_width: usize,
        gutter_width: usize,
    ) -> usize {
        // A view that wraps has no horizontal scroll, whatever holds its rows.
        // A column left from before it wrapped (a pane drawn once as unwrapped
        // source, then composed) would draw every row off its left edge.
        if self.line_wrap_enabled || !self.horizontal_scroll_enabled {
            return 0;
        }

        // A restored session keeps its scroll position for one frame, and a
        // scroll action keeps its own (Ctrl+Up/Down); neither is undone here.
        if self.skip_resize_sync || self.ensure_visible.holds_all() {
            tracing::trace!("layout_column_scroll: SKIPPING (skip flag set)");
            return self.left_column;
        }

        let viewport_height = self.visible_line_count();
        if view_lines.is_empty() || viewport_height == 0 {
            tracing::trace!(
                "layout_column_scroll: early-out, view_lines.len={} viewport_height={} cursor_pos={} top_byte={}",
                view_lines.len(),
                viewport_height,
                cursor.position,
                self.top_byte(),
            );
            return self.left_column;
        }

        // Find the cursor's absolute view line position (in the full view_lines array)
        let cursor_view_line = self.find_view_line_for_byte(view_lines, cursor.position);

        tracing::trace!(
            "layout_column_scroll: cursor_pos={} cursor_view_line={} top_view_line_offset={} top_byte={} viewport_height={} view_lines.len={} line_wrap_enabled={}",
            cursor.position,
            cursor_view_line,
            self.top_view_line_offset(),
            self.top_byte(),
            viewport_height,
            view_lines.len(),
            self.line_wrap_enabled,
        );

        // Horizontal only. Vertical placement belongs to
        // `ensure_visible_in_rows`, which runs before anything is built and
        // decides in absolute rows; this pass sees only the window it was
        // handed and cannot reach past it, which is what made the two disagree.
        self.column_scroll_for_cursor_row(
            view_lines,
            cursor,
            cursor_view_line,
            render_width,
            gutter_width,
        )
    }

    /// The horizontal scroll that keeps the cursor's column on screen.
    ///
    /// Returns the current `left_column` unchanged when the cursor is on a
    /// line not present in `view_lines` (e.g. a newly inserted line) —
    /// `ensure_visible` already handled that.
    fn column_scroll_for_cursor_row(
        &self,
        view_lines: &[ViewLine],
        cursor: &Cursor,
        cursor_view_line: usize,
        render_width: usize,
        gutter_width: usize,
    ) -> usize {
        if cursor_view_line >= view_lines.len() {
            return self.left_column;
        }

        let line = &view_lines[cursor_view_line];
        // Byte position of the first character in this line; cursor column is
        // then the visual width from the line start.
        let line_start = line.char_source_bytes.iter().find_map(|m| *m).unwrap_or(0);

        // Byte position where this line ends (start of next line or end of view).
        let line_end_byte = if cursor_view_line + 1 < view_lines.len() {
            // Next line exists, use its start as this line's end.
            view_lines[cursor_view_line + 1]
                .char_source_bytes
                .iter()
                .find_map(|m| *m)
                .unwrap_or(usize::MAX)
        } else {
            // Last view line — the content length (including newline) is the end.
            let content_bytes = line.text.len();
            line_start.saturating_add(content_bytes)
        };

        // Only handle horizontal scroll if the cursor is actually within this line.
        if cursor.position >= line_end_byte {
            return self.left_column;
        }

        // Visual column of the cursor, taken from the canonical
        // char→column map on the ViewLine. This accounts for tab
        // expansion, wide/CJK characters, AND inline inlay-hint
        // cells spliced before wrapping — so horizontal scroll
        // follows the cursor's true on-screen column instead of a
        // hint-blind byte walk. When the cursor sits one past the
        // last source char (end of line), fall back to the line's
        // full visual width.
        let cursor_visual_col = line
            .char_source_bytes
            .iter()
            .position(|b| *b == Some(cursor.position))
            .map(|ci| line.visual_col_at_char(ci))
            .unwrap_or_else(|| line.visual_width());

        // Line width for scroll clamping, excluding the trailing
        // newline cell (width 1) the ViewLine carries.
        let line_visual_width = line
            .visual_width()
            .saturating_sub(usize::from(line.ends_with_newline));
        self.column_visible_simple(
            cursor_visual_col,
            line_visual_width,
            render_width,
            gutter_width,
        )
    }

    /// Renderer/layout-only column visibility check using laid-out line
    /// geometry. Returns the `left_column` that shows `column`.
    fn column_visible_simple(
        &self,
        column: usize,
        line_length: usize,
        render_width: usize,
        gutter_width: usize,
    ) -> usize {
        // Skip if line wrapping is enabled (all columns visible via wrapping)
        // or if this view never scrolls sideways (a widget panel).
        if self.line_wrap_enabled || !self.horizontal_scroll_enabled {
            return 0;
        }

        // `render_width` is the geometry used to build and draw these lines.
        // It may be narrower than this viewport in compose mode, and already
        // accounts for a shown vertical scrollbar column.
        let visible_width = render_width.saturating_sub(gutter_width);

        if visible_width == 0 {
            return self.left_column;
        }

        let effective_offset = self.horizontal_scroll_offset.min(visible_width / 2);
        let ideal_left = self.left_column + effective_offset;
        let ideal_right = self.left_column + visible_width.saturating_sub(effective_offset);

        let mut left_column = self.left_column;
        if column < ideal_left {
            left_column = column.saturating_sub(effective_offset);
        } else if column >= ideal_right {
            let target_position = visible_width
                .saturating_sub(effective_offset)
                .saturating_sub(1);
            left_column = column.saturating_sub(target_position);
        }

        // Limit scroll to line length
        if line_length > 0 {
            let max_left_column = line_length.saturating_sub(visible_width.saturating_sub(1));
            if left_column > max_left_column {
                left_column = max_left_column;
            }
        }
        left_column
    }

    /// Set top_byte with automatic scroll limit enforcement
    /// This prevents scrolling past the end of the buffer by ensuring
    /// the viewport can be filled from the proposed position
    fn set_top_byte_with_limit(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        proposed_top_byte: usize,
    ) {
        tracing::trace!(
            "DEBUG set_top_byte_with_limit: proposed_top_byte={}",
            proposed_top_byte
        );

        let viewport_height = self.visible_line_count();
        if viewport_height == 0 {
            self.set_top_byte(proposed_top_byte);
            return;
        }

        if buffer.is_empty() {
            self.set_top_byte(0);
            return;
        }

        if self.line_wrap_enabled {
            self.clamp_top_byte_wrapped(
                buffer,
                soft_breaks,
                virtual_lines,
                proposed_top_byte,
                viewport_height,
            );
        } else {
            self.clamp_top_byte_unwrapped(buffer, proposed_top_byte, viewport_height);
        }
    }

    /// Wrapped-mode body of [`set_top_byte_with_limit`].
    ///
    /// Counts visual rows (wrapped segments) rather than logical lines, since
    /// each logical line may wrap into several visual rows, then backtracks to
    /// the maximum valid scroll position if `proposed_top_byte` can't fill the
    /// viewport.
    fn clamp_top_byte_wrapped(
        &mut self,
        buffer: &mut Buffer,
        soft_breaks: &[(usize, u16)],
        virtual_lines: &[usize],
        proposed_top_byte: usize,
        viewport_height: usize,
    ) {
        let buffer_version = buffer.version();
        let wrap_config = self.make_wrap_config(buffer);

        let mut iter = buffer.line_iterator(proposed_top_byte, 80);
        let mut visual_rows = 0;

        while let Some((_, rows, line_end)) = Self::next_line_visual_rows_capped(
            &mut iter,
            viewport_height - visual_rows,
            &wrap_config,
            soft_breaks,
            virtual_lines,
            Some((&mut self.wrap_row_cache, buffer_version)),
        ) {
            visual_rows += rows;
            if visual_rows >= viewport_height {
                self.set_top_byte(proposed_top_byte);
                return;
            }
            // Only a saturating count parks the iterator mid-line, and that
            // count would have satisfied the test above.
            debug_assert!(line_end.is_some());
            if line_end.is_none() {
                break;
            }
        }

        if visual_rows >= viewport_height {
            self.set_top_byte(proposed_top_byte);
            return;
        }

        // Not enough visual rows to fill viewport from proposed position.
        // Use find_max_visual_scroll_position which correctly counts wrapped rows.
        let (max_byte, max_offset) = self.find_max_visual_scroll_position(
            buffer,
            soft_breaks,
            virtual_lines,
            &wrap_config,
            viewport_height,
        );
        // Only backtrack if the proposed position is past the maximum
        if proposed_top_byte > max_byte
            || (proposed_top_byte == max_byte && self.top_view_line_offset() > max_offset)
        {
            self.set_top_byte(max_byte);
            self.set_top_view_line_offset(max_offset);
        } else {
            self.set_top_byte(proposed_top_byte);
        }
    }

    /// Non-wrapped body of [`set_top_byte_with_limit`].
    ///
    /// Counts logical lines from `proposed_top_byte`; if there aren't enough to
    /// fill the viewport, backtracks line-by-line so the last line still rests
    /// at the bottom.
    fn clamp_top_byte_unwrapped(
        &mut self,
        buffer: &mut Buffer,
        proposed_top_byte: usize,
        viewport_height: usize,
    ) {
        // With soft wrap off a logical line is one visual row, so "can this
        // position fill the viewport" is "are there this many line starts below
        // it" — a question about structure, answered by walking line starts
        // rather than by reading the lines. Reading them meant materialising
        // `viewport_height` × 100 KB of a file that is one long line, per
        // scroll event, only to count to forty.
        let buffer_len = buffer.len();
        let mut rows_below = 0usize;
        let mut pos = proposed_top_byte.min(buffer_len);
        let mut budget = viewport_height
            .max(1)
            .saturating_mul(ROW_SCAN_BYTES_PER_ROW);
        // Whether the count stopped because it ran out of scanning rather than
        // out of lines — the difference between "there are no more rows below"
        // and "I did not finish looking".
        let mut unfinished = false;
        while rows_below < viewport_height {
            if budget == 0 {
                unfinished = true;
                break;
            }
            match buffer.next_line_start_within(pos, budget.min(CLAMP_SCAN_BYTES)) {
                Some(next) => {
                    budget = budget.saturating_sub(next - pos);
                    pos = next;
                    rows_below += 1;
                }
                None => break,
            }
        }
        // The row the position itself sits on counts.
        let rows_from_here = rows_below.saturating_add(1);

        // Backing up moves the viewport away from where the caller pointed it,
        // so it takes a finished count to justify. An unfinished one means
        // there are at least this many rows below and probably more; leave the
        // position alone rather than yank it upward on a half-answer.
        if unfinished || rows_from_here >= viewport_height {
            self.set_top_byte(proposed_top_byte);
            return;
        }

        // Not enough rows below: back up so the last row still rests at the
        // bottom. Each step is one line start above the current one.
        let short_by = viewport_height - rows_from_here;
        let mut top = proposed_top_byte;
        for _ in 0..short_by {
            let Some(prev) = previous_line_start(buffer, top) else {
                break;
            };
            if prev == top {
                break;
            }
            top = prev;
        }
        self.set_top_byte(top);
    }

    /// Scroll to a specific line (byte-based)
    /// This seeks from the beginning to find the byte position of the line
    pub fn scroll_to(&mut self, buffer: &mut Buffer, line: usize) {
        // Seek from the beginning to find the byte position for this line
        let mut iter = buffer.line_iterator(0, 80);
        let mut current_line = 0;

        while current_line < line {
            if let Some((line_start, _)) = iter.next_line() {
                if current_line + 1 == line {
                    // Soft breaks unknown here (called from cursor flows that
                    // don't have ready access to the buffer's marker state).
                    // Pass empty: limit calc will use width-only wrap_line.
                    self.set_top_byte_with_limit(buffer, &[], &[], line_start);
                    return;
                }
                current_line += 1;
            } else {
                // Reached end of buffer before target line
                break;
            }
        }

        // If we didn't find the line, stay at the last valid position
        let target_position = iter.current_position();
        self.set_top_byte_with_limit(buffer, &[], &[], target_position);
    }

    /// Scroll so the document's last row sits at the bottom of the viewport,
    /// decided in absolute rows from the wrap index — the row-space form of
    /// [`Self::scroll_to_end_of_view`], which needed the rows built to count
    /// them. Same clamp as [`Self::scroll_visual_rows`]: the last full page.
    /// Returns `true` if the viewport moved.
    pub fn scroll_to_end_in_rows(
        &mut self,
        index: &crate::view::wrap_index::WrapIndex,
        buffer: &Buffer,
    ) -> bool {
        let viewport_height = self.visible_line_count();
        if viewport_height == 0 {
            return false;
        }
        let top_line = buffer.get_line_number(self.top_byte());
        let top_row = index.line_first_row(top_line) as usize + self.top_view_line_offset();
        let max_top = (index.total_rows() as usize).saturating_sub(viewport_height);
        if top_row == max_top {
            return false;
        }
        let (line, rows_into) = index.anchor_of_row(buffer, max_top as u32);
        self.set_top_byte(buffer.line_start_offset(line).unwrap_or(0));
        self.set_top_view_line_offset(rows_into);
        true
    }

    /// [`Self::scroll_to_end_in_rows`] for a buffer with no wrap index (one
    /// beyond the index's size ceilings): propose the end of the buffer as
    /// the top and let the scroll limit back it up to the last full page,
    /// the way a wheel scroll to the bottom lands. Byte-based, so the walk
    /// is bounded by one screen of lines.
    pub fn scroll_to_end_unindexed(&mut self, buffer: &mut Buffer) {
        self.set_top_view_line_offset(0);
        let end = buffer.len();
        self.set_top_byte_with_limit(buffer, &[], &[], end);
    }

    /// Check if viewport needs synchronization
    pub fn needs_sync(&self) -> bool {
        self.needs_sync
    }

    /// Low-level: ensure cursor is visible, scrolling if necessary.
    ///
    /// Callers should prefer [`BufferViewState::ensure_cursor_visible`] which
    /// automatically resolves fold ranges from the marker list. Use this
    /// directly only from the rendering pipeline where fold ranges are already
    /// resolved, or from unit tests (pass `&[]` for `hidden_ranges`).
    ///
    /// `hidden_ranges` contains `(start_byte, end_byte)` pairs for collapsed
    /// fold regions so that line counting skips hidden lines.
    pub(crate) fn ensure_visible(
        &mut self,
        buffer: &mut Buffer,
        cursor: &Cursor,
        hidden_ranges: &[(usize, usize)],
    ) {
        self.ensure_visible_with_virtual(buffer, cursor, hidden_ranges, 0);
    }

    /// [`ensure_visible`](Self::ensure_visible) for a cursor sitting
    /// `virtual_columns` past its line's content end (virtual space): the
    /// horizontal scroll targets the cursor's on-screen column, not its
    /// clipped byte column. The render path passes the real value; other
    /// callers pass 0 and are corrected by the per-frame render sync.
    pub(crate) fn ensure_visible_with_virtual(
        &mut self,
        buffer: &mut Buffer,
        cursor: &Cursor,
        hidden_ranges: &[(usize, usize)],
        virtual_columns: usize,
    ) {
        let _span = tracing::trace_span!(
            "ensure_visible",
            cursor_pos = cursor.position,
            top_byte = self.top_byte(),
        )
        .entered();

        // When `top_view_line_offset > 0` the byte-oriented visibility math
        // undercounts because it measures from `top_byte` rather than the
        // actual visible top. Defer to `ensure_visible_in_layout` unless the
        // cursor is so far below that the layout-aware path can't reach it
        // either (issue #1574 / #1689 follow-up).
        //
        // Only when there is a row pass to defer to. With no wrap index this
        // pass is the only vertical authority, so deferring means nobody
        // scrolls at all once a top is parked inside a line (issue #1806).
        // `check_wrapped_visibility` measures from the visible top, so the
        // undercount this guards against is not there to guard.
        if self.row_pass_owns_placement
            && self.top_view_line_offset() > 0
            && cursor.position >= self.top_byte()
        {
            let top_line = buffer.get_line_number(self.top_byte());
            let cursor_line = buffer.get_line_number(cursor.position);
            let viewport_height = self.visible_line_count().max(1);
            if cursor_line < top_line.saturating_add(viewport_height.saturating_mul(2)) {
                return;
            }
        }

        if self.should_skip_resize_sync() {
            tracing::trace!("ensure_visible: SKIPPING due to skip_resize_sync");
            return;
        }
        if self.should_skip_ensure_visible() {
            tracing::trace!("ensure_visible: SKIPPING due to skip_ensure_visible flag");
            return;
        }
        tracing::trace!(
            "ensure_visible: NOT skipping, ensure_visible={:?}",
            self.ensure_visible
        );

        self.spend_row_hold(cursor.position);
        let rows_held = self.ensure_visible.holds_rows_at(cursor.position);
        let viewport_lines = self.visible_line_count().max(1);
        tracing::trace!(
            "ensure_visible: cursor={}, top_byte={}, viewport_lines={}, line_wrap={}",
            cursor.position,
            self.top_byte(),
            viewport_lines,
            self.line_wrap_enabled
        );

        self.load_data_around_cursor(buffer, cursor.position, viewport_lines);

        // No index covers this buffer, so placement is a bounded walk from the
        // anchor, and this branch owns the whole of it. The gate implies wrap is
        // on, so the horizontal half of the tail below is its `left_column = 0`;
        // do that here rather than falling through, since the vertical half
        // would then re-place the viewport by row.
        if !self.row_pass_owns_placement
            && crate::view::row_walk::addresses_rows_by_byte(buffer, self.line_wrap_enabled)
        {
            self.ensure_visible_anchored(buffer, cursor, hidden_ranges, rows_held);
            self.left_column = 0;
            return;
        }

        // The cursor's line start, exactly — not bounded like the walks that
        // count rows.
        //
        // Those answer "is there a row above / below", where "not within reach"
        // is a usable answer. This one is the origin the cursor's *column* is
        // measured from, and the column decides how far right the view scrolls
        // and therefore what is drawn. Substituting the cursor's own position
        // when the search runs out reports column 0 for a cursor a megabyte
        // into its line: the view then scrolls vertically into the middle of
        // that line, as if its rows were addressed by byte, and stays at column
        // 0 horizontally. `End` on a long line lands nowhere near the end of it
        // — 64 KB short, that being how far the search looked.
        //
        // Costs a scan back to the line start, once: the piece tree records the
        // pieces the scan crosses, so the next cursor move on the same line is
        // answered from metadata. A cursor at the start of its line — every
        // cursor on a file with ordinary lines — answers immediately.
        let cursor_line_start = buffer
            .prev_line_start_within(cursor.position, buffer.len())
            .unwrap_or(0);
        // No margin while the rows are held: see `EnsureVisible::HoldRows`.
        let effective_offset = if rows_held {
            0
        } else {
            self.scroll_offset.min(viewport_lines / 2)
        };

        let (cursor_is_visible, cursor_near_top) = if self.row_pass_owns_placement {
            // Vertical placement belongs to the row pass; claiming the cursor
            // is visible short-circuits every scroll below while the
            // horizontal handling further down still runs.
            (true, false)
        } else if cursor_line_start < self.top_byte() {
            (false, true)
        } else if self.line_wrap_enabled {
            self.check_wrapped_visibility(
                buffer,
                cursor,
                cursor_line_start,
                viewport_lines,
                effective_offset,
                hidden_ranges,
            )
        } else {
            self.check_nowrap_visibility(
                buffer,
                cursor_line_start,
                viewport_lines,
                effective_offset,
                hidden_ranges,
            )
        };

        tracing::trace!(
            "ensure_visible: cursor_line_start={}, cursor_is_visible={}",
            cursor_line_start,
            cursor_is_visible
        );

        if !cursor_is_visible {
            let _span =
                tracing::trace_span!("ensure_visible_scroll", cursor_near_top, cursor_line_start,)
                    .entered();
            if self.line_wrap_enabled {
                // The wrapped backward scan starts visual_rows_counted at 1+
                // (cursor's own row), so the target is 1 more than the no-wrap case.
                //
                // TODO: this backward walk calls `layout_for_plain_text` directly,
                // bypassing both `LineWrapCache` and the `WrapIndex`.
                // Migrating requires threading `&mut EditorState` through
                // `ensure_visible` and its 6 call sites; left as a follow-up since
                // folds force a fallback path here anyway.
                self.scroll_to_cursor_wrapped(
                    buffer,
                    cursor,
                    cursor_line_start,
                    effective_offset,
                    cursor_near_top,
                    hidden_ranges,
                );
            } else {
                let target_rows_from_top = if cursor_near_top {
                    effective_offset
                } else {
                    viewport_lines.saturating_sub(effective_offset + 1)
                };
                self.scroll_to_cursor_nowrap(
                    buffer,
                    cursor_line_start,
                    target_rows_from_top,
                    hidden_ranges,
                );
            }
        }

        // Horizontal scrolling (disabled when wrapping — all columns visible via wrap).
        if !self.line_wrap_enabled {
            let cursor_column = cursor.position.saturating_sub(cursor_line_start) + virtual_columns;
            // The line's length, and only when its end is within reach.
            //
            // The clamp this feeds keeps the view from scrolling into the empty
            // space past a line's end. Measuring the line by *reading* it gives
            // back a hundred-kilobyte piece on a long one, so the old code took
            // the larger of that and the cursor's own column — which on a line
            // longer than either makes the length equal to the cursor's column,
            // and the clamp then says the cursor must be the last visible
            // column. Every step left dragged the window left with it, the
            // caret pinned to the right-hand edge.
            //
            // Zero disables the clamp, which is the right answer when the end is
            // out of reach: a line that runs past the search is far longer than
            // the window, so there is no empty space beyond it to scroll into.
            let buffer_len = buffer.len();
            let searched_to_eof = cursor_line_start.saturating_add(CLAMP_SCAN_BYTES) >= buffer_len;
            let line_end = match buffer.next_line_start_within(cursor_line_start, CLAMP_SCAN_BYTES)
            {
                Some(next) => Some(next.saturating_sub(1)),
                // No break found. If the search reached the end of the buffer
                // there is nothing left to find and the last line ends there;
                // otherwise the end is simply beyond reach.
                None if searched_to_eof => Some(buffer_len),
                None => None,
            };
            let line_length = line_end
                .map(|end| {
                    end.saturating_sub(cursor_line_start)
                        // In virtual space the cursor column exceeds the line
                        // length; widen the limit so the view can follow it.
                        .max(cursor_column)
                })
                .unwrap_or(0);
            self.ensure_column_visible(cursor_column, line_length, buffer);
        } else {
            self.left_column = 0;
        }
    }

    /// Force-load bytes around `cursor_pos` so that line iterators won't hit
    /// unloaded segments in large lazy-loaded files.
    fn load_data_around_cursor(
        &mut self,
        buffer: &mut Buffer,
        cursor_pos: usize,
        viewport_lines: usize,
    ) {
        let estimated_viewport_bytes = viewport_lines * 200;
        let load_start = cursor_pos.saturating_sub(estimated_viewport_bytes * 2);
        let remaining_bytes = buffer.len().saturating_sub(load_start);
        let load_length = (estimated_viewport_bytes * 3).min(remaining_bytes);
        let _span = tracing::trace_span!("ensure_visible_load", load_start, load_length).entered();
        if let Err(e) = buffer.get_text_range_mut(load_start, load_length) {
            tracing::warn!("Failed to load data around cursor at {}: {}", cursor_pos, e);
        }
    }

    /// Build the `WrapConfig` used by visibility and scroll helpers.
    /// In terminal-grid mode (fresh#2649) this is the exact-column grid
    /// config at `wrap_column` columns; every scroll/visibility helper
    /// funnels through here so they all share one row model.
    fn make_wrap_config(&self, buffer: &mut Buffer) -> WrapConfig {
        if self.grid_wrap {
            return WrapConfig::grid(self.grid_cols());
        }
        let gutter_width = self.gutter_width(buffer);
        WrapConfig::new(
            self.effective_width(gutter_width) as usize,
            gutter_width,
            true,
            self.wrap_indent,
        )
        .with_tab_size(self.tab_size)
    }

    /// Grid-wrap column count: the capture-time terminal width stored in
    /// `wrap_column`, falling back to the viewport width.
    pub(crate) fn grid_cols(&self) -> usize {
        self.wrap_column.unwrap_or(self.width as usize).max(1)
    }

    /// Compute the line-wrap layout for `line_text` using `wrap_config`.
    /// How `line_text` wraps, as the rows the renderer would draw for it.
    ///
    /// One run: row boundaries inside a line come from the wrap alone.
    ///
    /// The token build used to inject a `Break` every `MAX_SAFE_LINE_WIDTH`
    /// characters counted from wherever its read began, so the rows a line fell
    /// into depended on where it had been read from and no two readers agreed.
    /// Nothing splits a line into pieces here now; the width bound is the wrap
    /// width itself, which with wrap off is `MAX_SAFE_LINE_WIDTH` — see
    /// `view_data::effective_wrap_width`.
    fn compute_line_layout(
        line_text: &str,
        wrap_config: &WrapConfig,
    ) -> Vec<crate::view::ui::view_pipeline::ViewLine> {
        if let Some(cols) = wrap_config.grid_cols {
            return crate::view::line_wrap_cache::layout_for_plain_text_grid(line_text, cols, 4);
        }
        let effective_width = wrap_config
            .first_line_width
            .saturating_add(wrap_config.gutter_width)
            .max(2);
        crate::view::line_wrap_cache::layout_for_plain_text(
            line_text,
            effective_width,
            wrap_config.gutter_width,
            wrap_config.hanging_indent,
            wrap_config.tab_size,
        )
    }

    /// The wrap rule this viewport's rows are decided by — the same rule the
    /// renderer hands the wrap machine, so a walk over rows here and the rows
    /// drawn there are the same rows.
    pub(crate) fn wrap_rule(&self, buffer: &mut Buffer) -> crate::view::wrap_machine::WrapRule {
        use crate::view::wrap_machine::WrapRule;
        if self.grid_wrap {
            return WrapRule::Grid {
                cols: self.grid_cols().max(1),
            };
        }
        let config = self.make_wrap_config(buffer);
        WrapRule::Word {
            content_width: config
                .first_line_width
                .saturating_add(config.gutter_width)
                .max(2),
            gutter_width: config.gutter_width,
            hanging_indent: config.hanging_indent,
            tab_size: config.tab_size,
        }
    }

    /// Place the viewport for a buffer whose rows are addressed by byte.
    ///
    /// The anchor is the first visible row, so "is the cursor on screen" is a
    /// walk of at most a screenful and moving the view is choosing a different
    /// row start. Nothing counts rows from the logical line's start — a count
    /// that could not be taken past the first `MAX_LINE_BYTES` the reader
    /// returns, so it saturated and the view stopped following (issue #1806).
    /// The viewport's `hidden_ranges` in the shape the token build wants.
    ///
    /// `reconcile` derives both from the same `folds.resolved_ranges()`; this is
    /// the one place the two shapes meet, so a walk and the frame it is placing
    /// skip the same bytes.
    fn fold_skip(hidden_ranges: &[(usize, usize)]) -> Vec<std::ops::Range<usize>> {
        let mut ranges: Vec<std::ops::Range<usize>> =
            hidden_ranges.iter().map(|(s, e)| *s..*e).collect();
        ranges.sort_by_key(|r| r.start);
        ranges
    }

    /// Largest top an anchored viewport may take: the row start that still
    /// leaves a screenful below it.
    ///
    /// The row-numbered path gets this from `set_top_byte_with_limit` /
    /// `apply_visual_scroll_limit`, which an anchored top cannot use — they
    /// clamp a *line* start plus a row offset. Without it a wheel roll at EOF
    /// walks the top on until the buffer's last row is the first drawn row and
    /// the rest of the screen is empty.
    fn max_anchored_top(
        &self,
        buffer: &mut Buffer,
        rule: crate::view::wrap_machine::WrapRule,
        folds: &[std::ops::Range<usize>],
    ) -> usize {
        let height = self.visible_line_count();
        if height <= 1 {
            return buffer.len();
        }
        crate::view::row_walk::row_start_before(
            buffer,
            buffer.len(),
            height.saturating_sub(1),
            rule,
            folds,
        )
    }

    /// [`Self::set_top_byte`] for an anchored viewport, held to
    /// [`Self::max_anchored_top`].
    fn set_anchored_top(
        &mut self,
        buffer: &mut Buffer,
        rule: crate::view::wrap_machine::WrapRule,
        folds: &[std::ops::Range<usize>],
        proposed: usize,
    ) {
        let capped = proposed.min(self.max_anchored_top(buffer, rule, folds));
        self.set_top_byte(capped);
        // An anchored viewport has no second coordinate to reconcile.
        self.set_top_view_line_offset(0);
    }

    fn ensure_visible_anchored(
        &mut self,
        buffer: &mut Buffer,
        cursor: &Cursor,
        hidden_ranges: &[(usize, usize)],
        rows_held: bool,
    ) {
        use crate::view::row_walk;

        let height = self.visible_line_count().max(1);
        // No margin while the rows are held: see `EnsureVisible::HoldRows`.
        let margin = if rows_held {
            0
        } else {
            self.scroll_offset.min((height.saturating_sub(1)) / 2)
        };
        let rule = self.wrap_rule(buffer);
        let folds = Self::fold_skip(hidden_ranges);

        // A viewport can arrive here still holding the row-counted pair — a line
        // start plus rows into it — from before this buffer was byte-addressed.
        // Convert rather than discard: the visible top is that many rows below
        // `top_byte`, so walk to it and make it the anchor. Zeroing the offset
        // and keeping the line start would drop those rows off the screen
        // without moving anything the reader asked to move.
        let carried_rows = self.top_view_line_offset();
        let top = if carried_rows > 0 {
            row_walk::row_start_after(buffer, self.top_byte(), rule, carried_rows, &folds)
        } else {
            self.top_byte()
        };
        self.set_top_byte(top);
        self.set_top_view_line_offset(0);

        if cursor.position < top {
            // Above the window: the cursor's row becomes the margin row.
            let cursor_row_start =
                row_walk::row_start_before(buffer, cursor.position, 0, rule, &folds);
            let new_top =
                row_walk::row_start_before(buffer, cursor_row_start, margin, rule, &folds);
            self.set_anchored_top(buffer, rule, &folds, new_top);
            return;
        }

        // Rows from the top down to the cursor, looking one screen ahead.
        let last_row = height.saturating_sub(1);
        if let Some(row) =
            row_walk::rows_between(buffer, top, cursor.position, rule, last_row, &folds)
        {
            if row >= margin && row + margin <= last_row {
                return; // inside the margin band: nothing to do
            }
            if row < margin {
                let new_top = row_walk::row_start_before(buffer, top, margin - row, rule, &folds);
                self.set_anchored_top(buffer, rule, &folds, new_top);
                return;
            }
            // Below the bottom margin but on screen: move down by the shortfall.
            let shortfall = row + margin - last_row;
            let new_top = row_walk::row_start_after(buffer, top, rule, shortfall, &folds);
            self.set_anchored_top(buffer, rule, &folds, new_top);
            return;
        }

        // Further below than a screen: put the cursor on the bottom margin row.
        let cursor_row_start = row_walk::row_start_before(buffer, cursor.position, 0, rule, &folds);
        let rows_above = last_row.saturating_sub(margin);
        let new_top =
            row_walk::row_start_before(buffer, cursor_row_start, rows_above, rule, &folds);
        self.set_anchored_top(buffer, rule, &folds, new_top);
    }

    /// Return `(is_visible, cursor_near_top)` for wrap mode.
    ///
    /// Counts visual rows from `top_byte` toward the cursor; a cursor at the
    /// edge of the scroll margin is considered not visible so that the margin
    /// invariant is maintained.
    fn check_wrapped_visibility(
        &self,
        buffer: &mut Buffer,
        cursor: &Cursor,
        cursor_line_start: usize,
        viewport_lines: usize,
        effective_offset: usize,
        hidden_ranges: &[(usize, usize)],
    ) -> (bool, bool) {
        let wrap_config = self.make_wrap_config(buffer);
        let mut iter = buffer.line_iterator(self.top_byte(), 80);
        let mut visual_rows: usize = 0;
        let mut cursor_near_top = false;
        // Rows of the top line scrolled off above the screen. The walk below
        // counts from `top_byte` — the line's *start* — so without this the
        // cursor reads as that many rows higher than it is drawn.
        let hidden_above = self.top_view_line_offset();

        loop {
            let current_pos = iter.current_position();

            if current_pos >= cursor_line_start {
                if current_pos != cursor_line_start {
                    // Overshot — shouldn't happen in practice.
                    return (false, false);
                }
                let line_content = iter
                    .next_line()
                    .map(|(_, c)| c.trim_end_matches(['\n', '\r']).to_string())
                    .unwrap_or_default();
                let layout = Self::compute_line_layout(&line_content, &wrap_config);
                let segments_count = layout.len().max(1);
                let cursor_column = cursor.position.saturating_sub(cursor_line_start);
                let (cursor_segment_idx, _) =
                    crate::view::line_wrap_cache::byte_position_in_layout(&layout, cursor_column);
                visual_rows += cursor_segment_idx.min(segments_count - 1) + 1;
                let rows_from_top = visual_rows.saturating_sub(hidden_above);

                // rows_from_top is 1-based here; > effective_offset gives the same
                // margin as lines_from_top >= effective_offset in no-wrap mode.
                let vis = rows_from_top > effective_offset
                    && rows_from_top <= viewport_lines.saturating_sub(effective_offset);
                if !vis && rows_from_top <= effective_offset {
                    cursor_near_top = true;
                }
                return (vis, cursor_near_top);
            }

            // Skip a complete hidden fold region at once.
            if let Some((_, end)) = Self::containing_hidden_range(hidden_ranges, current_pos) {
                while iter.current_position() < end && iter.current_position() < cursor_line_start {
                    if iter.next_line().is_none() {
                        break;
                    }
                }
                continue;
            }

            if let Some((_, line_content)) = iter.next_line() {
                let layout =
                    Self::compute_line_layout(line_content.trim_end_matches('\n'), &wrap_config);
                visual_rows += layout.len();
                if visual_rows.saturating_sub(hidden_above) >= viewport_lines {
                    return (false, false);
                }
            } else {
                return (false, false);
            }
        }
    }

    /// Return `(is_visible, cursor_near_top)` for no-wrap mode.
    fn check_nowrap_visibility(
        &self,
        buffer: &mut Buffer,
        cursor_line_start: usize,
        viewport_lines: usize,
        effective_offset: usize,
        hidden_ranges: &[(usize, usize)],
    ) -> (bool, bool) {
        // How many rows down from the top the cursor's line sits — with soft
        // wrap off a row is a line, so this counts line starts. Walking them
        // rather than reading the lines is what keeps it a screenful of work on
        // a file whose lines are megabytes.
        let mut pos = self.top_byte();
        let mut lines_from_top: usize = 0;
        let mut budget = viewport_lines.max(1).saturating_mul(ROW_SCAN_BYTES_PER_ROW);

        while pos < cursor_line_start && lines_from_top < viewport_lines {
            if let Some((_, end)) = Self::containing_hidden_range(hidden_ranges, pos) {
                // A collapsed body draws as its header's single row: step over
                // it without counting the lines inside.
                pos = end.min(cursor_line_start);
                continue;
            }
            if budget == 0 {
                break;
            }
            let Some(next) = buffer.next_line_start_within(pos, budget.min(CLAMP_SCAN_BYTES))
            else {
                break;
            };
            budget = budget.saturating_sub(next - pos);
            pos = next;
            lines_from_top += 1;
        }

        let cursor_near_top = lines_from_top < effective_offset;
        let visible = lines_from_top >= effective_offset
            && lines_from_top < viewport_lines.saturating_sub(effective_offset);
        tracing::trace!(
            "ensure_visible (no wrap): lines_from_top={}, effective_offset={}, visible={}",
            lines_from_top,
            effective_offset,
            visible
        );
        (visible, cursor_near_top)
    }

    /// Scroll `top_byte` / `top_view_line_offset` so the cursor lands inside
    /// the scroll margin (wrap mode). `effective_offset` is the margin depth.
    fn scroll_to_cursor_wrapped(
        &mut self,
        buffer: &mut Buffer,
        cursor: &Cursor,
        cursor_line_start: usize,
        effective_offset: usize,
        cursor_near_top: bool,
        hidden_ranges: &[(usize, usize)],
    ) {
        let viewport_lines = self.visible_line_count().max(1);
        let target_visual_rows = if cursor_near_top {
            effective_offset + 1
        } else {
            viewport_lines.saturating_sub(effective_offset)
        };
        let wrap_config = self.make_wrap_config(buffer);
        let mut iter = buffer.line_iterator(cursor_line_start, 80);
        let mut visual_rows_counted: usize = 0;
        let mut cursor_segment_idx_in_line: usize = 0;

        // Count rows from the cursor's own line up to the cursor position.
        if let Some((_, line_content)) = iter.next_line() {
            let line_text = line_content.trim_end_matches('\n');
            let layout = Self::compute_line_layout(line_text, &wrap_config);
            let cursor_column = cursor.position.saturating_sub(cursor_line_start);
            let (cursor_segment_idx, _) =
                crate::view::line_wrap_cache::byte_position_in_layout(&layout, cursor_column);
            cursor_segment_idx_in_line = cursor_segment_idx;
            visual_rows_counted += cursor_segment_idx + 1;
        } else {
            // EOF after trailing newline — empty logical line needs 1 row.
            visual_rows_counted += 1;
        }

        // Fast path: the cursor's own line has enough wrap segments above the
        // cursor to satisfy the scroll margin. Stay on this line and adjust
        // `top_view_line_offset` instead of walking further back. Without
        // this, Up-arrow onto the last row of a long wrapped paragraph would
        // teleport the cursor many rows down (issue #1574, step 16).
        if cursor_near_top && visual_rows_counted >= target_visual_rows {
            self.set_top_byte_with_limit(buffer, &[], &[], cursor_line_start);
            self.set_top_view_line_offset(
                cursor_segment_idx_in_line.saturating_sub(effective_offset),
            );
            return;
        }

        // The new top is a row *inside* the cursor's line. The backward walk
        // below can only land on a line start, which is enough while an earlier
        // line supplies the rows above the cursor; when the cursor's own line
        // supplies them all it has nowhere to go and leaves the top put — every
        // scroll, on a one-line file (issue #1806). `scroll_down_visual`, which
        // `PageDown` runs, has always parked the top inside a line this way.
        if !cursor_near_top && visual_rows_counted >= target_visual_rows {
            self.set_top_byte_with_limit(buffer, &[], &[], cursor_line_start);
            self.set_top_view_line_offset(visual_rows_counted - target_visual_rows);
            return;
        }

        // Walk backward counting visual rows until we accumulate target_visual_rows.
        // When scrolling UP and the walk overshoots, set `top_view_line_offset`
        // within the landing line so the cursor ends up at exactly
        // `effective_offset` rows from the new top (issue #1574, step 16).
        // This is intentionally not done for scroll-DOWN — that path relies on
        // landing at line start (`top_view_line_offset = 0`).
        iter = buffer.line_iterator(cursor_line_start, 80);
        let mut top_offset_in_landing_line: usize = 0;

        while visual_rows_counted < target_visual_rows {
            if iter.prev().is_none() {
                break;
            }
            // Skip hidden fold regions backward.
            while let Some((start, _)) =
                Self::containing_hidden_range(hidden_ranges, iter.current_position())
            {
                while iter.current_position() >= start {
                    if iter.prev().is_none() {
                        break;
                    }
                }
            }
            if let Some((_, line_content)) = iter.next_line() {
                let line_text = line_content.trim_end_matches('\n');
                let layout = Self::compute_line_layout(line_text, &wrap_config);
                let added = layout.len().max(1);
                let new_total = visual_rows_counted + added;
                if cursor_near_top && new_total >= target_visual_rows {
                    let rows_from_this_line =
                        target_visual_rows.saturating_sub(visual_rows_counted);
                    top_offset_in_landing_line = added.saturating_sub(rows_from_this_line);
                    iter.prev();
                    break;
                }
                visual_rows_counted = new_total;
                iter.prev();
            }
        }

        let new_top_byte = iter.current_position();
        self.set_top_byte_with_limit(buffer, &[], &[], new_top_byte);
        self.set_top_view_line_offset(top_offset_in_landing_line);
        if cursor_near_top {}
    }

    /// Scroll `top_byte` so the cursor lands at `target_rows_from_top` logical
    /// lines from the new viewport top (no-wrap mode).
    fn scroll_to_cursor_nowrap(
        &mut self,
        buffer: &mut Buffer,
        cursor_line_start: usize,
        target_rows_from_top: usize,
        hidden_ranges: &[(usize, usize)],
    ) {
        let mut iter = buffer.line_iterator(cursor_line_start, 80);
        let mut visible_counted: usize = 0;

        while visible_counted < target_rows_from_top {
            if iter.prev().is_none() {
                break;
            }
            // Skip hidden fold regions backward.
            while let Some((start, _)) =
                Self::containing_hidden_range(hidden_ranges, iter.current_position())
            {
                while iter.current_position() >= start {
                    if iter.prev().is_none() {
                        break;
                    }
                }
            }
            visible_counted += 1;
        }

        let new_top_byte = iter.current_position();
        self.set_top_byte_with_limit(buffer, &[], &[], new_top_byte);
        self.set_top_view_line_offset(0);
    }

    /// Ensure a column is visible with horizontal scroll offset applied
    ///
    /// # Arguments
    /// * `column` - The column position within the line (0-indexed)
    /// * `line_length` - The length of the line content (without newline)
    /// * `buffer` - The buffer (for calculating gutter width)
    pub fn ensure_column_visible(
        &mut self,
        column: usize,
        line_length: usize,
        buffer: &mut Buffer,
    ) {
        // A view that never scrolls sideways (a widget panel) stays pinned
        // at column 0 whatever the cursor does.
        if !self.horizontal_scroll_enabled {
            self.left_column = 0;
            return;
        }
        // `self.width` is the content width; split layout has already removed
        // any vertical scrollbar column.
        let gutter_width = self.gutter_width(buffer);
        let visible_width = (self.width as usize).saturating_sub(gutter_width);

        if visible_width == 0 {
            return; // Terminal too narrow
        }

        // If viewport is too small for scroll offset, use what we can
        let effective_offset = self.horizontal_scroll_offset.min(visible_width / 2);

        // Calculate the ideal left and right boundaries with scroll offset
        let ideal_left = self.left_column + effective_offset;
        let ideal_right = self.left_column + visible_width.saturating_sub(effective_offset);

        if column < ideal_left {
            // Cursor is to the left of the ideal zone - scroll left
            self.left_column = column.saturating_sub(effective_offset);
        } else if column >= ideal_right {
            // Cursor is to the right of the ideal zone - scroll right
            // Place cursor at (visible_width - effective_offset - 1) to keep it in valid range [0, visible_width-1]
            let target_position = visible_width
                .saturating_sub(effective_offset)
                .saturating_sub(1);
            self.left_column = column.saturating_sub(target_position);
        }

        // BUGFIX: Limit left_column to ensure content is always visible
        // Don't scroll past the point where the end of the line would be off-screen to the left
        // This prevents the viewport from scrolling into "empty space" past the line content
        if line_length > 0 {
            // Calculate the maximum left_column that still shows some content
            // Account for cursor potentially being one position past the line content (at position line_length)
            // If the line is shorter than visible width, left_column should be 0
            // Otherwise, allow scrolling enough to show position line_length at the last visible column
            let max_left_column = line_length.saturating_sub(visible_width.saturating_sub(1));

            // Limit left_column to max_left_column
            if self.left_column > max_left_column {
                self.left_column = max_left_column;
            }
        }
    }

    /// Get the cursor screen position (x, y) which is (col, row) for rendering
    /// This returns the position relative to the viewport, accounting for horizontal scrolling
    ///
    /// NOTE: This function is kept for popup positioning and multi-cursor display,
    /// but is NO LONGER used for primary cursor rendering, which now happens during
    /// the line rendering loop in split_rendering.rs to eliminate duplicate line iteration.
    pub fn cursor_screen_position(&self, buffer: &mut Buffer, cursor: &Cursor) -> (u16, u16) {
        // Find line start using iterator
        let cursor_iter = buffer.line_iterator(cursor.position, 80);
        let line_start = cursor_iter.current_position();
        let column = cursor.position.saturating_sub(line_start);

        // Wrap config used for both visual-row counting (lines above the
        // cursor) and the cursor's own intra-line position. Built once.
        let wrap_config = if self.line_wrap_enabled {
            Some(self.make_wrap_config(buffer))
        } else {
            None
        };

        // Count visual rows from top_byte up to (but not including) the
        // cursor's line. With wrap enabled, lines above the cursor may
        // occupy multiple visual rows; counting logical lines anchors
        // popups (e.g. completion) to the wrong screen row in heavily
        // wrapped buffers — see issue #1794.
        let mut iter = buffer.line_iterator(self.top_byte(), 80);
        let mut screen_row: usize = 0;

        while let Some((line_byte, content)) = iter.next_logical_line() {
            if line_byte >= line_start {
                break;
            }
            if let Some(ref config) = wrap_config {
                let line_end = iter.current_position();
                let line_text = content.trim_end_matches(['\n', '\r']);
                screen_row += Self::count_visual_rows_for_line(
                    line_byte,
                    line_end,
                    line_text,
                    config,
                    &[],
                    &[],
                    None,
                );
            } else {
                screen_row += 1;
            }
        }

        // Calculate screen column and additional wrapped rows if line wrapping is enabled
        let (screen_col, additional_rows) = if let Some(ref config) = wrap_config {
            // Get the line text for wrapping
            let mut line_iter = buffer.line_iterator(line_start, 80);
            let line_text = if let Some((_start, content)) = line_iter.next_logical_line() {
                // Remove trailing newline if present
                content.trim_end_matches(['\n', '\r']).to_string()
            } else {
                String::new()
            };

            // Wrap the line via the renderer's word-boundary wrap so the
            // returned screen coordinates match where the renderer draws
            // the cursor.
            let layout = Self::compute_line_layout(&line_text, config);

            // Find which ViewLine the cursor is in and its visual column.
            let (segment_idx, col_in_segment) =
                crate::view::line_wrap_cache::byte_position_in_layout(&layout, column);

            (col_in_segment as u16, segment_idx)
        } else {
            // No wrapping - account for horizontal scrolling
            let screen_col = column.saturating_sub(self.left_column) as u16;
            (screen_col, 0)
        };

        // If `top_byte` sits mid-line (visual offset into the first
        // visible logical line), the on-screen origin is shifted up by
        // that offset.
        let total_row = (screen_row + additional_rows).saturating_sub(self.top_view_line_offset());

        // Return (x, y) which is (col, row)
        (screen_col, total_row as u16)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::buffer::Buffer;
    use crate::model::cursor::Cursor;

    /// One value says what the next placement does about the cursor: the
    /// last thing to scroll the view decides, and a row hold ends when the
    /// cursor leaves its head — not before, and not by being asked about.
    #[test]
    fn ensure_visible_is_one_value_with_its_transitions_in_one_place() {
        let mut vp = Viewport::new(80, 24);
        assert_eq!(vp.ensure_visible, EnsureVisible::Follow);

        vp.hold_rows_while_head_at(7);
        vp.set_skip_ensure_visible();
        assert!(
            vp.should_skip_ensure_visible(),
            "a scroll after a drag holds all"
        );
        vp.hold_rows_while_head_at(7);
        assert!(
            !vp.should_skip_ensure_visible(),
            "a drag after a scroll holds only the rows"
        );

        assert!(vp.ensure_visible.holds_rows_at(7));
        assert!(!vp.ensure_visible.holds_rows_at(8));
        assert!(vp.ensure_visible.holds_rows_at(7), "asking spends nothing");
        vp.spend_row_hold(7);
        assert!(
            vp.ensure_visible.holds_rows_at(7),
            "the cursor is still at the head"
        );
        vp.spend_row_hold(8);
        assert_eq!(vp.ensure_visible, EnsureVisible::Follow);

        vp.set_skip_ensure_visible();
        vp.clear_skip_ensure_visible();
        assert_eq!(vp.ensure_visible, EnsureVisible::Follow);
    }

    /// The scroll clamp leaves the viewport where it was pointed when it
    /// cannot finish counting the rows below.
    ///
    /// With soft wrap off a row is a line, so the clamp asks "are there a
    /// screenful of line starts below this position" and backs the viewport up
    /// when there are not. The walk that answers is bounded — it has to be, on
    /// a file whose next line break is megabytes away — but a budget for the
    /// walk as a whole rather than per row it counts runs out partway down a
    /// pane of ten-kilobyte lines. The clamp then reads an unfinished count as
    /// "no more rows" and hauls the position back up, and the file will not
    /// scroll past its first screen.
    #[test]
    fn the_clamp_does_not_back_up_on_a_count_it_could_not_finish() {
        // Forty rows of ten-kilobyte lines is four hundred kilobytes to count,
        // well past any single flat budget the walk would carry.
        let width = 10 * 1024;
        let lines = 200;
        let content: String = (0..lines)
            .map(|_| format!("{}\n", "x".repeat(width - 1)))
            .collect();
        let mut buffer = Buffer::from_str_test(&content);

        let mut vp = Viewport::new(120, 40); // wrap off by default
                                             // A position near the top, with hundreds of lines below it: the clamp
                                             // has no reason to move it.
        let proposed = width * 5;
        vp.set_top_byte_with_limit(&mut buffer, &[], &[], proposed);

        assert_eq!(
            vp.top_byte(),
            proposed,
            "the clamp pulled the viewport back from byte {proposed} to {} with \
             {} lines still below it",
            vp.top_byte(),
            lines - 5
        );
    }

    #[test]
    fn scroll_past_wrapped_virtual_rows_on_the_last_line() {
        let mut buffer = Buffer::from_str_test("a\nb");
        let mut vp = Viewport::new(80, 3);
        vp.line_wrap_enabled = true;

        // A deletion at the last line occupies five rows. A full last
        // page starts three rows into that line, even on repeated scroll.
        for delta in [7, 8] {
            vp.scroll_down(&mut buffer, &[], &[2; 5], &[], delta);
            assert_eq!((vp.top_byte(), vp.top_view_line_offset()), (2, 3));
        }
    }

    /// The capped count agrees with the plain one whenever it does not
    /// saturate — the guarantee that lets scroll math use it everywhere.
    #[test]
    fn capped_row_count_matches_the_plain_count() {
        let content = format!(
            "short\n{}\nanother short line\n",
            "word ".repeat(400) // ~2 KB: wraps to many rows, still under budget
        );
        let mut buffer = Buffer::from_str_test(&content);
        let wrap_config = WrapConfig::new(80, 5, true, false);

        let mut plain = Vec::new();
        {
            let mut iter = buffer.line_iterator(0, 80);
            while let Some((line_start, text)) = iter.next_logical_line() {
                let line_end = iter.current_position();
                plain.push(Viewport::count_visual_rows_for_line(
                    line_start,
                    line_end,
                    text.trim_end_matches(['\n', '\r']),
                    &wrap_config,
                    &[],
                    &[],
                    None,
                ));
            }
        }

        let mut capped = Vec::new();
        {
            let mut iter = buffer.line_iterator(0, 80);
            // A cap far above any of these lines' row counts: nothing saturates.
            while let Some((_, rows, line_end)) = Viewport::next_line_visual_rows_capped(
                &mut iter,
                10_000,
                &wrap_config,
                &[],
                &[],
                None,
            ) {
                assert!(line_end.is_some(), "no line here should saturate");
                capped.push(rows);
            }
        }

        assert_eq!(plain, capped);
        assert!(plain.iter().any(|&r| r > 1), "the middle line must wrap");
    }

    /// The budget never exceeds one `LineIterator` piece, however large a `cap`
    /// it is asked for — two callers inflate `cap` by `top_view_line_offset`,
    /// which grows without bound as you page into one enormous line.
    #[test]
    fn row_budget_never_exceeds_one_read_piece() {
        let wrap_config = WrapConfig::new(200, 5, true, false);

        // A viewport-sized cap stays well inside the ceiling...
        assert!(Viewport::row_budget_bytes(40, &wrap_config) < MAX_LINE_BYTES);
        // ...and an offset-inflated one is clamped rather than believed.
        for cap in [1_000, 30_000, usize::MAX] {
            assert_eq!(
                Viewport::row_budget_bytes(cap, &wrap_config),
                MAX_LINE_BYTES,
                "cap {cap} escaped the budget ceiling"
            );
        }
    }

    /// Issue #1806: a line far taller than the viewport is answered from a
    /// bounded prefix. The count saturates at the cap, the line end is
    /// withheld (the read stopped mid-line), and — the whole point — the
    /// iterator never walked the megabytes behind it.
    #[test]
    fn capped_row_count_saturates_on_a_huge_line() {
        let content = format!("{}\n", "word ".repeat(400_000)); // ~2 MB, one line
        let mut buffer = Buffer::from_str_test(&content);
        let wrap_config = WrapConfig::new(80, 5, true, false);

        let mut iter = buffer.line_iterator(0, 80);
        let (line_start, rows, line_end) =
            Viewport::next_line_visual_rows_capped(&mut iter, 30, &wrap_config, &[], &[], None)
                .expect("a line");

        assert_eq!(line_start, 0);
        assert_eq!(rows, 30, "reported as exactly the cap");
        assert!(line_end.is_none(), "a saturating count parks mid-line");
        assert!(
            iter.current_position() < 100_000,
            "read {} bytes of a 2 MB line to lay out 30 rows",
            iter.current_position()
        );
    }

    /// A short line is still returned whole and exactly, even under a cap it
    /// could never reach.
    #[test]
    fn capped_row_count_is_exact_below_the_cap() {
        let mut buffer = Buffer::from_str_test("alpha\nbeta\n");
        let wrap_config = WrapConfig::new(80, 5, true, false);

        let mut iter = buffer.line_iterator(0, 80);
        let (line_start, rows, line_end) =
            Viewport::next_line_visual_rows_capped(&mut iter, 30, &wrap_config, &[], &[], None)
                .expect("a line");
        assert_eq!((line_start, rows), (0, 1));
        assert_eq!(line_end, Some(6), "iterator sits on the next line");
    }

    /// The path that made opening a 53 MB single-line file take ~19 s: it asked
    /// for the line's full row count when it only needed to know the line fills
    /// the screen. Same result, without that count.
    ///
    /// Asserted on work, not the clock: a full row count only ever goes through
    /// the row-count cache, so an empty cache after the clamp *is* the statement
    /// that the line was never wrapped — and it means that on a loaded CI box
    /// too.
    #[test]
    fn clamping_a_huge_line_does_not_count_the_whole_line() {
        let content = format!("{}\n", "word ".repeat(200_000)); // ~1 MB, one line
        let mut buffer = Buffer::from_str_test(&content);
        let mut vp = Viewport::new(80, 24);
        vp.line_wrap_enabled = true;

        vp.set_top_byte_with_limit(&mut buffer, &[], &[], 0);

        assert_eq!(vp.top_byte(), 0, "the proposed top still stands");
        assert!(
            vp.wrap_row_cache.is_empty(),
            "the clamp computed and cached a full row count for the huge line"
        );
    }

    /// Control for the test above: without it, an empty cache could equally
    /// mean the clamp never ran.
    #[test]
    fn clamping_ordinary_lines_does_count_them() {
        let content = "a short line\n".repeat(200);
        let mut buffer = Buffer::from_str_test(&content);
        let mut vp = Viewport::new(80, 24);
        vp.line_wrap_enabled = true;

        vp.set_top_byte_with_limit(&mut buffer, &[], &[], 0);

        assert!(
            !vp.wrap_row_cache.is_empty(),
            "the clamp should count ordinary lines exactly, and cache them"
        );
    }

    #[test]
    fn test_viewport_new() {
        let vp = Viewport::new(80, 24);
        assert_eq!(vp.width, 80);
        assert_eq!(vp.height, 24);
        assert_eq!(vp.top_byte(), 0);
    }

    #[test]
    fn test_scroll_up_down() {
        // Create a buffer with more lines than the viewport to make scrolling possible
        let mut content = String::new();
        for i in 1..=50 {
            if i > 1 {
                content.push('\n');
            }
            content.push_str(&format!("line{}", i));
        }
        let mut buffer = Buffer::from_str_test(&content);
        let mut vp = Viewport::new(80, 24);

        vp.scroll_down(&mut buffer, &[], &[], &[], 10);
        // Check that we scrolled down (top_byte should be > 0)
        assert!(vp.top_byte() > 0);

        let prev_top = vp.top_byte();
        vp.scroll_up(&mut buffer, &[], &[], &[], 5);
        // Check that we scrolled up (top_byte should be less than before)
        assert!(vp.top_byte() < prev_top);

        vp.scroll_up(&mut buffer, &[], &[], &[], 100);
        assert_eq!(vp.top_byte(), 0); // Can't scroll past 0
    }

    /// A collapsed fold draws one header row, so a scroll of N rows must
    /// cross it for free. Counting its hidden lines instead spends the whole
    /// page budget on rows nobody sees and the viewport barely moves.
    #[test]
    fn scroll_skips_collapsed_fold_bodies() {
        // 200 lines; lines 10..=99 (0-based) are hidden behind a header at 9.
        let mut content = String::new();
        for i in 0..200 {
            content.push_str(&format!("line{i}\n"));
        }
        let mut buffer = Buffer::from_str_test(&content);
        let line_start = |n: usize| -> usize {
            content
                .split_inclusive('\n')
                .take(n)
                .map(|l| l.len())
                .sum::<usize>()
        };
        let hidden = [(line_start(10), line_start(100))];

        // 24 rendered rows down from line 0: lines 0..=9 are ten rows, the
        // fold body is none, so the remaining 14 land on line 114.
        let mut vp = Viewport::new(80, 30);
        vp.scroll_down(&mut buffer, &[], &[], &hidden, 24);
        assert_eq!(vp.top_byte(), line_start(114));

        // Scrolling back the same distance returns to the start.
        vp.scroll_up(&mut buffer, &[], &[], &hidden, 24);
        assert_eq!(vp.top_byte(), 0);

        // A step that ends inside the fold lands past it, never on a hidden
        // line — the cursor follows the viewport top, so it must be visible.
        let mut vp = Viewport::new(80, 30);
        vp.scroll_down(&mut buffer, &[], &[], &hidden, 10);
        assert_eq!(vp.top_byte(), line_start(100));

        // Without the fold the same walk is pure logical lines.
        let mut vp = Viewport::new(80, 30);
        vp.scroll_down(&mut buffer, &[], &[], &[], 24);
        assert_eq!(vp.top_byte(), line_start(24));
    }

    #[test]
    fn center_on_position_unwrapped_centers_logical_line() {
        // 50 single-row lines, height 24 → half = 12. Centering on line
        // index 29 should put the viewport top 12 logical lines above it.
        let mut content = String::new();
        for i in 0..50 {
            content.push_str(&format!("line{i}\n"));
        }
        let mut buffer = Buffer::from_str_test(&content);
        let mut vp = Viewport::new(80, 24); // wrap off by default

        let pos = buffer.line_start_offset(29).unwrap();
        vp.center_on_position(&mut buffer, pos);

        assert_eq!(buffer.get_line_number(vp.top_byte()), 29 - 12);
        assert_eq!(vp.top_view_line_offset(), 0);
    }

    #[test]
    fn center_on_position_wrapped_counts_visual_rows() {
        // A long line that wraps into many visual rows sits directly above
        // the match. Naive logical-line centering (match_line - height/2)
        // would scroll the top back past the long line and push the match
        // off the bottom of the pane; visual-row centering must instead
        // stop *inside* the long line so the match stays centered.
        let mut content = String::new();
        for i in 0..18 {
            content.push_str(&format!("short{i}\n"));
        }
        content.push_str(&"x".repeat(400)); // line 18: wraps into >5 rows
        content.push('\n');
        content.push_str("THE_MATCH\n"); // line 19
        for i in 0..10 {
            content.push_str(&format!("tail{i}\n"));
        }
        let mut buffer = Buffer::from_str_test(&content);

        let mut vp = Viewport::new(40, 10); // half = 5
        vp.line_wrap_enabled = true;

        let pos = buffer.line_start_offset(19).unwrap();
        vp.center_on_position(&mut buffer, pos);

        // Visual-row centering lands the top inside the wrapped line just
        // above the match (line 18), not back at logical line 14.
        assert_eq!(
            buffer.get_line_number(vp.top_byte()),
            18,
            "top should sit within the wrapped line above the match"
        );
        assert!(
            vp.top_view_line_offset() > 0,
            "top should be partway down the wrapped line's visual rows"
        );
    }

    #[test]
    fn test_ensure_visible_with_cursor() {
        let mut buffer = Buffer::from_str_test("line1\nline2\nline3\nline4\nline5\nline6\nline7\nline8\nline9\nline10\nline11\nline12\nline13\nline14\nline15\nline16\nline17\nline18\nline19\nline20");
        let mut vp = Viewport::new(80, 10);

        // Find byte position of line 15 using iterator
        let mut iter = buffer.line_iterator(0, 80);
        let mut cursor_pos = 0;
        for i in 0..15 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 14 {
                    cursor_pos = line_start;
                    break;
                }
            }
        }

        let cursor = Cursor::new(cursor_pos);
        vp.ensure_visible(&mut buffer, &cursor, &[]);

        // Verify cursor is now visible by checking we scrolled appropriately
        assert!(vp.top_byte() > 0);
    }

    #[test]
    fn test_cursor_screen_position() {
        let mut buffer = Buffer::from_str_test("line1\nline2\nline3");
        let vp = Viewport::new(80, 24);

        let cursor = Cursor::new(6); // Start of line 1 ("line2")
        let (x, y) = vp.cursor_screen_position(&mut buffer, &cursor);
        // x is column (horizontal), y is row (vertical)
        assert_eq!(x, 0); // Column 0 (start of line)
        assert_eq!(y, 1); // Row 1 (second line, since top_line is 0)
    }

    /// Issue #1794: completion popup is anchored to the wrong screen row in
    /// heavily-wrapped buffers because the row count from `top_byte` to the
    /// cursor's line was being computed in *logical lines* rather than
    /// *visual rows*. With wrap enabled, lines above the cursor that occupy
    /// multiple visual rows must each contribute their full visual-row count.
    #[test]
    fn test_cursor_screen_position_with_wrapped_lines_above() {
        // Build 4 lines where each line wraps to ~3 visual rows in a 30-col
        // viewport. Identical wrap behaviour to the issue's repro: long
        // sentences that will be word-wrapped onto multiple rows.
        let long = "the quick brown fox jumps over the lazy dog and runs away";
        let content = format!("{long}\n{long}\n{long}\n{long}");
        let mut buffer = Buffer::from_str_test(&content);

        let mut vp = Viewport::new(30, 24);
        vp.line_wrap_enabled = true;
        vp.show_line_numbers = false; // simpler width math

        // Place the cursor at the END of line 4 (last logical line). With
        // ~30-col wrap, each of the 3 prior lines wraps to 3 visual rows
        // (= 9 rows total above), and the cursor's own line lands on its
        // last sub-row. The popup expects the cursor's true visual row.
        let cursor_pos = content.len();
        let cursor = Cursor::new(cursor_pos);
        let (_x, y) = vp.cursor_screen_position(&mut buffer, &cursor);

        // With 3 wrapped lines above (>=2 visual rows each) the cursor's
        // visual row must be at least 6. Pre-fix, this returns 3 + segment
        // (i.e. ~5) because the prior 3 lines were counted as 1 row each.
        assert!(
            y >= 6,
            "expected cursor visual row >= 6 (3 wrapped lines above × >=2 rows), got {y}"
        );
    }

    #[test]
    fn test_ensure_visible_cursor_above_viewport() {
        // Create buffer with many lines
        let mut buffer = Buffer::from_str_test("line1\nline2\nline3\nline4\nline5\nline6\nline7\nline8\nline9\nline10\nline11\nline12\nline13\nline14\nline15\nline16\nline17\nline18\nline19\nline20");
        let mut vp = Viewport::new(80, 10); // 10 lines visible

        // Scroll down to show lines 10-19 (top_byte at line 10)
        // scroll_to uses 1-based line numbers, so line 10 = argument 10
        vp.scroll_to(&mut buffer, 10);
        let _old_top_byte = vp.top_byte();

        // Verify we scrolled to around line 10
        let top_line = buffer.get_line_number(vp.top_byte());
        assert!(
            top_line >= 9,
            "Should have scrolled down to at least line 10"
        );

        // Now move cursor to line 5 (above the viewport)
        let mut iter = buffer.line_iterator(0, 80);
        let mut line_5_byte = 0;
        for i in 0..5 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 4 {
                    line_5_byte = line_start;
                    break;
                }
            }
        }
        let cursor = Cursor::new(line_5_byte);

        // Before fix, this should fail because ensure_visible doesn't detect cursor is above viewport
        vp.ensure_visible(&mut buffer, &cursor, &[]);

        // Verify that viewport scrolled up to make cursor visible
        // The viewport should now be positioned so cursor (line 5) is visible
        let new_top_line = buffer.get_line_number(vp.top_byte());
        let cursor_line = buffer.get_line_number(line_5_byte);
        assert!(
            cursor_line >= new_top_line,
            "Cursor line should be at or below top of viewport"
        );
        assert!(
            new_top_line < top_line,
            "Viewport should have scrolled up from line {}",
            top_line
        );

        // Verify cursor is within visible area
        let lines_from_top = cursor_line.saturating_sub(new_top_line);
        assert!(
            lines_from_top < vp.visible_line_count(),
            "Cursor should be within visible area"
        );

        // Verify cursor is placed near the scroll margin (not centered)
        // With minimal scroll, cursor above viewport is placed at scroll_offset from top
        let expected_offset = vp.scroll_offset.min(vp.visible_line_count() / 2);
        assert!(
            lines_from_top <= expected_offset + 1,
            "Cursor should be near scroll margin, expected around {}, got {}",
            expected_offset,
            lines_from_top
        );
    }

    #[test]
    fn test_ensure_visible_cursor_below_viewport_centers() {
        // Create buffer with many lines
        let mut buffer = Buffer::from_str_test("line1\nline2\nline3\nline4\nline5\nline6\nline7\nline8\nline9\nline10\nline11\nline12\nline13\nline14\nline15\nline16\nline17\nline18\nline19\nline20");
        let mut vp = Viewport::new(80, 10); // 10 lines visible

        // Start at top (line 1 visible)
        assert_eq!(vp.top_byte(), 0);

        // Move cursor to line 15 (below viewport)
        let mut iter = buffer.line_iterator(0, 80);
        let mut line_15_byte = 0;
        for i in 0..15 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 14 {
                    line_15_byte = line_start;
                    break;
                }
            }
        }
        let cursor = Cursor::new(line_15_byte);

        vp.ensure_visible(&mut buffer, &cursor, &[]);

        // Verify cursor is placed near the bottom scroll margin (not centered)
        // With minimal scroll, cursor below viewport is placed at (viewport - scroll_offset) from top
        let new_top_line = buffer.get_line_number(vp.top_byte());
        let cursor_line = buffer.get_line_number(line_15_byte);
        let lines_from_top = cursor_line.saturating_sub(new_top_line);

        let viewport_lines = vp.visible_line_count();
        let expected_offset = vp.scroll_offset.min(viewport_lines / 2);
        let expected_bottom = viewport_lines.saturating_sub(expected_offset + 1);
        assert!(
            lines_from_top >= expected_bottom.saturating_sub(1),
            "Cursor should be near bottom margin when jumping down, expected around {}, got {}",
            expected_bottom,
            lines_from_top
        );
    }

    #[test]
    fn column_visible_simple_uses_explicit_render_width() {
        // Compose mode can render a narrow centered page inside a wide viewport.
        let mut vp = Viewport::new(80, 24);
        vp.line_wrap_enabled = false;
        vp.horizontal_scroll_offset = 0;

        let left_column = vp.column_visible_simple(12, 13, 6, 0);

        assert_eq!(
            left_column, 7,
            "the layout path must use its passed render width, not viewport width"
        );
    }

    /// A pane that scrolled sideways, then began to wrap while its view was
    /// held (scroll sync holds a partner's), is drawn from column 0.
    #[test]
    fn a_wrapped_view_has_no_column_scroll_while_held() {
        let mut vp = Viewport::new(80, 24);
        vp.left_column = 170;
        vp.set_skip_ensure_visible();

        vp.line_wrap_enabled = false;
        assert_eq!(vp.layout_column_scroll(&[], &Cursor::new(0), 80, 0), 170);
        vp.line_wrap_enabled = true;
        assert_eq!(vp.layout_column_scroll(&[], &Cursor::new(0), 80, 0), 0);
    }

    #[test]
    fn ensure_column_visible_does_not_reserve_scrollbar_inside_content_width() {
        let mut buffer = Buffer::from_str_test("x".repeat(20).as_str());
        let mut vp = Viewport::new(10, 24);
        vp.line_wrap_enabled = false;
        vp.horizontal_scroll_offset = 0;

        // The one-line buffer has a six-column gutter, leaving columns 0..=3
        // visible within the viewport's content width.
        vp.ensure_column_visible(3, 20, &mut buffer);

        assert_eq!(vp.left_column, 0);
    }

    #[test]
    fn test_ensure_column_visible_resets_to_zero() {
        // Test that horizontal scroll is reset when cursor moves to column 0
        // This simulates what happens after pressing Enter on a long line
        let mut buffer = Buffer::from_str_test("a".repeat(100).as_str());
        let mut vp = Viewport::new(80, 24);
        vp.line_wrap_enabled = false;

        // First, scroll right by moving cursor to end of line
        let cursor_at_end = Cursor::new(100);
        vp.ensure_visible(&mut buffer, &cursor_at_end, &[]);

        println!("After moving to position 100:");
        println!("  left_column = {}", vp.left_column);

        // Verify we've scrolled right
        assert!(
            vp.left_column > 0,
            "Should have scrolled right, but left_column = {}",
            vp.left_column
        );

        // Now simulate pressing Enter: newline is added, cursor moves to start of new line
        // Add the newline to the buffer
        // Note: In real usage the buffer would be modified, but for this test we just
        // need to test ensure_column_visible with cursor at column 0

        // Test ensure_column_visible directly with column=0 and the current left_column
        // This simulates what should happen when cursor is at column 0 on a new line
        vp.ensure_column_visible(0, 0, &mut buffer); // column=0, line_length=0 (empty new line)

        println!("After ensure_column_visible(0, 0):");
        println!("  left_column = {}", vp.left_column);

        assert_eq!(
            vp.left_column, 0,
            "left_column should be reset to 0 when cursor is at column 0, but got {}",
            vp.left_column
        );
    }

    /// Regression for #1689 follow-up: in wrap mode with
    /// `top_view_line_offset > 0`, the early-return at the top of
    /// `ensure_visible` used to fire for *any* cursor below `top_byte`,
    /// stranding cursors that were many lines below the viewport. Verify
    /// the early-return now defers to a real scroll when the cursor is
    /// far below (more than 2x viewport height in source lines).
    #[test]
    fn test_ensure_visible_far_below_top_with_wrap_offset_does_scroll() {
        // 200 lines so we have plenty of room for "far below".
        let mut content = String::new();
        for i in 0..200 {
            content.push_str(&format!("line_{i}\n"));
        }
        let mut buffer = Buffer::from_str_test(&content);

        let mut vp = Viewport::new(80, 10); // 10 visible lines
        vp.line_wrap_enabled = true;

        // Park top_byte at line 5 and inject a non-zero wrap offset to
        // trigger the wrap-mode early-return. (Real users hit this state
        // via the wrap-aware scroll-up path, but we set it manually here.)
        let mut iter = buffer.line_iterator(0, 80);
        let mut line_5_byte = 0;
        for i in 0..5 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 4 {
                    line_5_byte = line_start;
                    break;
                }
            }
        }
        vp.set_top_byte(line_5_byte);
        vp.set_top_view_line_offset(2); // > 0 → triggers the early-return path

        let top_before = vp.top_byte();

        // Move cursor to line 100 — way below `top_byte` (10*2=20 viewport
        // heights of 1 source line each, so cursor at line 100 is well
        // beyond `top_line + 2*viewport_height`).
        let mut iter = buffer.line_iterator(0, 80);
        let mut line_100_byte = 0;
        for i in 0..100 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 99 {
                    line_100_byte = line_start;
                    break;
                }
            }
        }
        let cursor = Cursor::new(line_100_byte);

        vp.ensure_visible(&mut buffer, &cursor, &[]);

        assert_ne!(
            vp.top_byte(),
            top_before,
            "ensure_visible must scroll when the cursor is far below the viewport \
             top, even in wrap mode with `top_view_line_offset > 0`. Pre-fix this \
             early-returned at the top of `ensure_visible` and the viewport stalled."
        );

        // Cursor should now be inside the viewport's source-line range.
        let new_top_line = buffer.get_line_number(vp.top_byte());
        let cursor_line = buffer.get_line_number(line_100_byte);
        let viewport_height = vp.visible_line_count();
        assert!(
            cursor_line >= new_top_line && cursor_line < new_top_line + viewport_height,
            "After scrolling, cursor line {cursor_line} should be inside viewport \
             line range [{new_top_line}, {})",
            new_top_line + viewport_height
        );
    }

    /// Companion case: in the SAME wrap-mode + `top_view_line_offset > 0`
    /// state, a cursor that's only slightly below the viewport top must
    /// still trigger the early-return so we don't undo the wrap-aware
    /// scroll machinery that was added for #1574. The fix's heuristic is
    /// "skip when cursor is within 2x viewport-height of top".
    #[test]
    fn test_ensure_visible_close_below_top_with_wrap_offset_still_skips() {
        let mut content = String::new();
        for i in 0..50 {
            content.push_str(&format!("line_{i}\n"));
        }
        let mut buffer = Buffer::from_str_test(&content);

        let mut vp = Viewport::new(80, 10);
        vp.line_wrap_enabled = true;
        // A 50-line file is well inside the index's ceilings, so this frame has
        // a row pass and that pass owns vertical placement — the state the
        // deferral is *for*. See `..._with_no_row_pass_scrolls` below for the
        // other side.
        vp.row_pass_owns_placement = true;

        let mut iter = buffer.line_iterator(0, 80);
        let mut line_5_byte = 0;
        for i in 0..5 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 4 {
                    line_5_byte = line_start;
                    break;
                }
            }
        }
        vp.set_top_byte(line_5_byte);
        vp.set_top_view_line_offset(2);

        let top_before = vp.top_byte();

        // Cursor at line 8 — only 3 lines below top, well within 2x
        // viewport height (=20). Should hit the early-return: viewport
        // unchanged, deferred to render-time `ensure_visible_in_layout`.
        let mut iter = buffer.line_iterator(0, 80);
        let mut line_8_byte = 0;
        for i in 0..8 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 7 {
                    line_8_byte = line_start;
                    break;
                }
            }
        }
        let cursor = Cursor::new(line_8_byte);

        vp.ensure_visible(&mut buffer, &cursor, &[]);

        assert_eq!(
            vp.top_byte(),
            top_before,
            "Cursor close below top in wrap mode must still defer to \
             ensure_visible_in_layout (the #1574 invariant). Got top_byte={}, expected {}",
            vp.top_byte(),
            top_before
        );
    }

    /// The other side: with no wrap index there is no row pass to defer to, so
    /// a cursor below the screen must move the viewport — and can only do so by
    /// parking the top *inside* the line, the file being one line.
    ///
    /// Both halves failed before: cursor-follow only ever landed on a line
    /// start, and once an offset was set `ensure_visible` returned early for
    /// every later scroll, so `Down` stopped at the first screenful (#1806).
    #[test]
    fn test_ensure_visible_inside_one_long_line_with_no_row_pass_scrolls() {
        // One line, no newline: the file is a single wrapped paragraph, so
        // there is no earlier line for the backward walk to use.
        let content = "x".repeat(4000);
        let mut buffer = Buffer::from_str_test(&content);

        let mut vp = Viewport::new(80, 10);
        vp.line_wrap_enabled = true;
        // No row pass for this frame, so the byte-oriented pass places the
        // viewport. This buffer is small, so that is the row-counted path, not
        // the anchored one — `addresses_rows_by_byte` covers large files only.
        assert!(!vp.row_pass_owns_placement);

        // Top of the file, and a cursor far enough into the line to be well
        // below a 10-row viewport at any plausible row width.
        vp.set_top_byte(0);
        vp.set_top_view_line_offset(0);
        let cursor = Cursor::new(2000);

        vp.ensure_visible(&mut buffer, &cursor, &[]);

        assert!(
            vp.top_view_line_offset() > 0,
            "a cursor {} bytes into a single wrapped line is below a {}-row \
             viewport; ensure_visible must scroll to it, which inside one line \
             means a non-zero top_view_line_offset (got {}, top_byte {})",
            2000,
            vp.visible_line_count(),
            vp.top_view_line_offset(),
            vp.top_byte(),
        );
    }

    #[test]
    fn test_ensure_visible_non_default_scroll_offset() {
        // 100 lines to guarantee the viewport can fill from any scroll target
        let mut content = String::new();
        for i in 1..=100 {
            content.push_str(&format!("line{i}\n"));
        }
        let mut buffer = Buffer::from_str_test(&content);
        let mut vp = Viewport::new(80, 24);
        vp.scroll_offset = 10;

        // Position cursor at line 35, well below the initial viewport
        let mut iter = buffer.line_iterator(0, 80);
        let mut target_byte = 0;
        for i in 0..35 {
            if let Some((line_start, _)) = iter.next_line() {
                if i == 34 {
                    target_byte = line_start;
                    break;
                }
            }
        }
        let cursor = Cursor::new(target_byte);

        vp.ensure_visible(&mut buffer, &cursor, &[]);

        let new_top_line = buffer.get_line_number(vp.top_byte());
        let cursor_line = buffer.get_line_number(target_byte);
        let lines_from_top = cursor_line.saturating_sub(new_top_line);

        let viewport_lines = vp.visible_line_count();
        // With scroll_offset=10, viewport=24 → effective = min(10, 12) = 10
        // Cursor below viewport → target = viewport - effective_offset - 1 = 13
        let expected_rows_from_top =
            viewport_lines.saturating_sub(vp.scroll_offset.min(viewport_lines / 2) + 1);
        assert!(
            lines_from_top >= expected_rows_from_top.saturating_sub(1),
            "With scroll_offset=10, cursor should be near bottom margin (~row {}), got {}",
            expected_rows_from_top,
            lines_from_top
        );
        // Default scroll_offset=3 would place cursor at row ~20, so
        // row 13 proves a non-default scroll_offset changes behavior.
        assert!(
            lines_from_top < viewport_lines.saturating_sub(3),
            "With scroll_offset=10, cursor at row {} should be earlier than the default-offset position (~row 21)",
            lines_from_top
        );
    }
}

/// The cursor's line, expanded to the rows the frame will actually draw.
///
/// The index is canonical (cursor-blind); the frame renders the cursor's line
/// cursor-aware. Activation scopes are line-local, so this one line is the
/// only place the two can disagree — and placement has to work in the drawn
/// rows or it parks the cursor outside the margin band and the next press
/// finds nothing to do (fresh#1574's stall). Resolved by the render path,
/// which has the managers and the cursors; `None` means no divergence.
#[derive(Debug, Clone, Copy)]
pub struct CursorLineExpansion {
    /// Byte where the divergent line starts.
    pub line_start: usize,
    /// The line's first row, canonical == drawn (rows above never diverge).
    pub first_row: u32,
    /// Rows the canonical index gives the line.
    pub canonical_rows: usize,
    /// Rows the cursor-aware wrap gives it.
    pub drawn_rows: usize,
    /// The row the cursor is drawn on, in effective rows.
    pub cursor_row_drawn: u32,
}
