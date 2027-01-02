use fresh_markers::marker::{MarkerId, MarkerList};
use ratatui::style::{Color, Style};
use std::collections::BTreeMap;

/// Minimum number of digits reserved in the line-number column.
///
/// The gutter grows with the buffer's line count, but never shrinks below this
/// minimum — otherwise a 1-line buffer would render with a single-character
/// number column that feels cramped next to the indicator and separator.
pub const MIN_LINE_NUMBER_DIGITS: usize = 2;

/// Width of the line-number column for numbers up to `digits` digits long.
///
/// One cell wider than the longest number, so the numbers are right-aligned
/// with a space to their left: the indicator column sits directly before
/// this one, and a fold arrow, diagnostic or git marker would otherwise touch
/// a number that fills the column (`▾34956 │`). Never narrower than
/// [`MIN_LINE_NUMBER_DIGITS`].
pub fn line_number_column_width(digits: usize) -> usize {
    (digits + 1).max(MIN_LINE_NUMBER_DIGITS)
}

/// Position of a margin in the editor
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MarginPosition {
    /// Left margin (before the text)
    Left,
    /// Right margin (after the text)
    Right,
}

/// A line indicator displayed in the gutter's indicator column
/// Can be used for git status, breakpoints, bookmarks, etc.
///
/// Indicators are anchored to byte positions via markers, so they automatically
/// shift when text is inserted or deleted before them.
#[derive(Debug, Clone, PartialEq)]
pub struct LineIndicator {
    /// The symbol to display (e.g., "│", "●", "★")
    pub symbol: String,
    /// The color of the indicator
    pub color: Color,
    /// Priority for display when multiple indicators exist (higher wins)
    pub priority: i32,
    /// Marker ID anchoring this indicator to a byte position
    /// The line number is derived from this position at render time
    pub marker_id: MarkerId,
}

impl LineIndicator {
    /// Create a new line indicator (marker_id will be set when added to MarginManager)
    pub fn new(symbol: impl Into<String>, color: Color, priority: i32) -> Self {
        Self {
            symbol: symbol.into(),
            color,
            priority,
            marker_id: MarkerId(0), // Placeholder, set by MarginManager
        }
    }
}

/// Content type for a margin at a specific line
#[derive(Debug, Clone, PartialEq)]
pub enum MarginContent {
    /// Simple text (e.g., line number)
    Text(String),
    /// Symbol with optional color (e.g., breakpoint, error indicator)
    Symbol { text: String, style: Style },
    /// Multiple items stacked (e.g., line number + breakpoint)
    Stacked(Vec<MarginContent>),
    /// Empty/cleared margin
    Empty,
}

impl MarginContent {
    /// Create a simple text margin content
    pub fn text(text: impl Into<String>) -> Self {
        Self::Text(text.into())
    }

    /// Create a symbol with styling
    pub fn symbol(text: impl Into<String>, style: Style) -> Self {
        Self::Symbol {
            text: text.into(),
            style,
        }
    }

    /// Create a colored symbol
    pub fn colored_symbol(text: impl Into<String>, color: Color) -> Self {
        Self::Symbol {
            text: text.into(),
            style: Style::default().fg(color),
        }
    }

    /// Check if this margin content is empty
    pub fn is_empty(&self) -> bool {
        matches!(self, Self::Empty)
    }

    /// Render this margin content to a string with width padding
    pub fn render(&self, width: usize) -> (String, Option<Style>) {
        match self {
            Self::Text(text) => {
                let padded = format!("{:>width$}", text, width = width);
                (padded, None)
            }
            Self::Symbol { text, style } => {
                let padded = format!("{:>width$}", text, width = width);
                (padded, Some(*style))
            }
            Self::Stacked(items) => {
                // For stacked items, render the last non-empty one
                for item in items.iter().rev() {
                    if !item.is_empty() {
                        return item.render(width);
                    }
                }
                (format!("{:>width$}", "", width = width), None)
            }
            Self::Empty => (format!("{:>width$}", "", width = width), None),
        }
    }
}

/// The left margin's separator: the line, with a space before it (for the
/// indicators) and one after it (for readability).
pub const GUTTER_SEPARATOR: &str = " │ ";

/// What separates the line numbers from the text when the theme draws no
/// line there (`chrome.gutter_separator: false`): one cell of the gutter's
/// own ground.
pub const GUTTER_PAD: &str = " ";

/// The separator's width in cells, drawn or not. One statement, read by the
/// margin and by [`crate::view::viewport::gutter_width`], so the wrap and
/// scroll math measure the gutter the renderer paints.
pub fn gutter_separator_cols(drawn: bool) -> usize {
    if drawn {
        GUTTER_SEPARATOR.chars().count()
    } else {
        GUTTER_PAD.chars().count()
    }
}

/// Configuration for a margin
#[derive(Debug, Clone, PartialEq)]
pub struct MarginConfig {
    /// Position of the margin (left or right)
    pub position: MarginPosition,

    /// Width of the margin in characters
    /// For left margin with line numbers, this is calculated dynamically
    pub width: usize,

    /// Whether this margin is enabled
    pub enabled: bool,

    /// Whether to show a separator (e.g., "│") after the margin
    pub show_separator: bool,

    /// Separator character(s)
    pub separator: String,

    /// Default style for the margin
    pub style: Style,

    /// Default separator style
    pub separator_style: Style,
}

impl MarginConfig {
    /// Create a default left margin config (for line numbers)
    pub fn left_default() -> Self {
        Self {
            position: MarginPosition::Left,
            width: MIN_LINE_NUMBER_DIGITS,
            enabled: true,
            show_separator: true,
            separator: GUTTER_SEPARATOR.to_string(),
            style: Style::default().fg(Color::DarkGray),
            separator_style: Style::default().fg(Color::DarkGray),
        }
    }

    /// Create a default right margin config
    pub fn right_default() -> Self {
        Self {
            position: MarginPosition::Right,
            width: 0,
            enabled: false,
            show_separator: false,
            separator: String::new(),
            style: Style::default(),
            separator_style: Style::default(),
        }
    }

    /// Calculate the total width including indicator column and separator
    /// Format: [indicator (1 char)][line_number (N chars)][separator (3 chars)]
    pub fn total_width(&self) -> usize {
        if self.enabled {
            // 1 char for indicator column + line number width + separator
            1 + self.width
                + if self.show_separator {
                    self.separator.chars().count()
                } else {
                    0
                }
        } else {
            0
        }
    }
}

/// A margin annotation for a specific line
#[derive(Debug, Clone)]
pub struct MarginAnnotation {
    /// The line number (0-indexed)
    pub line: usize,

    /// The margin position (left or right)
    pub position: MarginPosition,

    /// The content to display
    pub content: MarginContent,

    /// Optional ID for this annotation (for removal/updates)
    pub id: Option<String>,
}

impl MarginAnnotation {
    /// Create a new margin annotation
    pub fn new(line: usize, position: MarginPosition, content: MarginContent) -> Self {
        Self {
            line,
            position,
            content,
            id: None,
        }
    }

    /// Create an annotation with an ID
    pub fn with_id(
        line: usize,
        position: MarginPosition,
        content: MarginContent,
        id: String,
    ) -> Self {
        Self {
            line,
            position,
            content,
            id: Some(id),
        }
    }

    /// Helper: Create a line number annotation for the left margin
    pub fn line_number(line: usize) -> Self {
        Self::new(
            line,
            MarginPosition::Left,
            MarginContent::text(format!("{}", line + 1)), // 1-indexed display
        )
    }

    /// Helper: Create an error indicator
    pub fn error(line: usize) -> Self {
        Self::new(
            line,
            MarginPosition::Left,
            MarginContent::colored_symbol("✗", Color::Red),
        )
    }

    /// Helper: Create a warning indicator
    pub fn warning(line: usize) -> Self {
        Self::new(
            line,
            MarginPosition::Left,
            MarginContent::colored_symbol("⚠", Color::Yellow),
        )
    }

    /// Helper: Create an info indicator
    pub fn info(line: usize) -> Self {
        Self::new(
            line,
            MarginPosition::Left,
            MarginContent::colored_symbol("ℹ", Color::Blue),
        )
    }
}

/// Manages margins and annotations for a buffer
/// This is similar to OverlayManager - a general-purpose primitive for margin decorations
///
/// Line indicators use byte-position markers that automatically adjust when the buffer
/// is edited. This ensures indicators stay anchored to the content they represent.
#[derive(Debug)]
pub struct MarginManager {
    /// Configuration for left margin
    pub left_config: MarginConfig,

    /// Configuration for right margin
    pub right_config: MarginConfig,

    /// Annotations per line (left margin)
    /// Uses BTreeMap for efficient range queries
    left_annotations: BTreeMap<usize, Vec<MarginAnnotation>>,

    /// Annotations per line (right margin)
    right_annotations: BTreeMap<usize, Vec<MarginAnnotation>>,

    /// Marker list for tracking indicator positions through edits
    /// Shared with the buffer's edit tracking
    indicator_markers: MarkerList,

    /// Line indicators stored by marker ID
    /// Maps marker_id -> (namespace -> indicator)
    /// The line number is computed at render time from the marker's byte position
    line_indicators: BTreeMap<u64, BTreeMap<String, LineIndicator>>,

    /// Columns the last reconciled pane drew beyond [`Self::left_config`].
    ///
    /// Page view puts a blank column between the bare indicator slot and the
    /// text, and that column cannot live in `left_config`: the config is
    /// shared between the panes on a buffer, and a pane that inherited the
    /// gap would measure its text by another pane's gutter (see
    /// `GutterLayout::shared`). So the pane's own answer is remembered here
    /// instead, beside the config it belongs to, and
    /// [`Self::left_total_width`] adds the two back together.
    left_drawn_gap: usize,
}

impl MarginManager {
    /// Create a new margin manager with default settings
    pub fn new() -> Self {
        Self {
            left_config: MarginConfig::left_default(),
            right_config: MarginConfig::right_default(),
            left_annotations: BTreeMap::new(),
            right_annotations: BTreeMap::new(),
            indicator_markers: MarkerList::new(),
            line_indicators: BTreeMap::new(),
            left_drawn_gap: 0,
        }
    }

    // =========================================================================
    // Edit Propagation - called when buffer content changes
    // =========================================================================

    /// Adjust all indicator markers after an insertion
    /// Call this when text is inserted into the buffer
    pub fn adjust_for_insert(&mut self, position: usize, length: usize) {
        self.indicator_markers.adjust_for_insert(position, length);
    }

    /// Adjust all indicator markers after a deletion
    /// Call this when text is deleted from the buffer
    pub fn adjust_for_delete(&mut self, position: usize, length: usize) {
        self.indicator_markers.adjust_for_delete(position, length);
    }

    /// Adjust all indicator markers for a whole bulk edit at once.
    /// See [`MarkerList::adjust_for_bulk_edits`].
    pub fn adjust_for_bulk_edits(&mut self, edits: &[(usize, usize, usize)]) {
        self.indicator_markers.adjust_for_bulk_edits(edits);
    }

    /// Set a line indicator at a byte position for a specific namespace
    ///
    /// The indicator is anchored to the byte position and will automatically
    /// shift when text is inserted or deleted before it.
    ///
    /// Returns the marker ID that can be used to remove or update the indicator.
    pub fn set_line_indicator(
        &mut self,
        byte_offset: usize,
        namespace: String,
        mut indicator: LineIndicator,
    ) -> MarkerId {
        // Create a marker at this byte position (left affinity - stays before inserted text)
        let marker_id = self.indicator_markers.create(byte_offset);
        indicator.marker_id = marker_id;

        self.line_indicators
            .entry(marker_id.0)
            .or_default()
            .insert(namespace, indicator);

        marker_id
    }

    /// Clear all line indicators for a specific namespace
    pub fn clear_line_indicators_for_namespace(&mut self, namespace: &str) {
        // Collect marker IDs to delete (can't modify while iterating)
        let mut markers_to_delete = Vec::new();

        for (&marker_id, indicators) in self.line_indicators.iter_mut() {
            indicators.remove(namespace);
            if indicators.is_empty() {
                markers_to_delete.push(marker_id);
            }
        }

        // Delete empty marker entries and their markers
        for marker_id in markers_to_delete {
            self.line_indicators.remove(&marker_id);
            self.indicator_markers.delete(MarkerId(marker_id));
        }
    }

    /// Get indicators within a viewport byte range
    ///
    /// Only queries markers within `viewport_start..viewport_end`, avoiding
    /// iteration over the entire indicator set.
    ///
    /// Returns a map of line_number -> highest priority indicator for that line.
    /// The `get_line_fn` converts byte offsets to line numbers.
    pub fn get_indicators_for_viewport(
        &self,
        viewport_start: usize,
        viewport_end: usize,
        get_line_fn: impl Fn(usize) -> usize,
    ) -> BTreeMap<usize, LineIndicator> {
        let mut by_line: BTreeMap<usize, LineIndicator> = BTreeMap::new();

        // Query only markers within the viewport byte range
        for (marker_id, byte_pos, _end) in self
            .indicator_markers
            .query_range(viewport_start, viewport_end)
        {
            // Look up the indicators for this marker
            if let Some(indicators) = self.line_indicators.get(&marker_id.0) {
                let line = get_line_fn(byte_pos);

                // Get highest priority indicator for this marker
                if let Some(indicator) = indicators.values().max_by_key(|ind| ind.priority) {
                    // Check if this is higher priority than existing indicator on this line
                    if let Some(existing) = by_line.get(&line) {
                        if indicator.priority > existing.priority {
                            by_line.insert(line, indicator.clone());
                        }
                    } else {
                        by_line.insert(line, indicator.clone());
                    }
                }
            }
        }

        by_line
    }

    /// Get the byte position of a line indicator's marker.
    ///
    /// Returns the current byte offset for the given marker ID, or None if the
    /// marker doesn't exist. Useful for testing that marker positions survive
    /// undo/redo correctly.
    pub fn get_indicator_position(&self, marker_id: MarkerId) -> Option<usize> {
        self.indicator_markers.get_position(marker_id)
    }

    /// Namespaces under which `marker_id` has a stored indicator.
    /// Exposed for the semantic-test marker lookup which queries by
    /// namespace string rather than `MarkerId`.
    pub fn namespaces_for_marker(&self, marker_id: MarkerId) -> Vec<String> {
        self.line_indicators
            .get(&marker_id.0)
            .map(|indicators| indicators.keys().cloned().collect())
            .unwrap_or_default()
    }

    /// Query indicator markers in a byte range.
    /// Returns (MarkerId, start, end) tuples for markers in the range.
    pub fn query_indicator_range(&self, start: usize, end: usize) -> Vec<(MarkerId, usize, usize)> {
        self.indicator_markers.query_range(start, end)
    }

    /// Move a line indicator's marker to a new byte position.
    ///
    /// This is a no-op if the marker doesn't exist in the indicator markers.
    /// Used to restore displaced markers after undo.
    pub fn set_indicator_position(&mut self, marker_id: MarkerId, new_position: usize) {
        // Only move if this marker is actually tracked by margins
        if self.line_indicators.contains_key(&marker_id.0) {
            self.indicator_markers.set_position(marker_id, new_position);
        }
    }

    /// Add an annotation to a margin
    pub fn add_annotation(&mut self, annotation: MarginAnnotation) {
        let annotations = match annotation.position {
            MarginPosition::Left => &mut self.left_annotations,
            MarginPosition::Right => &mut self.right_annotations,
        };

        annotations
            .entry(annotation.line)
            .or_insert_with(Vec::new)
            .push(annotation);
    }

    /// Remove all annotations with a specific ID
    pub fn remove_by_id(&mut self, id: &str) {
        // Remove from left annotations
        for annotations in self.left_annotations.values_mut() {
            annotations.retain(|a| a.id.as_deref() != Some(id));
        }

        // Remove from right annotations
        for annotations in self.right_annotations.values_mut() {
            annotations.retain(|a| a.id.as_deref() != Some(id));
        }

        // Clean up empty entries
        self.left_annotations.retain(|_, v| !v.is_empty());
        self.right_annotations.retain(|_, v| !v.is_empty());
    }

    /// Remove all annotations at a specific line
    pub fn remove_at_line(&mut self, line: usize, position: MarginPosition) {
        match position {
            MarginPosition::Left => {
                self.left_annotations.remove(&line);
            }
            MarginPosition::Right => {
                self.right_annotations.remove(&line);
            }
        }
    }

    /// Clear all annotations in a position
    pub fn clear_position(&mut self, position: MarginPosition) {
        match position {
            MarginPosition::Left => self.left_annotations.clear(),
            MarginPosition::Right => self.right_annotations.clear(),
        }
    }

    /// Clear all annotations
    pub fn clear_all(&mut self) {
        self.left_annotations.clear();
        self.right_annotations.clear();
    }

    /// Get the content to render for a specific line in a margin.
    /// If `show_line_numbers` is true and position is Left, includes line number.
    pub fn render_line(
        &self,
        line: usize,
        position: MarginPosition,
        _buffer_total_lines: usize,
        show_line_numbers: bool,
    ) -> MarginContent {
        let annotations = match position {
            MarginPosition::Left => &self.left_annotations,
            MarginPosition::Right => &self.right_annotations,
        };

        // Get user annotations
        let user_annotations = annotations.get(&line).cloned().unwrap_or_default();

        // For left margin, combine with line numbers if enabled
        if position == MarginPosition::Left && show_line_numbers {
            let line_num = MarginContent::text(format!("{}", line + 1));

            if user_annotations.is_empty() {
                return line_num;
            }

            // Stack line number with user annotations
            let mut stack = vec![line_num];
            stack.extend(user_annotations.into_iter().map(|a| a.content));
            MarginContent::Stacked(stack)
        } else if let Some(annotation) = user_annotations.first() {
            annotation.content.clone()
        } else {
            MarginContent::Empty
        }
    }

    /// Update the left margin width based on buffer size.
    /// Only adjusts width when `show_line_numbers` is true.
    pub fn update_width_for_buffer(&mut self, buffer_total_lines: usize, show_line_numbers: bool) {
        update_left_width_for_buffer(&mut self.left_config, buffer_total_lines, show_line_numbers);
        self.left_drawn_gap = 0;
    }

    /// What [`Self::configure_for_line_numbers`] followed by
    /// [`Self::update_width_for_buffer`] would leave `left_config` as —
    /// computed without writing it.
    ///
    /// The margin state is per *buffer* while line-number visibility is per
    /// *split*, so two panes showing one buffer can want two gutters in the
    /// same frame. The render path resolves each pane's gutter from this and
    /// reads only the value; the pre-frame reconcile writes it back so the
    /// readers between frames (mouse mapping, `left_total_width`) see the
    /// last pane's, as they always did.
    pub fn resolved_left_config(
        &self,
        show_line_numbers: bool,
        buffer_total_lines: usize,
    ) -> MarginConfig {
        let mut cfg = self.left_config.clone();
        configure_left_for_line_numbers(&mut cfg, show_line_numbers);
        update_left_width_for_buffer(&mut cfg, buffer_total_lines, show_line_numbers);
        cfg
    }

    /// Whether the left margin draws its separator line, as the theme's
    /// `chrome.gutter_separator` says. Settled before each frame with the
    /// rest of the pane's gutter, so the width every reader measures — the
    /// render, the cursor, mouse mapping — is the one painted.
    pub fn set_gutter_separator(&mut self, drawn: bool) {
        let separator = if drawn { GUTTER_SEPARATOR } else { GUTTER_PAD };
        if self.left_config.separator != separator {
            self.left_config.separator = separator.to_string();
        }
        self.left_drawn_gap = 0;
    }

    /// Whether the left margin draws its separator line (the last
    /// [`Self::set_gutter_separator`]).
    pub fn gutter_separator_drawn(&self) -> bool {
        self.left_config.separator == GUTTER_SEPARATOR
    }

    /// The width of the left margin as the last reconciled pane drew it:
    /// indicator slot, line numbers, separator, and the page-view gap that
    /// [`Self::left_drawn_gap`] holds apart from the shared config.
    ///
    /// What the readers between frames measure the text's left edge by —
    /// mouse mapping, the first-frame click fallback — so it has to be the
    /// drawn width, not the shared one.
    ///
    /// It is the *last reconciled* pane's, and only until an applier moves
    /// `left_config` on: `configure_for_line_numbers` and
    /// `update_width_for_buffer` reshape the config for a new setting and
    /// clear the gap with it, so between such a call and the next frame this
    /// answers for a gutter nobody has drawn yet. Its readers are fallbacks
    /// that re-resolve on that frame; a caller that can name a pane should
    /// ask `Editor::pane_gutter_width` instead.
    pub fn left_total_width(&self) -> usize {
        let shared = self.left_config.total_width();
        if shared == 0 {
            // A disabled margin draws nothing, gap included.
            0
        } else {
            shared + self.left_drawn_gap
        }
    }

    /// Remember the gap the pane being reconciled draws past its shared
    /// config. Written once per pane by the pre-frame reconcile, beside
    /// `left_config` itself; the appliers that touch the config between
    /// frames clear it, since the width they leave is no longer the one a
    /// pane drew.
    pub fn set_left_drawn_gap(&mut self, gap: usize) {
        self.left_drawn_gap = gap;
    }

    /// Configure left margin layout for line number visibility.
    ///
    /// This adjusts `left_config.enabled` and `left_config.width` so that
    /// `left_total_width()` returns the correct gutter size for the given
    /// `show_line_numbers` setting. Called with the per-split line number
    /// state — by the pre-frame reconcile on the render path, and by the
    /// appliers that flip the setting between frames.
    pub fn configure_for_line_numbers(&mut self, show_line_numbers: bool) {
        configure_left_for_line_numbers(&mut self.left_config, show_line_numbers);
        self.left_drawn_gap = 0;
    }
}

/// Body of [`MarginManager::configure_for_line_numbers`], on a config value.
fn configure_left_for_line_numbers(cfg: &mut MarginConfig, show_line_numbers: bool) {
    if !show_line_numbers {
        // Hide the line-number digits and the separator, but keep the gutter
        // enabled with a zero-width number column so the 1-char indicator
        // slot survives. This lets diagnostic / git / fold indicators still
        // render in compose mode (issue #2146) without showing line numbers
        // or the `│` separator. The render layer draws this slot in the
        // compose desk margin so it doesn't shrink the text width.
        cfg.width = 0;
        cfg.enabled = true;
        cfg.show_separator = false;
    } else {
        cfg.enabled = true;
        cfg.show_separator = true;
        if cfg.width == 0 {
            cfg.width = MIN_LINE_NUMBER_DIGITS;
        }
    }
}

/// Body of [`MarginManager::update_width_for_buffer`], on a config value.
fn update_left_width_for_buffer(
    cfg: &mut MarginConfig,
    buffer_total_lines: usize,
    show_line_numbers: bool,
) {
    if show_line_numbers {
        let digits = if buffer_total_lines == 0 {
            1
        } else {
            ((buffer_total_lines as f64).log10().floor() as usize) + 1
        };
        cfg.width = line_number_column_width(digits);
    }
}

impl Default for MarginManager {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_margin_content_text() {
        let content = MarginContent::text("123");
        let (rendered, style) = content.render(5);
        assert_eq!(rendered, "  123");
        assert!(style.is_none());
    }

    #[test]
    fn test_margin_content_symbol() {
        let content = MarginContent::colored_symbol("●", Color::Red);
        let (rendered, style) = content.render(3);
        assert_eq!(rendered, "  ●");
        assert!(style.is_some());
    }

    #[test]
    fn test_margin_config_total_width() {
        let mut config = MarginConfig::left_default();
        config.width = 4;
        config.separator = " │ ".to_string();
        assert_eq!(config.total_width(), 8); // 1 (indicator) + 4 (line num) + 3 (separator)

        config.show_separator = false;
        assert_eq!(config.total_width(), 5); // 1 (indicator) + 4 (line num)

        config.enabled = false;
        assert_eq!(config.total_width(), 0);
    }

    #[test]
    fn test_margin_annotation_helpers() {
        let line_num = MarginAnnotation::line_number(5);
        assert_eq!(line_num.line, 5);
        assert_eq!(line_num.position, MarginPosition::Left);

        let error = MarginAnnotation::error(10);
        assert_eq!(error.line, 10);
        assert_eq!(error.position, MarginPosition::Left);
    }

    /// What the gutter paints for `line` on `position` with line numbers
    /// off — the render path's own read, trimmed of its padding.
    fn rendered(manager: &MarginManager, line: usize, position: MarginPosition) -> String {
        let (text, _) = manager.render_line(line, position, 100, false).render(8);
        text.trim().to_string()
    }

    #[test]
    fn test_margin_manager_add_remove() {
        let mut manager = MarginManager::new();

        // Add annotation
        manager.add_annotation(MarginAnnotation::line_number(5));
        assert_eq!(rendered(&manager, 5, MarginPosition::Left), "6");

        // Add annotation with ID
        let annotation = MarginAnnotation::with_id(
            10,
            MarginPosition::Left,
            MarginContent::text("test"),
            "test-id".to_string(),
        );
        manager.add_annotation(annotation);
        assert_eq!(rendered(&manager, 10, MarginPosition::Left), "test");

        // Remove by ID: only the annotation carrying it goes
        manager.remove_by_id("test-id");
        assert_eq!(rendered(&manager, 10, MarginPosition::Left), "");
        assert_eq!(rendered(&manager, 5, MarginPosition::Left), "6");

        // Clear all
        manager.clear_all();
        assert_eq!(rendered(&manager, 5, MarginPosition::Left), "");
    }

    #[test]
    fn test_margin_manager_render_line() {
        let mut manager = MarginManager::new();

        // Without annotations, should render line number when show_line_numbers=true
        let content = manager.render_line(5, MarginPosition::Left, 100, true);
        let (rendered, _) = content.render(4);
        assert!(rendered.contains("6")); // Line 5 is displayed as "6" (1-indexed)

        // Add an error annotation
        manager.add_annotation(MarginAnnotation::error(5));

        // Should now render stacked content (line number + breakpoint)
        let content = manager.render_line(5, MarginPosition::Left, 100, true);
        assert!(matches!(content, MarginContent::Stacked(_)));
    }

    #[test]
    fn test_margin_manager_update_width() {
        let mut manager = MarginManager::new();

        // Single-line buffer — clamped to the minimum
        manager.update_width_for_buffer(1, true);
        assert_eq!(manager.left_config.width, MIN_LINE_NUMBER_DIGITS);

        // Single-digit buffer — one digit plus the space before it
        manager.update_width_for_buffer(9, true);
        assert_eq!(manager.left_config.width, 2);

        // Two-digit buffer — every number keeps a space before it, so the
        // indicator column never touches it
        manager.update_width_for_buffer(99, true);
        assert_eq!(manager.left_config.width, 3);

        // Three-digit buffer — tracks the actual digit count rather than
        // padding to a fixed minimum of 4 (see issue #1204).
        manager.update_width_for_buffer(500, true);
        assert_eq!(manager.left_config.width, 4);

        // Medium buffer (4 digits)
        manager.update_width_for_buffer(1000, true);
        assert_eq!(manager.left_config.width, 5);

        // Large buffer (5 digits)
        manager.update_width_for_buffer(10000, true);
        assert_eq!(manager.left_config.width, 6);

        // Very large buffer (7 digits)
        manager.update_width_for_buffer(1000000, true);
        assert_eq!(manager.left_config.width, 8);
    }

    #[test]
    fn test_margin_manager_total_width_adapts_to_buffer() {
        // Regression test for issue #1204: the rendered gutter width should
        // scale with the actual line count instead of being pinned to a fixed
        // minimum of 4 digits.
        let mut manager = MarginManager::new();

        // Single-digit line count — gutter = 1 (indicator) + 2 + 3 (" │ ")
        manager.update_width_for_buffer(9, true);
        assert_eq!(manager.left_total_width(), 6);

        // 2-digit line count — gutter = 1 + (2 digits + 1 space) + 3
        manager.update_width_for_buffer(10, true);
        assert_eq!(manager.left_total_width(), 7);

        // 3-digit line count — gutter grows to 8
        manager.update_width_for_buffer(250, true);
        assert_eq!(manager.left_total_width(), 8);

        // 4-digit line count — gutter grows to 9
        manager.update_width_for_buffer(5000, true);
        assert_eq!(manager.left_total_width(), 9);
    }

    #[test]
    fn test_margin_manager_without_line_numbers() {
        let mut manager = MarginManager::new();
        manager.configure_for_line_numbers(false);
        // The digits and separator go; the one-cell indicator slot stays.
        assert_eq!(manager.left_total_width(), 1);

        let content = manager.render_line(5, MarginPosition::Left, 100, false);
        assert!(content.is_empty());
    }

    #[test]
    fn test_margin_position_left_right() {
        let mut manager = MarginManager::new();

        manager.add_annotation(MarginAnnotation::new(
            1,
            MarginPosition::Left,
            MarginContent::text("left"),
        ));

        manager.add_annotation(MarginAnnotation::new(
            1,
            MarginPosition::Right,
            MarginContent::text("right"),
        ));

        assert_eq!(rendered(&manager, 1, MarginPosition::Left), "left");
        assert_eq!(rendered(&manager, 1, MarginPosition::Right), "right");

        manager.clear_position(MarginPosition::Left);
        assert_eq!(rendered(&manager, 1, MarginPosition::Left), "");
        assert_eq!(rendered(&manager, 1, MarginPosition::Right), "right");
    }

    // Helper: simulates a buffer where each line is 10 bytes (9 chars + newline)
    // Line 0 = bytes 0-9, Line 1 = bytes 10-19, etc.
    fn byte_to_line(byte_offset: usize) -> usize {
        byte_offset / 10
    }

    // Helper: get byte offset for start of a line
    fn line_to_byte(line: usize) -> usize {
        line * 10
    }

    // Helper: the indicator the gutter shows on `line`, read the way the
    // render path reads it — the viewport query, here over the whole buffer.
    fn indicator_on(manager: &MarginManager, line: usize) -> Option<LineIndicator> {
        manager
            .get_indicators_for_viewport(0, usize::MAX, byte_to_line)
            .remove(&line)
    }

    #[test]
    fn test_line_indicator_basic() {
        let mut manager = MarginManager::new();

        // Add a line indicator at byte offset 50 (line 5 in our simulated buffer)
        let indicator = LineIndicator::new("│", Color::Green, 10);
        manager.set_line_indicator(line_to_byte(5), "git-gutter".to_string(), indicator);

        // Check it can be retrieved on line 5
        let retrieved = indicator_on(&manager, 5);
        assert!(retrieved.is_some());
        let retrieved = retrieved.unwrap();
        assert_eq!(retrieved.symbol, "│");
        assert_eq!(retrieved.color, Color::Green);
        assert_eq!(retrieved.priority, 10);

        // Non-existent line should return None
        assert!(indicator_on(&manager, 10).is_none());
    }

    #[test]
    fn test_line_indicator_multiple_namespaces() {
        let mut manager = MarginManager::new();

        // Add indicators from different namespaces at the same byte position (line 5)
        let git_indicator = LineIndicator::new("│", Color::Green, 10);
        let breakpoint_indicator = LineIndicator::new("●", Color::Red, 20);

        manager.set_line_indicator(line_to_byte(5), "git-gutter".to_string(), git_indicator);
        manager.set_line_indicator(
            line_to_byte(5),
            "breakpoints".to_string(),
            breakpoint_indicator,
        );

        // Should return the highest priority indicator
        let retrieved = indicator_on(&manager, 5);
        assert!(retrieved.is_some());
        let retrieved = retrieved.unwrap();
        assert_eq!(retrieved.symbol, "●"); // Breakpoint has higher priority
        assert_eq!(retrieved.priority, 20);
    }

    #[test]
    fn test_line_indicator_clear_namespace() {
        let mut manager = MarginManager::new();

        // Add indicators on multiple lines
        manager.set_line_indicator(
            line_to_byte(1),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Green, 10),
        );
        manager.set_line_indicator(
            line_to_byte(2),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Yellow, 10),
        );
        manager.set_line_indicator(
            line_to_byte(3),
            "breakpoints".to_string(),
            LineIndicator::new("●", Color::Red, 20),
        );

        // Clear git-gutter namespace
        manager.clear_line_indicators_for_namespace("git-gutter");

        // Git gutter indicators should be gone
        assert!(indicator_on(&manager, 1).is_none());
        assert!(indicator_on(&manager, 2).is_none());

        // Breakpoint should still be there
        let breakpoint = indicator_on(&manager, 3);
        assert!(breakpoint.is_some());
        assert_eq!(breakpoint.unwrap().symbol, "●");
    }

    #[test]
    fn test_line_indicator_shifts_on_insert() {
        let mut manager = MarginManager::new();

        // Add indicator on line 5 (byte 50)
        manager.set_line_indicator(
            line_to_byte(5),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Green, 10),
        );

        // Verify it's on line 5
        assert!(indicator_on(&manager, 5).is_some());
        assert!(indicator_on(&manager, 6).is_none());

        // Insert 10 bytes (one line) at the beginning
        manager.adjust_for_insert(0, 10);

        // Now indicator should be on line 6 (shifted down by 1)
        assert!(indicator_on(&manager, 5).is_none());
        assert!(indicator_on(&manager, 6).is_some());
    }

    #[test]
    fn test_line_indicator_shifts_on_delete() {
        let mut manager = MarginManager::new();

        // Add indicator on line 5 (byte 50)
        manager.set_line_indicator(
            line_to_byte(5),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Green, 10),
        );

        // Verify it's on line 5
        assert!(indicator_on(&manager, 5).is_some());

        // Delete first 20 bytes (2 lines)
        manager.adjust_for_delete(0, 20);

        // Now indicator should be on line 3 (shifted up by 2)
        assert!(indicator_on(&manager, 5).is_none());
        assert!(indicator_on(&manager, 3).is_some());
    }

    #[test]
    fn test_multiple_indicators_shift_together() {
        let mut manager = MarginManager::new();

        // Add indicators on lines 3, 5, and 7
        manager.set_line_indicator(
            line_to_byte(3),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Green, 10),
        );
        manager.set_line_indicator(
            line_to_byte(5),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Yellow, 10),
        );
        manager.set_line_indicator(
            line_to_byte(7),
            "git-gutter".to_string(),
            LineIndicator::new("│", Color::Red, 10),
        );

        // Insert 2 lines (20 bytes) at byte 25 (middle of line 2)
        // This should shift lines 3, 5, 7 -> lines 5, 7, 9
        manager.adjust_for_insert(25, 20);

        // Old positions should be empty
        assert!(indicator_on(&manager, 3).is_none());

        // New positions should have indicators
        assert!(indicator_on(&manager, 5).is_some());
        assert!(indicator_on(&manager, 7).is_some());
        assert!(indicator_on(&manager, 9).is_some());
    }
}
