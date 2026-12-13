//! Integrated title bar: the editor's first row doubles as the window caption.
//!
//! On Windows the standard caption (title text + minimize / maximize / close)
//! costs a full row of vertical space above a menu row or tab row that
//! already says what window this is. VS Code, Windows Terminal, Edge and
//! Windows 11's own File Explorer all merge the two: the app draws into the
//! caption area and tells the window manager which parts of it are "caption"
//! (drag to move, double-click to maximize, right-click for the system menu)
//! and which are the caption buttons.
//!
//! The contract with the application is a pair of insets on the first row
//! ([`TitleBarInsets`]): before each frame the runner asks for a few columns
//! at the left (the logo) and the right (the three caption buttons)
//! ([`requested_insets`]); after rendering, the application says which of
//! them it actually kept free
//! ([`crate::GuiApplication::title_bar_kept`]). Whatever is on that
//! row — the menu bar, or with the menu bar hidden the tab strips of the top
//! panes — the application lays it out between the insets. If it could not
//! keep the right inset free the window goes back to the standard system
//! frame, so there is always a caption to drag.
//!
//! This module has two halves:
//!
//! * A **platform-neutral** half — [`requested_insets`], [`caption_layout`]
//!   and [`paint_caption`] — that decides, from the frame the application
//!   just rendered, where the caption buttons and logo go and which runs of
//!   the row are empty enough to drag the window by, and paints the buttons
//!   into the cell grid. It is pure and unit-tested on every platform.
//! * A **Windows** half (`windows::titlebar`, Windows builds only)
//!   that subclasses the winit window procedure to remove
//!   the system caption (`WM_NCCALCSIZE`) and answer `WM_NCHITTEST` from the
//!   geometry the neutral half computed. Returning `HTMAXBUTTON` over the
//!   maximize button is what makes the Windows 11 Snap Layouts flyout appear.
//!   winit 0.30 has no hit-test hook, hence the subclass.
//!
//! The logo itself is an image, not cells: see [`crate::logo`].
//!
//! Set `FRESH_GUI_SYSTEM_TITLE_BAR=1` to keep the system title bar.

use crate::logo::LogoPlacement;
#[cfg(target_os = "windows")]
use crate::windows::titlebar as win;
use ratatui::buffer::Buffer;
use ratatui::style::Color;
use winit::window::Window;

/// The width Windows 11 gives each caption button, in logical pixels
/// (Windows 11 title bar design guidance: 46 × 32 epx buttons).
pub const CAPTION_BUTTON_WIDTH_LOGICAL: f64 = 46.0;

/// Columns the first row must keep for itself, or the integration stays off
/// (the window is too narrow to hold the logo, three buttons and content).
const MIN_FREE_COLS: u16 = 10;

/// A run of blank cells between two pieces of content must be at least this
/// long to become draggable caption; shorter gaps are the padding between
/// menu labels or tabs and stay clickable.
const MIN_DRAG_RUN: u16 = 4;

/// The logo's side as a fraction of the row height.
const LOGO_SCALE: f64 = 0.8;

/// Close-button hover background: the red Windows itself uses (#C42B1C).
const CLOSE_HOVER_BG: Color = Color::Rgb(0xC4, 0x2B, 0x1C);
/// Close-button pressed background: the same red, lifted slightly.
const CLOSE_PRESSED_BG: Color = Color::Rgb(0xC8, 0x40, 0x31);

/// Environment variable that opts out of the integrated title bar.
pub const SYSTEM_TITLE_BAR_ENV: &str = "FRESH_GUI_SYSTEM_TITLE_BAR";

/// Columns at either end of the first row that the window chrome draws into.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct TitleBarInsets {
    /// Columns at the row's left end (the logo).
    pub left: u16,
    /// Columns at the row's right end (the caption buttons).
    pub right: u16,
}

/// The application's answer to [`requested_insets`] for the frame it just
/// rendered.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TitleBarKept {
    /// Which of the requested columns were kept free of content (a column
    /// of plain background is free; a label or a border is not).
    pub insets: TitleBarInsets,
    /// Column spans `[start, end)` of row 0 that stay ordinary client area
    /// even where they are blank: interactive content whose empty space
    /// still takes clicks (a docked panel, a header that toggles on a
    /// click). Every other run of blank cells drags the window.
    pub no_drag: Vec<(u16, u16)>,
}

/// One of the three caption buttons, in left-to-right order.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CaptionButton {
    Minimize,
    Maximize,
    Close,
}

impl CaptionButton {
    /// Left-to-right, as drawn.
    pub const ALL: [CaptionButton; 3] = [Self::Minimize, Self::Maximize, Self::Close];

    /// The glyph drawn for this button. Restricted to glyphs the embedded
    /// JetBrains Mono actually has (the renderer has no font fallback), so
    /// "restore" is a small square rather than the overlapping-squares icon
    /// Segoe Fluent Icons would give.
    fn glyph(self, maximized: bool) -> &'static str {
        match (self, maximized) {
            (Self::Minimize, _) => "─",
            (Self::Maximize, false) => "□",
            (Self::Maximize, true) => "▫",
            (Self::Close, _) => "✕",
        }
    }

    #[cfg_attr(not(target_os = "windows"), allow(dead_code))]
    pub(crate) fn to_u8(self) -> u8 {
        match self {
            Self::Minimize => 1,
            Self::Maximize => 2,
            Self::Close => 3,
        }
    }

    #[cfg_attr(not(target_os = "windows"), allow(dead_code))]
    pub(crate) fn from_u8(v: u8) -> Option<Self> {
        match v {
            1 => Some(Self::Minimize),
            2 => Some(Self::Maximize),
            3 => Some(Self::Close),
            _ => None,
        }
    }
}

/// Width of one caption button in columns: 46 logical pixels, at least
/// three columns so the glyph has room either side.
pub fn button_cols(cell_w: f64, scale: f64) -> u16 {
    if cell_w <= 0.0 {
        return 3;
    }
    ((CAPTION_BUTTON_WIDTH_LOGICAL * scale / cell_w).round() as u16).clamp(3, 8)
}

/// Columns the logo needs: a square as tall as the row, plus a column of
/// air after it.
pub fn logo_cols(cell_size: (f64, f64)) -> u16 {
    let (cw, ch) = cell_size;
    if cw <= 0.0 || ch <= 0.0 {
        return 0;
    }
    (ch / cw).ceil() as u16 + 1
}

/// The insets to ask the application for, for a row `cols` wide. `None`
/// when the window is too narrow for the integration.
pub fn requested_insets(cols: u16, cell_size: (f64, f64), scale: f64) -> Option<TitleBarInsets> {
    let right = button_cols(cell_size.0, scale) * 3;
    let left = logo_cols(cell_size);
    (cols >= left + right + MIN_FREE_COLS).then_some(TitleBarInsets { left, right })
}

/// Where the caption pieces sit on the first row, in cell columns.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CaptionLayout {
    /// Columns at the left end the logo occupies (0: no logo).
    pub logo_cols: u16,
    /// First column of the minimize button; the buttons run to the row's end.
    pub buttons_start: u16,
    /// Width of each button in columns.
    pub button_cols: u16,
    /// Draggable runs of the row, `[start, end)` in columns, left to right.
    /// Everything else left of the buttons stays ordinary client area (menu
    /// labels, tabs, their buttons).
    pub drag: Vec<(u16, u16)>,
}

impl CaptionLayout {
    /// Where the logo image goes, in physical pixels, for cells of
    /// `cell_size`. Centered in its columns and in the row.
    pub fn logo_placement(&self, cell_size: (f64, f64)) -> Option<LogoPlacement> {
        if self.logo_cols == 0 {
            return None;
        }
        let (cw, ch) = cell_size;
        // One of the columns is air; the image fits in the others.
        let size = (ch * LOGO_SCALE)
            .min((self.logo_cols - 1) as f64 * cw)
            .round()
            .max(1.0);
        Some(LogoPlacement {
            x: ((self.logo_cols as f64 * cw - size) / 2.0).round().max(0.0) as u32,
            y: ((ch - size) / 2.0).round().max(0.0) as u32,
            size: size as u32,
        })
    }
}

/// Work out the caption layout for a rendered frame.
///
/// `requested` is what was asked of the application, `kept` its answer. The
/// caption needs the full right inset; the logo is drawn only if the left
/// inset was kept too. Returns `None` when the integration has to stay off
/// for this frame. The scan treats `kept.no_drag` spans as content.
pub fn caption_layout(
    buf: &Buffer,
    requested: TitleBarInsets,
    kept: &TitleBarKept,
) -> Option<CaptionLayout> {
    let (no_drag, kept) = (&kept.no_drag, kept.insets);
    let area = buf.area;
    if area.height == 0 || requested.right == 0 || kept.right < requested.right {
        return None;
    }
    if area.width < requested.left + requested.right + MIN_FREE_COLS {
        return None;
    }
    let button_cols = requested.right / 3;
    let buttons_start = area.width - button_cols * 3;
    let logo_cols = if requested.left > 0 && kept.left >= requested.left {
        requested.left
    } else {
        0
    };
    let blank = |x: u16| {
        !no_drag.iter().any(|&(a, b)| x >= a && x < b)
            && buf[(area.x + x, area.y)].symbol().trim().is_empty()
    };
    let mut drag: Vec<(u16, u16)> = Vec::new();
    let mut x = logo_cols;
    while x < buttons_start {
        if !blank(x) {
            x += 1;
            continue;
        }
        let start = x;
        while x < buttons_start && blank(x) {
            x += 1;
        }
        // Keep one column of padding next to content clickable; the row's
        // ends (logo, buttons) need none.
        let a = if start > logo_cols { start + 1 } else { start };
        let b = if x < buttons_start { x - 1 } else { x };
        let at_edge = start == logo_cols || x == buttons_start;
        let long_enough = x - start >= MIN_DRAG_RUN || (at_edge && b > a);
        if long_enough && b > a {
            drag.push((a, b));
        }
    }
    if logo_cols > 0 {
        match drag.first_mut() {
            Some(first) if first.0 == logo_cols => first.0 = 0,
            _ => drag.insert(0, (0, logo_cols)),
        }
    }
    Some(CaptionLayout {
        logo_cols,
        buttons_start,
        button_cols,
        drag,
    })
}

/// Blend two colors, when both are true-color.
fn mix(a: Color, b: Color, t: f32) -> Option<Color> {
    match (a, b) {
        (Color::Rgb(r1, g1, b1), Color::Rgb(r2, g2, b2)) => {
            let m = |x: u8, y: u8| (x as f32 + (y as f32 - x as f32) * t).round() as u8;
            Some(Color::Rgb(m(r1, r2), m(g1, g2), m(b1, b2)))
        }
        _ => None,
    }
}

/// Paint the caption into the first row of `buf`: blank the logo's columns
/// (the image is drawn over them by [`crate::logo`]) and draw the three
/// caption buttons.
///
/// The logo's columns keep the background the application gave them; their
/// glyphs go, so nothing (a border corner, say) shows round the image.
pub fn paint_caption(
    buf: &mut Buffer,
    layout: &CaptionLayout,
    hovered: Option<CaptionButton>,
    pressed: Option<CaptionButton>,
    maximized: bool,
) {
    let area = buf.area;
    for x in 0..layout.logo_cols.min(area.width) {
        let cell = &mut buf[(area.x + x, area.y)];
        let bg = cell.bg;
        cell.reset();
        cell.set_bg(bg).set_symbol(" ");
    }
    paint_caption_buttons(buf, layout, hovered, pressed, maximized);
}

/// Paint the three caption buttons into the first row of `buf`.
///
/// The buttons take the colors the application gave the row's cells under
/// them, so they match any theme; hover and press lighten or darken that
/// background the way Windows does, and the close button turns red.
fn paint_caption_buttons(
    buf: &mut Buffer,
    layout: &CaptionLayout,
    hovered: Option<CaptionButton>,
    pressed: Option<CaptionButton>,
    maximized: bool,
) {
    let area = buf.area;
    let y = area.y;
    let base = buf[(area.x + layout.buttons_start, y)].clone();
    let (bg, fg) = (base.bg, base.fg);

    for (i, button) in CaptionButton::ALL.iter().copied().enumerate() {
        let is_pressed = pressed == Some(button) && hovered == Some(button);
        let is_hovered = hovered == Some(button);
        let (cell_bg, cell_fg) = match (button, is_pressed, is_hovered) {
            (CaptionButton::Close, true, _) => (CLOSE_PRESSED_BG, Color::White),
            (CaptionButton::Close, false, true) => (CLOSE_HOVER_BG, Color::White),
            (_, true, _) => (
                mix(bg, fg, 0.22).unwrap_or(fg),
                mix(bg, fg, 0.22).map_or(bg, |_| fg),
            ),
            (_, false, true) => (
                mix(bg, fg, 0.12).unwrap_or(fg),
                mix(bg, fg, 0.12).map_or(bg, |_| fg),
            ),
            _ => (bg, fg),
        };
        let start = layout.buttons_start + i as u16 * layout.button_cols;
        // The last button absorbs any rounding so the row ends flush.
        let end = if i == 2 {
            area.width
        } else {
            start + layout.button_cols
        };
        let glyph_col = start + (end - start) / 2;
        for x in start..end {
            let cell = &mut buf[(area.x + x, y)];
            cell.reset();
            cell.set_bg(cell_bg).set_fg(cell_fg);
            if x == glyph_col {
                cell.set_symbol(button.glyph(maximized));
            } else {
                cell.set_symbol(" ");
            }
        }
    }
}

/// The integrated title bar for one window.
///
/// Holds the Windows subclass (when installed) and the last layout painted.
/// On other platforms it is inert: [`TitleBar::paint`] does nothing and
/// [`TitleBar::is_supported`] is false.
pub struct TitleBar {
    #[cfg(target_os = "windows")]
    win: Option<win::Subclass>,
    /// Whether the integrated frame is currently in effect.
    active: bool,
    /// Last dark-mode value pushed to the window frame.
    dark: Option<bool>,
}

impl TitleBar {
    /// Install the integration on `window`. A no-op off Windows, and on
    /// Windows when `FRESH_GUI_SYSTEM_TITLE_BAR` is set to anything but `0`.
    pub fn install(window: &Window) -> Self {
        #[cfg(target_os = "windows")]
        {
            let opted_out = std::env::var(SYSTEM_TITLE_BAR_ENV)
                .map(|v| !v.is_empty() && v != "0")
                .unwrap_or(false);
            let win = if opted_out {
                tracing::info!("{SYSTEM_TITLE_BAR_ENV} set: keeping the system title bar");
                None
            } else {
                win::Subclass::install(window)
            };
            Self {
                win,
                active: false,
                dark: None,
            }
        }
        #[cfg(not(target_os = "windows"))]
        {
            let _ = window;
            Self {
                active: false,
                dark: None,
            }
        }
    }

    /// Whether this platform/window can integrate the title bar at all.
    pub fn is_supported(&self) -> bool {
        #[cfg(target_os = "windows")]
        {
            self.win.is_some()
        }
        #[cfg(not(target_os = "windows"))]
        {
            false
        }
    }

    /// Whether the integrated frame is in effect right now.
    pub fn is_active(&self) -> bool {
        self.active
    }

    /// The insets to ask the application to keep free on the next frame, or
    /// `None` when the integration cannot be on (unsupported platform, opted
    /// out, fullscreen, window too narrow).
    pub fn request(
        &self,
        cols: u16,
        cell_size: (f64, f64),
        scale: f64,
        fullscreen: bool,
    ) -> Option<TitleBarInsets> {
        if !self.is_supported() || fullscreen {
            return None;
        }
        requested_insets(cols, cell_size, scale)
    }

    /// Paint the caption into a freshly rendered frame and publish the
    /// geometry the window procedure hit-tests against.
    ///
    /// `requested` is what [`TitleBar::request`] asked for this frame, `kept`
    /// the application's answer (see [`caption_layout`]). Returns the layout
    /// painted, if any. Call
    /// [`TitleBar::apply_frame`] after the frame is drawn to switch the window
    /// frame to match.
    pub fn paint(
        &mut self,
        buf: &mut Buffer,
        requested: Option<TitleBarInsets>,
        kept: Option<&TitleBarKept>,
        cell_size: (f64, f64),
        maximized: bool,
    ) -> Option<CaptionLayout> {
        let layout = match (requested, kept) {
            (Some(r), Some(k)) if self.is_supported() => caption_layout(buf, r, k),
            _ => None,
        };
        if let Some(layout) = &layout {
            let (hovered, pressed) = self.button_state();
            paint_caption(buf, layout, hovered, pressed, maximized);
        }
        self.publish(layout.as_ref(), cell_size);
        layout
    }

    /// Switch the window frame to match the last [`TitleBar::paint`]: the
    /// integrated frame while a layout is published, the system frame
    /// otherwise. Cheap when nothing changed.
    pub fn apply_frame(&mut self) {
        #[cfg(target_os = "windows")]
        if let Some(win) = &self.win {
            let want = win.has_layout();
            if want != self.active {
                self.active = want;
                win.set_enabled(want);
            }
        }
    }

    /// Hovered and pressed caption buttons, as the window procedure last saw
    /// them. Both `None` off Windows.
    fn button_state(&self) -> (Option<CaptionButton>, Option<CaptionButton>) {
        #[cfg(target_os = "windows")]
        if let Some(win) = &self.win {
            return win.button_state();
        }
        (None, None)
    }

    /// Whether the caption buttons' hover/press state changed since the last
    /// call, so the frame needs repainting.
    pub fn take_dirty(&self) -> bool {
        #[cfg(target_os = "windows")]
        if let Some(win) = &self.win {
            return win.take_dirty();
        }
        false
    }

    /// Match the window frame (border, shadow, the system caption when it is
    /// shown) to a dark or light editor theme. Windows only; cheap when the
    /// value is unchanged.
    pub fn set_dark_mode(&mut self, window: &Window, dark: bool) {
        if self.dark == Some(dark) {
            return;
        }
        self.dark = Some(dark);
        #[cfg(target_os = "windows")]
        win::set_dark_mode(window, dark);
        #[cfg(not(target_os = "windows"))]
        let _ = window;
    }

    fn publish(&self, layout: Option<&CaptionLayout>, cell_size: (f64, f64)) {
        #[cfg(target_os = "windows")]
        if let Some(win) = &self.win {
            win.publish(layout, cell_size);
        }
        #[cfg(not(target_os = "windows"))]
        let _ = (layout, cell_size);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn kept_only(insets: TitleBarInsets) -> TitleBarKept {
        TitleBarKept {
            insets,
            no_drag: Vec::new(),
        }
    }
    use ratatui::layout::Rect;

    fn row(text: &str, width: u16) -> Buffer {
        let mut buf = Buffer::empty(Rect::new(0, 0, width, 3));
        buf.set_string(0, 0, text, ratatui::style::Style::default());
        buf
    }

    /// 9×20 px cells at scale 1: 5-column buttons, a 4-column logo.
    const CELL: (f64, f64) = (9.0, 20.0);

    fn insets(width: u16) -> TitleBarInsets {
        requested_insets(width, CELL, 1.0).unwrap()
    }

    #[test]
    fn requested_insets_hold_logo_and_buttons() {
        // 46 px at scale 1 over 9 px cells rounds to 5 columns; the logo is
        // ceil(20 / 9) = 3 columns square plus one of air.
        assert_eq!(insets(120), TitleBarInsets { left: 4, right: 15 });
        // 92 px over 9 px cells.
        assert_eq!(button_cols(9.0, 2.0), 8);
        // Never thinner than three columns, so the glyph has room either side.
        assert_eq!(button_cols(20.0, 1.0), 3);
        // Too narrow: no integration at all.
        assert_eq!(requested_insets(25, CELL, 1.0), None);
    }

    #[test]
    fn buttons_take_the_right_end_and_drag_follows_the_labels() {
        // The application kept the insets: labels start after the logo.
        let buf = row("     File  Edit  View ", 120);
        let r = insets(120);
        let l = caption_layout(&buf, r, &kept_only(r)).unwrap();
        assert_eq!(l.button_cols, 5);
        assert_eq!(l.buttons_start, 120 - 15);
        assert_eq!(l.logo_cols, 4);
        // The logo's columns are caption; the gaps between labels are too
        // short; after "View" (last char at 20) one padding column stays
        // clickable and the rest is caption.
        assert_eq!(l.drag, vec![(0, 4), (22, 105)]);
    }

    #[test]
    fn long_gaps_between_content_are_draggable() {
        // Two tab strips side by side, with a wide empty stretch between the
        // first pane's tabs and the second pane's.
        let mut text = String::from("    a.rs × ");
        text.push_str(&" ".repeat(20));
        text.push_str("b.rs × ");
        let buf = row(&text, 100);
        let r = insets(100);
        let l = caption_layout(&buf, r, &kept_only(r)).unwrap();
        // "×" at 9; run 10..31 trimmed by one each side.
        assert!(l.drag.contains(&(11, 30)), "{:?}", l.drag);
    }

    #[test]
    fn spans_the_app_marks_are_never_caption() {
        // A dock's first row with an empty stretch, then the menu.
        let mut text = String::from("Sessions");
        text.push_str(&" ".repeat(22));
        text.push_str("File  Edit ");
        let buf = row(&text, 100);
        let r = insets(100);
        let kept = TitleBarInsets { left: 0, right: 15 };
        let free = caption_layout(&buf, r, &kept_only(kept)).unwrap();
        assert_eq!(free.drag.first(), Some(&(9, 29)));
        let l = caption_layout(
            &buf,
            r,
            &TitleBarKept {
                insets: kept,
                no_drag: vec![(0, 30)],
            },
        )
        .unwrap();
        // Only the stretch after the menu labels is caption now.
        assert_eq!(l.drag, vec![(41, 85)]);
    }

    #[test]
    fn no_logo_unless_the_left_inset_was_kept() {
        let buf = row("Explorer", 80);
        let r = insets(80);
        let l = caption_layout(&buf, r, &kept_only(TitleBarInsets { left: 0, right: 15 })).unwrap();
        assert_eq!(l.logo_cols, 0);
        assert_eq!(l.logo_placement(CELL), None);
        // "Explorer" ends at 7; the rest is caption.
        assert_eq!(l.drag, vec![(9, 65)]);
    }

    #[test]
    fn no_caption_unless_the_right_inset_was_kept() {
        let buf = row(" File ", 80);
        let r = insets(80);
        assert_eq!(
            caption_layout(&buf, r, &kept_only(TitleBarInsets::default())),
            None
        );
        assert_eq!(
            caption_layout(&buf, r, &kept_only(TitleBarInsets { left: 4, right: 10 })),
            None
        );
    }

    #[test]
    fn empty_row_is_all_drag() {
        let buf = row("", 80);
        let r = insets(80);
        assert_eq!(
            caption_layout(&buf, r, &kept_only(r)).unwrap().drag,
            vec![(0, 65)]
        );
    }

    #[test]
    fn content_running_under_the_buttons_leaves_no_drag_area() {
        let text = format!("    {}", "x".repeat(96));
        let buf = row(&text, 100);
        let r = insets(100);
        let l = caption_layout(&buf, r, &kept_only(r)).unwrap();
        assert_eq!(l.drag, vec![(0, 4)]);
    }

    #[test]
    fn logo_is_centered_in_its_columns() {
        let buf = row("", 80);
        let r = insets(80);
        let l = caption_layout(&buf, r, &kept_only(r)).unwrap();
        // A 16 px square centered in 4 columns of 9 px and in the 20 px row.
        let p = l.logo_placement(CELL).unwrap();
        assert_eq!((p.size, p.y), (16, 2));
        assert_eq!(p.x, 10);
    }

    #[test]
    fn paint_draws_three_glyphs_in_the_row_colors_and_blanks_the_logo() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 60, 2));
        let style = ratatui::style::Style::default()
            .bg(Color::Rgb(30, 30, 30))
            .fg(Color::Rgb(220, 220, 220));
        buf.set_style(Rect::new(0, 0, 60, 1), style);
        buf.set_string(0, 0, "┌──", style);
        let r = insets(60);
        let l = caption_layout(&buf, r, &kept_only(r)).unwrap();
        paint_caption(&mut buf, &l, None, None, false);
        let symbols: String = (l.buttons_start..60)
            .map(|x| buf[(x, 0)].symbol().to_string())
            .collect();
        assert_eq!(
            symbols.split_whitespace().collect::<Vec<_>>(),
            ["─", "□", "✕"]
        );
        assert_eq!(buf[(59, 0)].bg, Color::Rgb(30, 30, 30));
        // The logo's columns are blank, on the row's background.
        assert_eq!(buf[(0, 0)].symbol(), " ");
        assert_eq!(buf[(0, 0)].bg, Color::Rgb(30, 30, 30));
        // Row 1 is untouched.
        assert_eq!(buf[(59, 1)].symbol(), " ");
    }

    #[test]
    fn hover_tints_and_close_turns_red() {
        let mut buf = Buffer::empty(Rect::new(0, 0, 60, 1));
        let style = ratatui::style::Style::default()
            .bg(Color::Rgb(0, 0, 0))
            .fg(Color::Rgb(200, 200, 200));
        buf.set_style(Rect::new(0, 0, 60, 1), style);
        let r = insets(60);
        let l = caption_layout(&buf, r, &kept_only(r)).unwrap();
        paint_caption(&mut buf, &l, Some(CaptionButton::Close), None, true);
        assert_eq!(buf[(59, 0)].bg, CLOSE_HOVER_BG);
        let mut buf2 = buf.clone();
        paint_caption(&mut buf2, &l, Some(CaptionButton::Minimize), None, true);
        assert_eq!(buf2[(l.buttons_start, 0)].bg, Color::Rgb(24, 24, 24));
        // Maximized shows the restore glyph.
        let max_glyph_col = l.buttons_start + l.button_cols + l.button_cols / 2;
        assert_eq!(buf2[(max_glyph_col, 0)].symbol(), "▫");
    }
}
