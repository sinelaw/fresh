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
//! ([`crate::GuiApplication::title_bar_insets_kept`]). Whatever is on that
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
//! * A **Windows** half that subclasses the winit window procedure to remove
//!   the system caption (`WM_NCCALCSIZE`) and answer `WM_NCHITTEST` from the
//!   geometry the neutral half computed. Returning `HTMAXBUTTON` over the
//!   maximize button is what makes the Windows 11 Snap Layouts flyout appear.
//!   winit 0.30 has no hit-test hook, hence the subclass.
//!
//! The logo itself is an image, not cells: see [`crate::logo`].
//!
//! Set `FRESH_GUI_SYSTEM_TITLE_BAR=1` to keep the system title bar.

use crate::logo::LogoPlacement;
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
    fn to_u8(self) -> u8 {
        match self {
            Self::Minimize => 1,
            Self::Maximize => 2,
            Self::Close => 3,
        }
    }

    #[cfg_attr(not(target_os = "windows"), allow(dead_code))]
    fn from_u8(v: u8) -> Option<Self> {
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
/// `requested` is what was asked of the application, `kept` what it says it
/// kept free. The caption needs the full right inset; the logo is drawn only
/// if the left inset was kept too. Returns `None` when the integration has to
/// stay off for this frame.
///
/// `no_drag` lists column spans `[start, end)` that are never caption even
/// when blank (an interactive panel's empty space, say): the scan treats
/// them as content.
pub fn caption_layout(
    buf: &Buffer,
    requested: TitleBarInsets,
    kept: TitleBarInsets,
    no_drag: &[(u16, u16)],
) -> Option<CaptionLayout> {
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
    /// the application's answer, `no_drag` the spans it says must stay
    /// client area (see [`caption_layout`]). Returns the layout painted, if any. Call
    /// [`TitleBar::apply_frame`] after the frame is drawn to switch the window
    /// frame to match.
    pub fn paint(
        &mut self,
        buf: &mut Buffer,
        requested: Option<TitleBarInsets>,
        kept: Option<TitleBarInsets>,
        no_drag: &[(u16, u16)],
        cell_size: (f64, f64),
        maximized: bool,
    ) -> Option<CaptionLayout> {
        let layout = match (requested, kept) {
            (Some(r), Some(k)) if self.is_supported() => caption_layout(buf, r, k, no_drag),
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

#[cfg(target_os = "windows")]
mod win {
    //! The Windows half: a window-procedure subclass that removes the system
    //! caption and hit-tests the menu row.
    //!
    //! Follows Microsoft's "Custom Window Frame Using DWM" and "Support snap
    //! layouts for desktop apps on Windows 11": keep `WS_CAPTION` /
    //! `WS_THICKFRAME` (so DWM still draws the border and shadow and Aero Snap
    //! works), move only the *top* of the client rectangle up in
    //! `WM_NCCALCSIZE`, answer `WM_NCHITTEST` with `HTCAPTION` /
    //! `HTMINBUTTON` / `HTMAXBUTTON` / `HTCLOSE` / `HTTOP*`, and handle the
    //! non-client button messages ourselves, because `DefWindowProc` would
    //! paint the legacy caption buttons over our client area.

    use super::{CaptionButton, CaptionLayout};
    use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU8, Ordering};
    use std::sync::{Arc, Mutex};
    use windows_sys::Win32::Foundation::{HWND, LPARAM, LRESULT, POINT, RECT, WPARAM};
    use windows_sys::Win32::Graphics::Dwm::{DwmSetWindowAttribute, DWMWA_USE_IMMERSIVE_DARK_MODE};
    use windows_sys::Win32::Graphics::Gdi::ScreenToClient;
    use windows_sys::Win32::UI::HiDpi::{GetDpiForWindow, GetSystemMetricsForDpi};
    use windows_sys::Win32::UI::Input::KeyboardAndMouse::{
        TrackMouseEvent, TME_LEAVE, TME_NONCLIENT, TRACKMOUSEEVENT,
    };
    use windows_sys::Win32::UI::Shell::{DefSubclassProc, RemoveWindowSubclass, SetWindowSubclass};
    use windows_sys::Win32::UI::WindowsAndMessaging::{
        GetClientRect, IsZoomed, PostMessageW, SetWindowPos, HTCAPTION, HTCLIENT, HTCLOSE,
        HTMAXBUTTON, HTMINBUTTON, HTTOP, HTTOPLEFT, HTTOPRIGHT, NCCALCSIZE_PARAMS, SC_CLOSE,
        SC_MAXIMIZE, SC_MINIMIZE, SC_RESTORE, SM_CXPADDEDBORDER, SM_CYFRAME, SWP_FRAMECHANGED,
        SWP_NOACTIVATE, SWP_NOMOVE, SWP_NOOWNERZORDER, SWP_NOSIZE, SWP_NOZORDER, WM_MOUSEMOVE,
        WM_NCCALCSIZE, WM_NCDESTROY, WM_NCHITTEST, WM_NCLBUTTONDBLCLK, WM_NCLBUTTONDOWN,
        WM_NCLBUTTONUP, WM_NCMOUSELEAVE, WM_NCMOUSEMOVE, WM_SYSCOMMAND,
    };
    use winit::raw_window_handle::{HasWindowHandle, RawWindowHandle};
    use winit::window::Window;

    /// Identifies our subclass on the HWND ("FRSH").
    const SUBCLASS_ID: usize = 0x4652_5348;

    /// State shared between the render loop and the window procedure.
    ///
    /// Both run on the UI thread, but the procedure is a free function that
    /// only gets a pointer, so the fields are atomics rather than cells.
    /// Geometry is in physical client pixels.
    #[derive(Default)]
    struct Shared {
        /// The integrated frame is in effect (caption removed).
        enabled: AtomicBool,
        /// The render loop has a layout to hit-test against.
        has_layout: AtomicBool,
        /// Height of the caption row (the first cell row).
        caption_h: AtomicI32,
        /// Left edge of the minimize button.
        buttons_left: AtomicI32,
        /// Width of one caption button.
        button_w: AtomicI32,
        /// Draggable runs of the caption row, `[left, right)` in pixels.
        /// Only the UI thread touches it (the render loop writes, the window
        /// procedure reads), so the lock is never contended; the procedure
        /// still only `try_lock`s, so it can never block.
        drag: Mutex<Vec<(i32, i32)>>,
        /// Hovered / pressed button (`CaptionButton::to_u8`, 0 = none).
        hovered: AtomicU8,
        pressed: AtomicU8,
        /// Hover/press changed; the frame needs repainting.
        dirty: AtomicBool,
        /// A `TME_NONCLIENT` leave notification is armed.
        tracking: AtomicBool,
    }

    pub struct Subclass {
        hwnd: HWND,
        shared: Arc<Shared>,
    }

    fn hwnd_of(window: &Window) -> Option<HWND> {
        match window.window_handle().ok()?.as_raw() {
            RawWindowHandle::Win32(h) => Some(h.hwnd.get() as HWND),
            _ => None,
        }
    }

    impl Subclass {
        pub fn install(window: &Window) -> Option<Self> {
            let hwnd = hwnd_of(window)?;
            let shared = Arc::new(Shared::default());
            // The procedure owns one strong reference, released on WM_NCDESTROY.
            let raw = Arc::into_raw(shared.clone());
            // SAFETY: `hwnd` is a live window owned by this thread (winit
            // creates it on the event-loop thread, which is this one), and
            // `raw` stays valid until the procedure reclaims it.
            let ok =
                unsafe { SetWindowSubclass(hwnd, Some(subclass_proc), SUBCLASS_ID, raw as usize) };
            if ok == 0 {
                // SAFETY: the subclass was not installed, so the reference we
                // handed over is still ours to drop.
                unsafe { drop(Arc::from_raw(raw)) };
                tracing::warn!("SetWindowSubclass failed; keeping the system title bar");
                return None;
            }
            tracing::debug!("integrated title bar subclass installed");
            Some(Self { hwnd, shared })
        }

        pub fn has_layout(&self) -> bool {
            self.shared.has_layout.load(Ordering::Relaxed)
        }

        pub fn publish(&self, layout: Option<&CaptionLayout>, cell_size: (f64, f64)) {
            let s = &self.shared;
            match layout {
                Some(l) => {
                    let (cw, ch) = cell_size;
                    let px = |cols: u16| (cols as f64 * cw).round() as i32;
                    s.caption_h.store(ch.round() as i32, Ordering::Relaxed);
                    s.buttons_left.store(px(l.buttons_start), Ordering::Relaxed);
                    s.button_w
                        .store(px(l.button_cols).max(1), Ordering::Relaxed);
                    if let Ok(mut drag) = s.drag.lock() {
                        drag.clear();
                        drag.extend(l.drag.iter().map(|&(a, b)| (px(a), px(b))));
                    }
                    s.has_layout.store(true, Ordering::Relaxed);
                }
                None => s.has_layout.store(false, Ordering::Relaxed),
            }
        }

        /// Turn the integrated frame on or off, and make Windows recompute
        /// the frame (`WM_NCCALCSIZE`) so the client area grows or shrinks.
        pub fn set_enabled(&self, enabled: bool) {
            self.shared.enabled.store(enabled, Ordering::Relaxed);
            if !enabled {
                self.shared.hovered.store(0, Ordering::Relaxed);
                self.shared.pressed.store(0, Ordering::Relaxed);
            }
            tracing::debug!(enabled, "integrated title bar frame");
            // SAFETY: a live HWND owned by this thread.
            unsafe {
                SetWindowPos(
                    self.hwnd,
                    std::ptr::null_mut(),
                    0,
                    0,
                    0,
                    0,
                    SWP_FRAMECHANGED
                        | SWP_NOMOVE
                        | SWP_NOSIZE
                        | SWP_NOZORDER
                        | SWP_NOOWNERZORDER
                        | SWP_NOACTIVATE,
                );
            }
        }

        pub fn button_state(&self) -> (Option<CaptionButton>, Option<CaptionButton>) {
            (
                CaptionButton::from_u8(self.shared.hovered.load(Ordering::Relaxed)),
                CaptionButton::from_u8(self.shared.pressed.load(Ordering::Relaxed)),
            )
        }

        pub fn take_dirty(&self) -> bool {
            self.shared.dirty.swap(false, Ordering::Relaxed)
        }
    }

    pub fn set_dark_mode(window: &Window, dark: bool) {
        let Some(hwnd) = hwnd_of(window) else { return };
        let value: i32 = dark.into();
        // SAFETY: `value` outlives the call; the size matches a BOOL.
        let hr = unsafe {
            DwmSetWindowAttribute(
                hwnd,
                DWMWA_USE_IMMERSIVE_DARK_MODE as u32,
                &value as *const i32 as *const _,
                std::mem::size_of::<i32>() as u32,
            )
        };
        if hr < 0 {
            // Windows 10 before 20H1 does not know the attribute; harmless.
            tracing::debug!("DWMWA_USE_IMMERSIVE_DARK_MODE failed: 0x{:08X}", hr as u32);
        }
    }

    fn button_for_hit(code: u32) -> Option<CaptionButton> {
        match code {
            HTMINBUTTON => Some(CaptionButton::Minimize),
            HTMAXBUTTON => Some(CaptionButton::Maximize),
            HTCLOSE => Some(CaptionButton::Close),
            _ => None,
        }
    }

    fn hit_for_button(button: CaptionButton) -> u32 {
        match button {
            CaptionButton::Minimize => HTMINBUTTON,
            CaptionButton::Maximize => HTMAXBUTTON,
            CaptionButton::Close => HTCLOSE,
        }
    }

    /// Thickness of the resize frame at this window's DPI. `padded` adds the
    /// padded border, which is how far a maximized window overhangs its
    /// monitor.
    unsafe fn frame_thickness(hwnd: HWND, padded: bool) -> i32 {
        let dpi = GetDpiForWindow(hwnd);
        let mut t = GetSystemMetricsForDpi(SM_CYFRAME, dpi);
        if padded {
            t += GetSystemMetricsForDpi(SM_CXPADDEDBORDER, dpi);
        }
        t
    }

    fn point_from_lparam(lparam: LPARAM) -> POINT {
        POINT {
            x: (lparam & 0xFFFF) as u16 as i16 as i32,
            y: ((lparam >> 16) & 0xFFFF) as u16 as i16 as i32,
        }
    }

    /// The hit-test result for a client-area point, given the published
    /// geometry. `None` means "ordinary client area".
    unsafe fn caption_hit(hwnd: HWND, s: &Shared, pt: POINT) -> Option<u32> {
        if pt.y < 0 {
            return None;
        }
        let maximized = IsZoomed(hwnd) != 0;
        // The caption no longer has a top frame, so give the resize edge
        // back: a band as thick as the system's resize frame.
        if !maximized {
            let band = frame_thickness(hwnd, false);
            if pt.y < band {
                let mut rc: RECT = std::mem::zeroed();
                GetClientRect(hwnd, &mut rc);
                let corner = band * 2;
                return Some(if pt.x < corner {
                    HTTOPLEFT
                } else if pt.x >= rc.right - corner {
                    HTTOPRIGHT
                } else {
                    HTTOP
                });
            }
        }
        if !s.has_layout.load(Ordering::Relaxed) || pt.y >= s.caption_h.load(Ordering::Relaxed) {
            return None;
        }
        let left = s.buttons_left.load(Ordering::Relaxed);
        let width = s.button_w.load(Ordering::Relaxed).max(1);
        if pt.x >= left {
            // Anything right of the minimize button's left edge is a button;
            // the last one runs to the window's edge (Fitts's law for close).
            let index = ((pt.x - left) / width).min(2) as usize;
            return Some(hit_for_button(CaptionButton::ALL[index]));
        }
        let on_drag = s
            .drag
            .try_lock()
            .is_ok_and(|drag| drag.iter().any(|&(a, b)| pt.x >= a && pt.x < b));
        on_drag.then_some(HTCAPTION)
    }

    fn set_hovered(s: &Shared, button: Option<CaptionButton>) {
        let v = button.map_or(0, CaptionButton::to_u8);
        if s.hovered.swap(v, Ordering::Relaxed) != v {
            s.dirty.store(true, Ordering::Relaxed);
        }
    }

    unsafe extern "system" fn subclass_proc(
        hwnd: HWND,
        msg: u32,
        wparam: WPARAM,
        lparam: LPARAM,
        _id: usize,
        refdata: usize,
    ) -> LRESULT {
        // SAFETY: `refdata` is the pointer `install` leaked; it stays valid
        // until the WM_NCDESTROY arm below reclaims it.
        let s = &*(refdata as *const Shared);
        let enabled = s.enabled.load(Ordering::Relaxed);

        match msg {
            WM_NCCALCSIZE if enabled && wparam != 0 => {
                // Let the default frame be computed (side and bottom resize
                // borders, DWM shadow), then put the top back where the
                // window starts: that removes the caption and its top border.
                let params = &mut *(lparam as *mut NCCALCSIZE_PARAMS);
                let top = params.rgrc[0].top;
                let r = DefSubclassProc(hwnd, msg, wparam, lparam);
                if r != 0 {
                    return r;
                }
                // A maximized window overhangs the monitor by the frame; keep
                // the first row on screen.
                let inset = if IsZoomed(hwnd) != 0 {
                    frame_thickness(hwnd, true)
                } else {
                    0
                };
                params.rgrc[0].top = top + inset;
                0
            }

            WM_NCHITTEST if enabled => {
                let r = DefSubclassProc(hwnd, msg, wparam, lparam);
                if r != HTCLIENT as LRESULT {
                    // The side/bottom resize borders, as the system decided.
                    return r;
                }
                let mut pt = point_from_lparam(lparam);
                ScreenToClient(hwnd, &mut pt);
                caption_hit(hwnd, s, pt).map_or(r, |hit| hit as LRESULT)
            }

            WM_NCMOUSEMOVE if enabled => {
                set_hovered(s, button_for_hit(wparam as u32));
                if !s.tracking.swap(true, Ordering::Relaxed) {
                    let mut tme = TRACKMOUSEEVENT {
                        cbSize: std::mem::size_of::<TRACKMOUSEEVENT>() as u32,
                        dwFlags: TME_LEAVE | TME_NONCLIENT,
                        hwndTrack: hwnd,
                        dwHoverTime: 0,
                    };
                    TrackMouseEvent(&mut tme);
                }
                DefSubclassProc(hwnd, msg, wparam, lparam)
            }

            WM_NCMOUSELEAVE => {
                s.tracking.store(false, Ordering::Relaxed);
                set_hovered(s, None);
                if s.pressed.swap(0, Ordering::Relaxed) != 0 {
                    s.dirty.store(true, Ordering::Relaxed);
                }
                DefSubclassProc(hwnd, msg, wparam, lparam)
            }

            WM_MOUSEMOVE if enabled => {
                // Into the client area: no caption button is hovered any more
                // (covers a missed WM_NCMOUSELEAVE).
                set_hovered(s, None);
                DefSubclassProc(hwnd, msg, wparam, lparam)
            }

            // Swallow presses on our buttons: DefWindowProc would start its
            // own modal tracking and paint the legacy caption buttons.
            WM_NCLBUTTONDOWN | WM_NCLBUTTONDBLCLK
                if enabled && button_for_hit(wparam as u32).is_some() =>
            {
                let b = button_for_hit(wparam as u32).map_or(0, CaptionButton::to_u8);
                s.pressed.store(b, Ordering::Relaxed);
                s.dirty.store(true, Ordering::Relaxed);
                0
            }

            WM_NCLBUTTONUP if enabled && button_for_hit(wparam as u32).is_some() => {
                let button = button_for_hit(wparam as u32);
                let was = CaptionButton::from_u8(s.pressed.swap(0, Ordering::Relaxed));
                s.dirty.store(true, Ordering::Relaxed);
                if button == was {
                    // WM_SYSCOMMAND rather than ShowWindow, so the window
                    // animates and anything watching system commands sees it.
                    let command = match button {
                        Some(CaptionButton::Minimize) => SC_MINIMIZE,
                        Some(CaptionButton::Maximize) if IsZoomed(hwnd) != 0 => SC_RESTORE,
                        Some(CaptionButton::Maximize) => SC_MAXIMIZE,
                        _ => SC_CLOSE,
                    };
                    PostMessageW(hwnd, WM_SYSCOMMAND, command as WPARAM, 0);
                }
                0
            }

            WM_NCDESTROY => {
                RemoveWindowSubclass(hwnd, Some(subclass_proc), SUBCLASS_ID);
                // SAFETY: reclaims the reference `install` leaked; nothing
                // calls this procedure again after it is removed.
                drop(Arc::from_raw(refdata as *const Shared));
                DefSubclassProc(hwnd, msg, wparam, lparam)
            }

            _ => DefSubclassProc(hwnd, msg, wparam, lparam),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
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
        let l = caption_layout(&buf, r, r, &[]).unwrap();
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
        let l = caption_layout(&buf, r, r, &[]).unwrap();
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
        let free = caption_layout(&buf, r, kept, &[]).unwrap();
        assert_eq!(free.drag.first(), Some(&(9, 29)));
        let l = caption_layout(&buf, r, kept, &[(0, 30)]).unwrap();
        // Only the stretch after the menu labels is caption now.
        assert_eq!(l.drag, vec![(41, 85)]);
    }

    #[test]
    fn no_logo_unless_the_left_inset_was_kept() {
        let buf = row("Explorer", 80);
        let r = insets(80);
        let l = caption_layout(&buf, r, TitleBarInsets { left: 0, right: 15 }, &[]).unwrap();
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
            caption_layout(&buf, r, TitleBarInsets::default(), &[]),
            None
        );
        assert_eq!(
            caption_layout(&buf, r, TitleBarInsets { left: 4, right: 10 }, &[]),
            None
        );
    }

    #[test]
    fn empty_row_is_all_drag() {
        let buf = row("", 80);
        let r = insets(80);
        assert_eq!(caption_layout(&buf, r, r, &[]).unwrap().drag, vec![(0, 65)]);
    }

    #[test]
    fn content_running_under_the_buttons_leaves_no_drag_area() {
        let text = format!("    {}", "x".repeat(96));
        let buf = row(&text, 100);
        let r = insets(100);
        let l = caption_layout(&buf, r, r, &[]).unwrap();
        assert_eq!(l.drag, vec![(0, 4)]);
    }

    #[test]
    fn logo_is_centered_in_its_columns() {
        let buf = row("", 80);
        let r = insets(80);
        let l = caption_layout(&buf, r, r, &[]).unwrap();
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
        let l = caption_layout(&buf, r, r, &[]).unwrap();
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
        let l = caption_layout(&buf, r, r, &[]).unwrap();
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
