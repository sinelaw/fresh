//! Terminal color capability detection and color conversion
//!
//! This module handles detecting the terminal's color support level and
//! converting RGB colors to the nearest approximation for limited color terminals.
//!
//! # Usage
//!
//! Detect capability at startup and pass it to the Editor:
//! ```ignore
//! let capability = ColorCapability::detect();
//! let editor = Editor::new(config, width, height, dir_context, capability)?;
//! ```
//!
//! The Editor will automatically convert colors during rendering based on the capability.

use ratatui::style::Color;
use std::sync::{LazyLock, OnceLock};

/// Terminal color capability levels
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorCapability {
    /// Full 24-bit RGB color support (16 million colors)
    TrueColor,
    /// 256 color palette (xterm-256color)
    Color256,
    /// Basic 16 color palette (standard ANSI colors)
    Color16,
}

impl ColorCapability {
    /// Detect the terminal's color capability
    /// Can be overridden with FRESH_COLOR_MODE env var: "truecolor", "256", or "16"
    pub fn detect() -> Self {
        Self::detect_from(|name| std::env::var(name).ok())
    }

    /// As [`detect`](Self::detect), reading the variables through `var`
    /// rather than from this process — for a daemon rendering for a terminal
    /// whose environment arrived with its client.
    pub fn detect_from(var: impl Fn(&str) -> Option<String>) -> Self {
        // Check for manual override first
        if let Some(mode) = var("FRESH_COLOR_MODE") {
            match mode.to_lowercase().as_str() {
                "truecolor" | "24bit" | "true" => return ColorCapability::TrueColor,
                "256" | "256color" => return ColorCapability::Color256,
                "16" | "basic" | "ansi" => return ColorCapability::Color16,
                _ => {} // Fall through to auto-detection
            }
        }

        // Check TERM first for multiplexers that don't support truecolor
        // (they may pass through COLORTERM from the outer terminal)
        if let Some(term) = var("TERM") {
            let t = term.to_lowercase();

            // GNU Screen doesn't support truecolor - cap at 256
            if t.starts_with("screen") {
                return ColorCapability::Color256;
            }

            // tmux usually supports 256, some configs support truecolor
            if t.starts_with("tmux") {
                if t.contains("direct") {
                    return ColorCapability::TrueColor;
                }
                // Check COLORTERM - tmux can pass through truecolor if configured
                if let Some(colorterm) = var("COLORTERM") {
                    let ct = colorterm.to_lowercase();
                    if ct == "truecolor" || ct == "24bit" {
                        return ColorCapability::TrueColor;
                    }
                }
                return ColorCapability::Color256;
            }
        }

        // Check COLORTERM - reliable for truecolor (but not inside Screen/tmux)
        if let Some(colorterm) = var("COLORTERM") {
            let ct = colorterm.to_lowercase();
            if ct == "truecolor" || ct == "24bit" {
                return ColorCapability::TrueColor;
            }
        }

        // Windows Terminal sets WT_SESSION and supports truecolor
        if var("WT_SESSION").is_some() {
            return ColorCapability::TrueColor;
        }

        // Check TERM for other indicators
        if let Some(term) = var("TERM") {
            let t = term.to_lowercase();

            // Check for truecolor indicators
            if t.contains("truecolor") || t.contains("24bit") || t.contains("direct") {
                return ColorCapability::TrueColor;
            }

            // Check for 256color
            if t.contains("256color") || t.contains("256-color") {
                return ColorCapability::Color256;
            }

            // Modern terminals that support truecolor
            if t.contains("kitty")
                || t.contains("alacritty")
                || t.contains("iterm")
                || t.contains("vte")
                || t.contains("konsole")
                || t.contains("gnome")
                || t.contains("wezterm")
            {
                return ColorCapability::TrueColor;
            }

            // xterm usually supports 256
            if t.starts_with("xterm") {
                return ColorCapability::Color256;
            }

            // Linux console, dumb terminal - basic colors only
            if t == "linux" || t == "cons25" || t == "dumb" {
                return ColorCapability::Color16;
            }
        }

        // Default to 256 as safe middle ground
        ColorCapability::Color256
    }
}

/// Convert an RGB color to the nearest 256-color palette index
///
/// The 256-color palette consists of:
/// - 0-15: Standard ANSI colors (basic 16 colors) — never chosen here, their
///   RGB belongs to the user's terminal palette
/// - 16-231: 6x6x6 color cube (216 colors)
/// - 232-255: Grayscale ramp (24 shades)
///
/// Each channel snaps to its *nearest* cube level, and the result is compared
/// with the nearest grey on the ramp; whichever is closer wins. That is what
/// xterm and tmux do. Flooring the channels instead (as this used to) threw
/// dark, slightly tinted colours to a far-away saturated entry: the default
/// theme's `#323C5A` selection became `#00005F`, which sits 1.04:1 from the
/// editor background — a selection nobody could see (issue #1900).
fn rgb_to_256(r: u8, g: u8, b: u8) -> u8 {
    // Nearest cube level for one channel. The levels are 0, 95, 135, 175,
    // 215, 255: the midpoints are 47.5, 115, then every 40 from there.
    fn cube_level(v: u8) -> u8 {
        if v < 48 {
            0
        } else if v < 115 {
            1
        } else {
            (v - 35) / 40
        }
    }
    fn distance((r1, g1, b1): (u8, u8, u8), (r2, g2, b2): (u8, u8, u8)) -> u32 {
        let d = |a: u8, b: u8| (a as i32 - b as i32).pow(2) as u32;
        d(r1, r2) + d(g1, g2) + d(b1, b2)
    }

    let (qr, qg, qb) = (cube_level(r), cube_level(g), cube_level(b));
    let cube_rgb = (
        CUBE_VALUES[qr as usize],
        CUBE_VALUES[qg as usize],
        CUBE_VALUES[qb as usize],
    );
    let cube_idx = 16 + 36 * qr + 6 * qg + qb;
    if cube_rgb == (r, g, b) {
        return cube_idx;
    }

    // Nearest grey on the ramp (8, 18, ..., 238).
    let average = (r as u16 + g as u16 + b as u16) / 3;
    let grey_step = if average > 238 {
        23
    } else {
        (average.saturating_sub(3) / 10) as u8
    };
    let grey = 8 + 10 * grey_step;

    if distance((grey, grey, grey), (r, g, b)) < distance(cube_rgb, (r, g, b)) {
        232 + grey_step
    } else {
        cube_idx
    }
}

/// Convert an RGB color to the nearest basic 16 ANSI color
fn rgb_to_16(r: u8, g: u8, b: u8) -> Color {
    // Calculate luminance and saturation to help with color matching
    let max = r.max(g).max(b);
    let min = r.min(g).min(b);
    let lum = (max as u16 + min as u16) / 2;
    let is_bright = lum > 127;

    // Check for grayscale
    let gray_threshold = 30;
    if max - min < gray_threshold {
        return if lum < 64 {
            Color::Black
        } else if lum < 128 {
            Color::DarkGray
        } else if lum < 192 {
            Color::Gray
        } else {
            Color::White
        };
    }

    // Determine dominant color(s)
    let r_dom = r >= g && r >= b;
    let g_dom = g >= r && g >= b;
    let b_dom = b >= r && b >= g;

    // Determine if secondary colors are significant
    let threshold = max / 2;
    let r_sig = r > threshold;
    let g_sig = g > threshold;
    let b_sig = b > threshold;

    // Map to ANSI colors
    match (r_dom, g_dom, b_dom, r_sig, g_sig, b_sig) {
        // Pure colors
        (true, false, false, true, false, false) => {
            if is_bright {
                Color::LightRed
            } else {
                Color::Red
            }
        }
        (false, true, false, false, true, false) => {
            if is_bright {
                Color::LightGreen
            } else {
                Color::Green
            }
        }
        (false, false, true, false, false, true) => {
            if is_bright {
                Color::LightBlue
            } else {
                Color::Blue
            }
        }

        // Yellow (red + green)
        (_, _, false, true, true, false) => {
            if is_bright {
                Color::LightYellow
            } else {
                Color::Yellow
            }
        }

        // Cyan (green + blue)
        (false, _, _, false, true, true) => {
            if is_bright {
                Color::LightCyan
            } else {
                Color::Cyan
            }
        }

        // Magenta (red + blue)
        (_, false, _, true, false, true) => {
            if is_bright {
                Color::LightMagenta
            } else {
                Color::Magenta
            }
        }

        // White-ish (all colors significant)
        (_, _, _, true, true, true) => {
            if is_bright {
                Color::White
            } else {
                Color::Gray
            }
        }

        // Fallback
        _ => {
            if is_bright {
                Color::White
            } else {
                Color::DarkGray
            }
        }
    }
}

/// Convert a Color to the appropriate format for the terminal's capability
pub fn convert_color(color: Color, capability: ColorCapability) -> Color {
    match capability {
        ColorCapability::TrueColor => color, // No conversion needed
        ColorCapability::Color256 => match color {
            Color::Rgb(r, g, b) => Color::Indexed(rgb_to_256(r, g, b)),
            _ => color, // Named colors work in 256-color mode
        },
        ColorCapability::Color16 => match color {
            Color::Rgb(r, g, b) => rgb_to_16(r, g, b),
            Color::Indexed(idx) => indexed_to_16(idx),
            _ => color, // Named colors are already 16-color compatible
        },
    }
}

/// Convert a 256-color index to the nearest 16 color
fn indexed_to_16(idx: u8) -> Color {
    match idx {
        // Standard colors (0-7)
        0 => Color::Black,
        1 => Color::Red,
        2 => Color::Green,
        3 => Color::Yellow,
        4 => Color::Blue,
        5 => Color::Magenta,
        6 => Color::Cyan,
        7 => Color::Gray,
        // Bright colors (8-15)
        8 => Color::DarkGray,
        9 => Color::LightRed,
        10 => Color::LightGreen,
        11 => Color::LightYellow,
        12 => Color::LightBlue,
        13 => Color::LightMagenta,
        14 => Color::LightCyan,
        15 => Color::White,
        // Color cube (16-231) - convert back to RGB then to 16
        16..=231 => {
            let idx = idx - 16;
            let r = (idx / 36) * 51;
            let g = ((idx % 36) / 6) * 51;
            let b = (idx % 6) * 51;
            rgb_to_16(r, g, b)
        }
        // Grayscale (232-255)
        232..=255 => {
            let gray = (idx - 232) * 10 + 8;
            if gray < 64 {
                Color::Black
            } else if gray < 128 {
                Color::DarkGray
            } else if gray < 192 {
                Color::Gray
            } else {
                Color::White
            }
        }
    }
}

/// Minimum WCAG contrast ratio for readable text.
/// WCAG AA requires 4.5:1 for normal text; we use 3.0 as a practical minimum
/// since terminal fonts are typically large/monospace.
///
/// This is the bar `enforce_minimum_contrast` holds every 256-color cell to,
/// and the bar the builtin themes' own colors are held to (see the theme
/// tests) — nothing rewrites foregrounds on a truecolor terminal, so there the
/// theme has to get it right on its own.
pub(crate) const MIN_CONTRAST_RATIO: f64 = 3.0;

/// The 6 discrete values used in the 256-color cube (indices 16-231)
const CUBE_VALUES: [u8; 6] = [0x00, 0x5f, 0x87, 0xaf, 0xd7, 0xff];

/// sRGB -> linear for every possible channel value.
///
/// The conversion is a `powf` per channel and luminance needs three of them, so
/// a contrast comparison costs six. The input is a `u8`, so the entire domain
/// fits in a 256-entry table and the `powf` calls disappear from the render
/// path entirely.
static LINEAR_CHANNEL: LazyLock<[f64; 256]> = LazyLock::new(|| {
    std::array::from_fn(|c| {
        let s = c as f64 / 255.0;
        if s <= 0.04045 {
            s / 12.92
        } else {
            ((s + 0.055) / 1.055).powf(2.4)
        }
    })
});

/// Relative luminance of every 256-color palette entry, so the candidate scan
/// in `find_readable_256_color` is table lookups rather than recomputed
/// luminance for all 240 candidates.
static PALETTE_LUMINANCE: LazyLock<[f64; 256]> = LazyLock::new(|| {
    std::array::from_fn(|idx| {
        let (r, g, b) = idx_to_rgb(idx as u8);
        relative_luminance(r, g, b)
    })
});

/// Convert a sRGB component to linear for luminance calculation
fn srgb_to_linear(c: u8) -> f64 {
    LINEAR_CHANNEL[c as usize]
}

/// Compute relative luminance per WCAG 2.x
fn relative_luminance(r: u8, g: u8, b: u8) -> f64 {
    0.2126 * srgb_to_linear(r) + 0.7152 * srgb_to_linear(g) + 0.0722 * srgb_to_linear(b)
}

/// Compute WCAG contrast ratio between two colors given as (r, g, b)
pub fn contrast_ratio(fg: (u8, u8, u8), bg: (u8, u8, u8)) -> f64 {
    let l1 = relative_luminance(fg.0, fg.1, fg.2);
    let l2 = relative_luminance(bg.0, bg.1, bg.2);
    let (lighter, darker) = if l1 > l2 { (l1, l2) } else { (l2, l1) };
    (lighter + 0.05) / (darker + 0.05)
}

/// Standard ANSI color RGB approximations (indices 0-15)
const ANSI_COLORS: [(u8, u8, u8); 16] = [
    (0, 0, 0),
    (128, 0, 0),
    (0, 128, 0),
    (128, 128, 0),
    (0, 0, 128),
    (128, 0, 128),
    (0, 128, 128),
    (192, 192, 192),
    (128, 128, 128),
    (255, 0, 0),
    (0, 255, 0),
    (255, 255, 0),
    (0, 0, 255),
    (255, 0, 255),
    (0, 255, 255),
    (255, 255, 255),
];

/// The RGB a terminal actually paints for `color` at a given capability.
///
/// `None` for the default color and the 16 ANSI colors, by name or by number:
/// those resolve against the terminal's own palette, so no fixed RGB describes
/// them. This is the palette inverse of
/// `convert_color`, and the only supported way to ask "what will actually be
/// on screen" — don't re-derive the cube/gray-ramp constants elsewhere.
pub fn painted_rgb(color: Color, capability: ColorCapability) -> Option<(u8, u8, u8)> {
    match convert_color(color, capability) {
        Color::Rgb(r, g, b) => Some((r, g, b)),
        Color::Indexed(idx @ 16..) => Some(idx_to_rgb(idx)),
        _ => None,
    }
}

/// The foreground to paint so text stays legible on `bg`, or `None` to keep
/// the foreground as-is.
///
/// `None` means "leave it alone": either the pair already clears
/// [`MIN_CONTRAST_RATIO`], or one of the colors belongs to the terminal's own
/// palette (`Reset`, named ANSI) and its real value is the user's to decide.
///
/// This is what lets a background overlay be *visible* without being allowed
/// to erase the text under it. A background tint that stands clearly apart
/// from `editor.bg` and from `editor.selection_bg` necessarily lands in the
/// luminance band where syntax foregrounds live, so some collision is
/// unavoidable; repairing the few cells that collide is cheaper than giving up
/// either visibility or legibility. The replacement is chosen by
/// `find_readable_256_color`, which picks the *nearest* palette entry clearing
/// the ratio, so a colliding comment stays recognisably a comment.
pub fn repaired_fg(fg: Color, bg: Color) -> Option<Color> {
    let fg_rgb = painted_rgb(fg, ColorCapability::TrueColor)?;
    let bg_rgb = painted_rgb(bg, ColorCapability::TrueColor)?;
    if contrast_ratio(fg_rgb, bg_rgb) >= MIN_CONTRAST_RATIO {
        return None;
    }
    let fg_idx = color_to_palette_index(fg)?;
    Some(Color::Indexed(find_readable_256_color(fg_idx, bg_rgb)))
}

/// Get the RGB values for a 256-color palette index
fn idx_to_rgb(idx: u8) -> (u8, u8, u8) {
    match idx {
        0..=15 => ANSI_COLORS[idx as usize],
        16..=231 => {
            let i = idx - 16;
            (
                CUBE_VALUES[(i / 36) as usize],
                CUBE_VALUES[((i % 36) / 6) as usize],
                CUBE_VALUES[(i % 6) as usize],
            )
        }
        232..=255 => {
            let g = (idx - 232) * 10 + 8;
            (g, g, g)
        }
    }
}

/// Resolve any Color to its 256-color palette index.
///
/// Every color we can reason about has an exact index: the named ANSI colors
/// *are* palette entries 0-15 (`ANSI_COLORS` is the leading slice of
/// `idx_to_rgb`), and RGB quantizes through `rgb_to_256`. Returns None for
/// `Reset`, whose appearance belongs to the terminal.
///
/// This is what reduces the contrast fixup to a two-`u8` lookup — see
/// `readable_fg_row`.
fn color_to_palette_index(color: Color) -> Option<u8> {
    match color {
        Color::Indexed(idx) => Some(idx),
        Color::Rgb(r, g, b) => Some(rgb_to_256(r, g, b)),
        _ => AnsiColor::named_by(color).map(u8::from),
    }
}

/// One of the 16 ANSI colors: black, red, green, yellow, blue, magenta, cyan,
/// white (0-7), then their bright forms (8-15).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AnsiColor(u8);

impl AnsiColor {
    /// All of them, by number.
    pub const ALL: [Self; 16] = {
        let mut all = [Self(0); 16];
        let mut n = 0;
        while n < all.len() {
            all[n] = Self(n as u8);
            n += 1;
        }
        all
    };

    /// The names ratatui has for them, by number.
    const NAMES: [Color; 16] = [
        Color::Black,
        Color::Red,
        Color::Green,
        Color::Yellow,
        Color::Blue,
        Color::Magenta,
        Color::Cyan,
        Color::Gray,
        Color::DarkGray,
        Color::LightRed,
        Color::LightGreen,
        Color::LightYellow,
        Color::LightBlue,
        Color::LightMagenta,
        Color::LightCyan,
        Color::White,
    ];

    /// Palette color `n`, if it is one of the 16.
    pub fn new(n: u8) -> Option<Self> {
        Self::ALL.get(usize::from(n)).copied()
    }

    /// The one `color` is, by name or by number.
    pub fn named_by(color: Color) -> Option<Self> {
        match color {
            Color::Indexed(n) => Self::new(n),
            _ => Self::ALL.into_iter().find(|c| c.name() == color),
        }
    }

    /// The color, by name.
    pub fn name(self) -> Color {
        Self::NAMES[usize::from(self.0)]
    }

    /// Its entry in `palette`, which has one for each.
    pub fn of<T: Copy>(self, palette: &[T; 16]) -> T {
        palette[usize::from(self.0)]
    }
}

impl From<AnsiColor> for u8 {
    fn from(color: AnsiColor) -> u8 {
        color.0
    }
}

/// Resolve any Color to an RGB tuple for contrast computation.
/// Returns None for Reset/default colors (which we can't reason about).
///
/// RGB colors keep their exact channels; everything else resolves through its
/// palette index, so the named-color mapping lives in exactly one place.
///
/// The render path works in palette indices and reaches for `idx_to_rgb`
/// directly. This backs the tests that assert the two agree, and the
/// plugin API that reports the colours of drawn cells
/// (`getRenderedRows`), where a palette colour must come back as a colour
/// rather than as "the terminal's default".
pub fn color_to_rgb(color: Color) -> Option<(u8, u8, u8)> {
    match color {
        Color::Rgb(r, g, b) => Some((r, g, b)),
        other => Some(idx_to_rgb(color_to_palette_index(other)?)),
    }
}

/// Find the nearest 256-color index that has sufficient contrast against a background.
/// Tries to stay close to the original color's hue while meeting the contrast minimum.
fn find_readable_256_color(fg_idx: u8, bg_rgb: (u8, u8, u8)) -> u8 {
    let fg_rgb = idx_to_rgb(fg_idx);
    let bg_lum = relative_luminance(bg_rgb.0, bg_rgb.1, bg_rgb.2);

    // If contrast is already sufficient, return as-is
    if contrast_ratio(fg_rgb, bg_rgb) >= MIN_CONTRAST_RATIO {
        return fg_idx;
    }

    // Strategy: search the 256-color palette for the closest color that meets
    // the contrast threshold. "Closest" is measured as weighted RGB distance
    // from the original fg color, so we preserve hue as much as possible.
    let mut best_idx = fg_idx;
    let mut best_distance = u32::MAX;

    // Determine if we need to go lighter or darker than the background
    let need_lighter = bg_lum < 0.5;

    // Search color cube (16-231) and grayscale ramp (232-255)
    for candidate in 16..=255u8 {
        let c_rgb = idx_to_rgb(candidate);
        let c_lum = PALETTE_LUMINANCE[candidate as usize];

        // Skip candidates in the wrong direction (optimization)
        if need_lighter && c_lum <= bg_lum {
            continue;
        }
        if !need_lighter && c_lum >= bg_lum {
            continue;
        }

        let cr = if c_lum > bg_lum {
            (c_lum + 0.05) / (bg_lum + 0.05)
        } else {
            (bg_lum + 0.05) / (c_lum + 0.05)
        };

        if cr < MIN_CONTRAST_RATIO {
            continue;
        }

        // Weighted RGB distance (compuphase formula — perceptually better than Euclidean)
        let r_mean = (fg_rgb.0 as u32 + c_rgb.0 as u32) / 2;
        let dr = fg_rgb.0 as i32 - c_rgb.0 as i32;
        let dg = fg_rgb.1 as i32 - c_rgb.1 as i32;
        let db = fg_rgb.2 as i32 - c_rgb.2 as i32;
        let dist = ((2 * 512 + r_mean as i32) * dr * dr
            + 4 * dg * dg * 256
            + (2 * 767 - r_mean as i32) * db * db) as u32;

        if dist < best_distance {
            best_distance = dist;
            best_idx = candidate;
        }
    }

    best_idx
}

/// Convert all colors in a ratatui Buffer for the given color capability
/// This is the main entry point - call once after all widgets have rendered
pub fn convert_buffer_colors(buffer: &mut ratatui::buffer::Buffer, capability: ColorCapability) {
    // For true color terminals, no conversion needed
    if capability == ColorCapability::TrueColor {
        return;
    }

    // Iterate through all cells and convert colors
    for cell in buffer.content.iter_mut() {
        cell.fg = convert_color(cell.fg, capability);
        cell.bg = convert_color(cell.bg, capability);
    }

    // Enforce minimum contrast for 256-color mode
    if capability == ColorCapability::Color256 {
        enforce_minimum_contrast(buffer);
    }
}

/// Readable-foreground answers for a single background, indexed by foreground.
type ReadableRow = [u8; 256];

/// `(foreground, background) -> readable foreground` is a pure function of two
/// palette indices, so it is a lookup table rather than something to recompute
/// per cell. One row per background, filled on first use: a session paints only
/// a handful of distinct backgrounds, and a row is built once and then amortized
/// over every frame for the rest of the process.
///
/// This is what keeps the pass proportional to the number of cells instead of
/// cells x 240 palette candidates (issue #2982). The per-cell search cost ~12.7us
/// for every cell falling short of the threshold, and on a dimmed full-screen
/// modal that is every cell on screen, on every frame.
static READABLE_FG: [OnceLock<ReadableRow>; 256] = [const { OnceLock::new() }; 256];

/// The readable-foreground row for `bg_idx`, computing it on first use.
fn readable_fg_row(bg_idx: u8) -> &'static ReadableRow {
    READABLE_FG[bg_idx as usize].get_or_init(|| {
        let bg_rgb = idx_to_rgb(bg_idx);
        std::array::from_fn(|fg_idx| find_readable_256_color(fg_idx as u8, bg_rgb))
    })
}

/// The foreground to actually paint for `fg` on `bg`.
///
/// Returns `fg` untouched when the pair already clears `MIN_CONTRAST_RATIO`, or
/// when either color is the terminal default. Leaving readable colors alone
/// matters beyond tidiness: rewriting a named color to `Indexed` would emit a
/// longer escape sequence for no visual difference.
///
/// Likewise when either is an ANSI color given by number (`Indexed(0..=15)`):
/// the embedded terminal draws a program's color so where it is the outer
/// terminal's own. `idx_to_rgb` is only a guess at what that looks like, and
/// "repairing" the guess would replace the user's color.
fn readable_fg(fg: Color, bg: Color) -> Color {
    if [fg, bg].iter().any(|c| matches!(c, Color::Indexed(0..=15))) {
        return fg;
    }
    let (Some(fg_idx), Some(bg_idx)) = (color_to_palette_index(fg), color_to_palette_index(bg))
    else {
        return fg; // Can't enforce contrast against the terminal default
    };

    let readable = readable_fg_row(bg_idx)[fg_idx as usize];
    if readable == fg_idx {
        fg
    } else {
        Color::Indexed(readable)
    }
}

/// Post-conversion pass: ensure every fg/bg pair in the buffer has sufficient
/// WCAG contrast ratio. Adjusts fg colors when contrast is too low.
fn enforce_minimum_contrast(buffer: &mut ratatui::buffer::Buffer) {
    for cell in buffer.content.iter_mut() {
        if is_half_block(cell.symbol()) {
            continue;
        }
        cell.fg = readable_fg(cell.fg, cell.bg);
    }
}

/// `▀` and `▄` are two pixels, not a glyph on a background: their foreground
/// and background are the colors of the upper and lower half (a picture drawn
/// in half blocks, by Fresh or by a program in a terminal). Two halves of
/// nearly the same color are the picture, so making the foreground "readable"
/// would repaint it, turning a dark area green.
fn is_half_block(symbol: &str) -> bool {
    matches!(symbol, "▀" | "▄")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_rgb_to_256_black() {
        assert_eq!(rgb_to_256(0, 0, 0), 16); // Should map to black in color cube
    }

    #[test]
    fn test_rgb_to_256_white() {
        assert_eq!(rgb_to_256(255, 255, 255), 231); // Should map to white in color cube
    }

    #[test]
    fn test_rgb_to_256_red() {
        let idx = rgb_to_256(255, 0, 0);
        assert!((16..=231).contains(&idx)); // Should be in color cube
                                            // Pure red should be index 196 (5*36 + 0*6 + 0 + 16)
        assert_eq!(idx, 196);
    }

    #[test]
    fn test_rgb_to_256_grayscale() {
        let idx = rgb_to_256(128, 128, 128);
        assert!(idx >= 232); // Should be in grayscale range (232-255, u8 max is 255)
    }

    #[test]
    fn test_rgb_to_256_light_gray_no_overflow() {
        // Regression test: light grays near 248 used to overflow u8 and become 0 (black)
        // These are colors used in the light theme for menus
        let idx_245 = rgb_to_256(245, 245, 245); // menu_bg
        let idx_248 = rgb_to_256(248, 248, 248); // menu_dropdown_bg

        // Light grays should map to grayscale ramp (232-255) or white (231), not black
        assert!(
            idx_245 >= 231,
            "RGB(245,245,245) should be light, got index {}",
            idx_245
        );
        assert!(
            idx_248 >= 231,
            "RGB(248,248,248) should be light, got index {}",
            idx_248
        );

        // Critical: ensure no overflow to 0 (which would display as black)
        assert_ne!(idx_245, 0, "RGB(245,245,245) overflowed to 0");
        assert_ne!(idx_248, 0, "RGB(248,248,248) overflowed to 0");
    }

    /// Issue #1900: the default theme's selection `#323C5A` quantized to
    /// `#00005F` (index 17) — a dark navy 1.04:1 from the background — while
    /// `#444444` sits far closer. Quantization must pick the palette entry
    /// actually nearest the colour, for every colour.
    #[test]
    fn test_rgb_to_256_picks_the_nearest_palette_entry() {
        let distance = |(r1, g1, b1): (u8, u8, u8), (r2, g2, b2): (u8, u8, u8)| {
            let d = |a: u8, b: u8| (a as i32 - b as i32).pow(2);
            d(r1, r2) + d(g1, g2) + d(b1, b2)
        };
        assert_eq!(rgb_to_256(50, 60, 90), 238, "#323C5A should become #444444");
        for r in (0..=255u8).step_by(5) {
            for g in (0..=255u8).step_by(5) {
                for b in (0..=255u8).step_by(5) {
                    let got = distance(idx_to_rgb(rgb_to_256(r, g, b)), (r, g, b));
                    let best = (16..=255u8)
                        .map(|i| distance(idx_to_rgb(i), (r, g, b)))
                        .min()
                        .unwrap();
                    assert_eq!(
                        got,
                        best,
                        "({r},{g},{b}) -> {} is not the nearest entry",
                        rgb_to_256(r, g, b)
                    );
                }
            }
        }
    }

    #[test]
    fn test_rgb_to_256_grayscale_never_overflows() {
        // Property test: no grayscale value should ever produce index 0-15 (ANSI colors)
        // or cause overflow, and a grey must stay a grey — the ramp, or one of
        // the cube's own greys (black, white, and the diagonal such as
        // `#5F5F5F`) when that is nearer.
        for gray in 0..=255u8 {
            let idx = rgb_to_256(gray, gray, gray);
            let (r, g, b) = idx_to_rgb(idx);
            assert!(
                idx >= 16 && r == g && g == b,
                "Gray {} mapped to index {} ({:?}), expected an achromatic palette entry",
                gray,
                idx,
                (r, g, b)
            );
        }
    }

    #[test]
    fn test_rgb_to_16_basic_colors() {
        // Pure red
        assert!(matches!(rgb_to_16(255, 0, 0), Color::LightRed | Color::Red));
        // Pure green
        assert!(matches!(
            rgb_to_16(0, 255, 0),
            Color::LightGreen | Color::Green
        ));
        // Pure blue
        assert!(matches!(
            rgb_to_16(0, 0, 255),
            Color::LightBlue | Color::Blue
        ));
        // Black
        assert_eq!(rgb_to_16(0, 0, 0), Color::Black);
        // White
        assert_eq!(rgb_to_16(255, 255, 255), Color::White);
    }

    #[test]
    fn test_convert_color_truecolor() {
        let color = Color::Rgb(100, 150, 200);
        let converted = convert_color(color, ColorCapability::TrueColor);
        assert_eq!(converted, color);
    }

    #[test]
    fn test_convert_color_256() {
        let color = Color::Rgb(100, 150, 200);
        let converted = convert_color(color, ColorCapability::Color256);
        assert!(matches!(converted, Color::Indexed(_)));
    }

    #[test]
    fn test_convert_color_16() {
        let color = Color::Rgb(100, 150, 200);
        let converted = convert_color(color, ColorCapability::Color16);
        // Should be a named color, not RGB or Indexed
        assert!(!matches!(converted, Color::Rgb(_, _, _)));
        assert!(!matches!(converted, Color::Indexed(_)));
    }

    // =========================================================================
    // Issue #1239: 256-color contrast enforcement tests
    // These tests verify that minimum contrast enforcement fixes the
    // previously broken theme pairs in 256-color mode.
    // =========================================================================

    /// Helper: compute WCAG contrast ratio between two 256-color indices
    /// using the module-level functions
    fn contrast_ratio_256(idx1: u8, idx2: u8) -> f64 {
        contrast_ratio(idx_to_rgb(idx1), idx_to_rgb(idx2))
    }

    /// Helper: simulate the contrast enforcement for a fg/bg pair
    fn enforce_pair(fg_rgb: (u8, u8, u8), bg_rgb: (u8, u8, u8)) -> (u8, u8) {
        let fg_idx = rgb_to_256(fg_rgb.0, fg_rgb.1, fg_rgb.2);
        let bg_idx = rgb_to_256(bg_rgb.0, bg_rgb.1, bg_rgb.2);
        let fixed_fg = find_readable_256_color(fg_idx, idx_to_rgb(bg_idx));
        (fixed_fg, bg_idx)
    }

    #[test]
    fn test_find_readable_256_color_already_good() {
        // White text on black bg — already has great contrast
        let result = find_readable_256_color(231, (0, 0, 0));
        assert_eq!(result, 231); // Should not change
    }

    #[test]
    fn test_find_readable_256_color_fixes_low_contrast() {
        // Two very dark colors — should adjust fg to be lighter
        let bg_rgb = idx_to_rgb(16); // black
        let fixed = find_readable_256_color(16, bg_rgb); // same color
        let cr = contrast_ratio(idx_to_rgb(fixed), bg_rgb);
        assert!(
            cr >= MIN_CONTRAST_RATIO,
            "Fixed fg idx {} should have contrast >= {}, got {:.2}",
            fixed,
            MIN_CONTRAST_RATIO,
            cr
        );
    }

    /// Solarized-dark: popup text on selection bg — contrast enforcement should fix it
    #[test]
    fn test_issue_1239_solarized_popup_selection_fixed() {
        let (fg, bg) = enforce_pair((131, 148, 150), (38, 139, 210));
        let cr = contrast_ratio_256(fg, bg);
        assert!(cr >= MIN_CONTRAST_RATIO,
            "Solarized popup text (fg={}) on selection (bg={}) should have contrast >= {}, got {:.2}",
            fg, bg, MIN_CONTRAST_RATIO, cr);
    }

    /// Nord: line numbers should be readable after enforcement
    #[test]
    fn test_issue_1239_nord_line_numbers_fixed() {
        let (fg, bg) = enforce_pair((76, 86, 106), (46, 52, 64));
        let cr = contrast_ratio_256(fg, bg);
        assert!(
            cr >= MIN_CONTRAST_RATIO,
            "Nord line numbers (fg={}) on bg={} should have contrast >= {}, got {:.2}",
            fg,
            bg,
            MIN_CONTRAST_RATIO,
            cr
        );
    }

    /// Nord: popup border should be readable after enforcement
    #[test]
    fn test_issue_1239_nord_popup_border_fixed() {
        let (fg, bg) = enforce_pair((76, 86, 106), (59, 66, 82));
        let cr = contrast_ratio_256(fg, bg);
        assert!(
            cr >= MIN_CONTRAST_RATIO,
            "Nord popup border (fg={}) on bg={} should have contrast >= {}, got {:.2}",
            fg,
            bg,
            MIN_CONTRAST_RATIO,
            cr
        );
    }

    /// Dracula: line numbers should be readable after enforcement
    #[test]
    fn test_issue_1239_dracula_line_numbers_fixed() {
        let (fg, bg) = enforce_pair((98, 114, 164), (40, 42, 54));
        let cr = contrast_ratio_256(fg, bg);
        assert!(
            cr >= MIN_CONTRAST_RATIO,
            "Dracula line numbers (fg={}) on bg={} should have contrast >= {}, got {:.2}",
            fg,
            bg,
            MIN_CONTRAST_RATIO,
            cr
        );
    }

    /// Light theme: Ctrl+P helper text should be readable after enforcement
    #[test]
    fn test_issue_1239_light_palette_helper_fixed() {
        // fg idx 7 (gray 192,192,192) on bg idx 152 (153,204,204)
        let bg_rgb = idx_to_rgb(152);
        let fixed_fg = find_readable_256_color(7, bg_rgb);
        let cr = contrast_ratio(idx_to_rgb(fixed_fg), bg_rgb);
        assert!(
            cr >= MIN_CONTRAST_RATIO,
            "Light theme palette helper (fg={}) on bg=152 should have contrast >= {}, got {:.2}",
            fixed_fg,
            MIN_CONTRAST_RATIO,
            cr
        );
    }

    /// Dark theme backgrounds used to collapse to pure black (idx 16/17),
    /// a limitation of the old floor-based `rgb_to_256` that this test once
    /// documented. Nearest-entry quantization keeps each a dark grey of its
    /// own, so a background and a slightly lighter band on it stay apart.
    #[test]
    fn test_issue_1239_dark_backgrounds_keep_their_shade() {
        let solarized_bg = rgb_to_256(0, 43, 54);
        let nord_bg = rgb_to_256(46, 52, 64);
        let dracula_bg = rgb_to_256(40, 42, 54);

        for (name, idx) in [
            ("solarized", solarized_bg),
            ("nord", nord_bg),
            ("dracula", dracula_bg),
        ] {
            assert!(idx > 17, "{name} bg={idx} collapsed to black");
        }
    }

    /// The lookup table must agree with the search it replaced, for every
    /// foreground/background pair that exists.
    #[test]
    fn readable_fg_agrees_with_direct_search_for_every_pair() {
        for bg_idx in 0..=255u8 {
            let bg_rgb = idx_to_rgb(bg_idx);
            for fg_idx in 0..=255u8 {
                let expected = find_readable_256_color(fg_idx, bg_rgb);
                assert_eq!(
                    readable_fg_row(bg_idx)[usize::from(fg_idx)],
                    expected,
                    "fg {fg_idx} on bg {bg_idx}"
                );
            }
        }
    }

    /// An ANSI color is the terminal's own by number as by name: what it looks
    /// like is not known, so it is not "repaired" against an overlay either.
    #[test]
    fn an_ansi_color_by_number_has_no_known_rgb() {
        let blue = Color::Indexed(4);
        assert_eq!(painted_rgb(blue, ColorCapability::TrueColor), None);
        assert_eq!(repaired_fg(blue, Color::Rgb(0, 0, 60)), None);
        assert_eq!(repaired_fg(Color::Rgb(0, 0, 60), blue), None);
    }

    /// The named ANSI colors are palette entries 0-15, so routing them through
    /// an index must not change the color they resolve to.
    #[test]
    fn named_colors_resolve_to_their_palette_entry() {
        for color in [
            Color::Black,
            Color::Red,
            Color::Green,
            Color::Yellow,
            Color::Blue,
            Color::Magenta,
            Color::Cyan,
            Color::Gray,
            Color::DarkGray,
            Color::LightRed,
            Color::LightGreen,
            Color::LightYellow,
            Color::LightBlue,
            Color::LightMagenta,
            Color::LightCyan,
            Color::White,
        ] {
            let idx = color_to_palette_index(color).expect("named colors have an index");
            assert_eq!(
                color_to_rgb(color),
                Some(idx_to_rgb(idx)),
                "{:?} must resolve to palette entry {}",
                color,
                idx
            );
        }
    }

    /// A foreground that is already readable keeps its exact representation —
    /// rewriting it to `Indexed` would emit a longer escape sequence for no
    /// visual difference.
    #[test]
    fn readable_fg_leaves_readable_named_colors_alone() {
        assert_eq!(readable_fg(Color::White, Color::Black), Color::White);
    }

    /// An ANSI color given by number is the outer terminal's own (the embedded
    /// terminal's programs print them): at 256 colors it goes out as it is,
    /// however the guess at its RGB reads on the background.
    #[test]
    fn ansi_colors_by_number_are_left_to_the_terminal() {
        use ratatui::buffer::Buffer;
        use ratatui::layout::Rect;

        let mut buffer = Buffer::empty(Rect::new(0, 0, 2, 1));
        for (cell, (fg, bg)) in buffer.content.iter_mut().zip([
            (Color::Indexed(4), Color::Rgb(30, 30, 30)),
            (Color::Rgb(229, 229, 229), Color::Indexed(11)),
        ]) {
            cell.set_symbol("x").set_fg(fg).set_bg(bg);
        }
        convert_buffer_colors(&mut buffer, ColorCapability::Color256);
        assert_eq!(buffer.content[0].fg, Color::Indexed(4));
        assert_eq!(
            buffer.content[1].fg,
            Color::Indexed(rgb_to_256(229, 229, 229))
        );
        assert_eq!(buffer.content[1].bg, Color::Indexed(11));
    }

    /// Terminal-default colors are the `terminal` theme's whole basis, and the
    /// early-out for them is what keeps that theme cheap to render.
    #[test]
    fn readable_fg_ignores_terminal_defaults() {
        assert_eq!(readable_fg(Color::Reset, Color::Reset), Color::Reset);
        assert_eq!(readable_fg(Color::White, Color::Reset), Color::White);
        assert_eq!(readable_fg(Color::Reset, Color::Black), Color::Reset);
    }

    /// Verify that contrast enforcement works end-to-end via convert_buffer_colors
    #[test]
    fn test_convert_buffer_colors_enforces_contrast() {
        use ratatui::buffer::Buffer;
        use ratatui::layout::Rect;

        let area = Rect::new(0, 0, 3, 1);
        let mut buffer = Buffer::empty(area);

        // Set up a low-contrast pair: dark fg on dark bg (both will map to near-black)
        buffer.content[0].fg = Color::Rgb(40, 42, 54); // Dracula bg as fg
        buffer.content[0].bg = Color::Rgb(46, 52, 64); // Nord bg as bg
        buffer.content[0].set_symbol("X");

        convert_buffer_colors(&mut buffer, ColorCapability::Color256);

        // After conversion + enforcement, the fg should have been adjusted
        let fg_rgb = color_to_rgb(buffer.content[0].fg).unwrap();
        let bg_rgb = color_to_rgb(buffer.content[0].bg).unwrap();
        let cr = contrast_ratio(fg_rgb, bg_rgb);
        assert!(
            cr >= MIN_CONTRAST_RATIO,
            "Buffer cell should have contrast >= {} after conversion, got {:.2} (fg={:?}, bg={:?})",
            MIN_CONTRAST_RATIO,
            cr,
            buffer.content[0].fg,
            buffer.content[0].bg
        );
    }

    /// A half block's two colors are the picture's upper and lower pixel, so
    /// they keep their nearest palette entries even when nearly equal; text on
    /// the same pair still has its foreground made readable.
    #[test]
    fn half_blocks_keep_their_colors_in_256_color_mode() {
        use ratatui::buffer::Buffer;
        use ratatui::layout::Rect;

        let mut buffer = Buffer::empty(Rect::new(0, 0, 3, 1));
        for (i, symbol) in ["▀", "▄", "X"].into_iter().enumerate() {
            buffer.content[i].set_symbol(symbol);
            buffer.content[i].fg = Color::Rgb(30, 30, 30);
            buffer.content[i].bg = Color::Rgb(42, 42, 42);
        }

        convert_buffer_colors(&mut buffer, ColorCapability::Color256);

        let (fg, bg) = (
            Color::Indexed(rgb_to_256(30, 30, 30)),
            Color::Indexed(rgb_to_256(42, 42, 42)),
        );
        for i in 0..2 {
            assert_eq!(
                (buffer.content[i].fg, buffer.content[i].bg),
                (fg, bg),
                "{:?}",
                buffer.content[i].symbol()
            );
        }
        assert_ne!(buffer.content[2].fg, fg, "text is still made readable");
    }
}
