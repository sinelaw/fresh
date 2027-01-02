//! The colors a terminal pane is drawn in: its foreground, its background
//! and the 16 ANSI colors its programs print.
//!
//! Programs also ask the terminal for them (`OSC 10 ; ?`, `OSC 11 ; ?`,
//! `OSC 4 ; n ; ?`), to pick a light or dark look, say. The emulator leaves
//! the answer to its embedder, and the answer is what shows. Each color is
//! the theme's; where the theme leaves it to the terminal, the one of the
//! terminal the editor runs in, as it said it ([`HostColors`]); else a
//! default. One [`TerminalColors`] per editor, shared by every terminal and
//! kept current by the frame (a theme change takes effect for the next
//! question).
//!
//! The grid and the scrollback keep an ANSI color as its number
//! ([`CellColor::Ansi`]) and it is looked up when drawn, so output already
//! there follows a change of the palette too.

use crate::view::color_support::{color_to_rgb, AnsiColor};
use crate::view::theme::Theme;
use ratatui::style::{Color, Style};
use std::sync::{Arc, Mutex};

/// The 16 ANSI colors where neither the theme nor the terminal the editor
/// runs in says them.
pub const ANSI_PALETTE: [(u8, u8, u8); 16] = [
    (0, 0, 0),
    (205, 49, 49),
    (13, 188, 121),
    (229, 229, 16),
    (36, 114, 200),
    (188, 63, 188),
    (17, 168, 205),
    (229, 229, 229),
    (102, 102, 102),
    (241, 76, 76),
    (35, 209, 139),
    (245, 245, 67),
    (59, 142, 234),
    (214, 112, 214),
    (41, 184, 219),
    (255, 255, 255),
];

/// A terminal cell's color. One with neither of these is the pane's own
/// foreground or background.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CellColor {
    /// What it looks like is the pane's to say, when it is drawn.
    Ansi(AnsiColor),
    Rgb(u8, u8, u8),
}

/// What one of a pane's ANSI colors is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PaneAnsi {
    /// This color: the theme's, or the program's own.
    Rgb(u8, u8, u8),
    /// This one of the terminal the editor runs in, which draws it itself:
    /// it alone is sure what it looks like. `rgb` is what programs that ask,
    /// and other clients, are told.
    Host { color: AnsiColor, rgb: (u8, u8, u8) },
}

impl PaneAnsi {
    pub fn rgb(self) -> (u8, u8, u8) {
        match self {
            PaneAnsi::Rgb(r, g, b) => (r, g, b),
            PaneAnsi::Host { rgb, .. } => rgb,
        }
    }
}

/// A terminal pane's colors: what it is drawn in, and what its program is
/// told.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PaneColors {
    pub foreground: (u8, u8, u8),
    pub background: (u8, u8, u8),
    /// The 16 ANSI colors, by number.
    pub ansi: [PaneAnsi; 16],
}

impl Default for PaneColors {
    /// Light text on black, until a theme says otherwise.
    fn default() -> Self {
        Self {
            foreground: (229, 229, 229),
            background: (0, 0, 0),
            ansi: ANSI_PALETTE.map(|(r, g, b)| PaneAnsi::Rgb(r, g, b)),
        }
    }
}

impl PaneColors {
    /// The color `cell` is drawn in.
    pub fn drawn(&self, cell: CellColor) -> Color {
        match cell {
            CellColor::Rgb(r, g, b) => Color::Rgb(r, g, b),
            CellColor::Ansi(color) => match color.of(&self.ansi) {
                PaneAnsi::Rgb(r, g, b) => Color::Rgb(r, g, b),
                PaneAnsi::Host { color, .. } => Color::Indexed(color.into()),
            },
        }
    }

    /// `style`, as escape codes in the pane's scrollback set it, with the
    /// ANSI colors it names as the pane draws them.
    pub fn drawn_style(&self, mut style: Style) -> Style {
        for color in [&mut style.fg, &mut style.bg] {
            if let Some(ansi) = color.and_then(AnsiColor::named_by) {
                *color = Some(self.drawn(CellColor::Ansi(ansi)));
            }
        }
        style
    }

    /// These, as this editor draws them, `own` being the colors it gives a
    /// pane itself. The workspace server says a pane's as RGB alone, so one
    /// that is the same as `own`'s is what `own` has it as: maybe the outer
    /// terminal's, by number.
    pub fn matched_to(self, own: &PaneColors) -> Self {
        let mut ansi = own.ansi;
        for (own, said) in ansi.iter_mut().zip(self.ansi) {
            if own.rgb() != said.rgb() {
                *own = said;
            }
        }
        Self { ansi, ..self }
    }

    /// Its background is dark: what a program that follows the terminal's
    /// light or dark look is told (`CSI ? 997 ; 1 n`, dark; `2`, light).
    pub fn is_dark(&self) -> bool {
        let (r, g, b) = self.background;
        // Relative luminance (Rec. 709) of the background, in 0..=255.
        let luma = 0.2126 * f32::from(r) + 0.7152 * f32::from(g) + 0.0722 * f32::from(b);
        luma < 128.0
    }
}

/// The pane colors, shared (an `Arc`).
#[derive(Debug, Clone, Default)]
pub struct TerminalColors(Arc<Mutex<PaneColors>>);

impl TerminalColors {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn get(&self) -> PaneColors {
        self.0.lock().map(|c| *c).unwrap_or_default()
    }

    /// Set them: whether they changed.
    pub fn set(&self, colors: PaneColors) -> bool {
        match self.0.lock() {
            Ok(mut c) if *c != colors => {
                *c = colors;
                true
            }
            _ => false,
        }
    }

    /// The pane colors `theme` gives in `host`, the terminal the editor runs
    /// in (`None`: it draws a window of its own). Whether they changed.
    ///
    /// The foreground and background are the theme's terminal colors. Where
    /// those are the terminal's own default (`Reset`), they are what `host`
    /// said (what `Reset` shows), else the theme's editor colors, else
    /// [`PaneColors::default`].
    ///
    /// An ANSI color the theme leaves unset is `host`'s own, or the one of
    /// `host`'s the theme names (`"LightBlue"`); with no `host`,
    /// [`ANSI_PALETTE`]'s.
    pub fn set_from_theme(&self, theme: &Theme, host: Option<&HostColors>) -> bool {
        let rgb = |c: Color| match c {
            Color::Rgb(r, g, b) => Some((r, g, b)),
            _ => None,
        };
        let default = PaneColors::default();
        let set = theme.terminal_ansi();
        let ansi = AnsiColor::ALL.map(|own| {
            if let Some(Color::Rgb(r, g, b)) = own.of(&set) {
                return PaneAnsi::Rgb(r, g, b);
            }
            let color = own.of(&set).and_then(AnsiColor::named_by).unwrap_or(own);
            match host {
                Some(host) => PaneAnsi::Host {
                    color,
                    rgb: host.ansi(color),
                },
                None => color.of(&default.ansi),
            }
        });
        self.set(PaneColors {
            foreground: rgb(theme.terminal_fg)
                .or(host.and_then(|h| h.foreground))
                .or_else(|| rgb(theme.editor_fg))
                .unwrap_or(default.foreground),
            background: rgb(theme.terminal_bg)
                .or(host.and_then(|h| h.background))
                .or_else(|| rgb(theme.editor_bg))
                .unwrap_or(default.background),
            ansi,
        })
    }
}

/// The colors of the terminal the editor itself runs in, as it answered
/// the editor's questions (`OSC 10 ; ?`, `OSC 11 ; ?`, `OSC 4 ; n ; ?`):
/// what a theme's "Default" color, and an ANSI color the theme leaves unset,
/// are on screen. `None` where it has not answered (it may never: not every
/// terminal does).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct HostColors {
    pub foreground: Option<(u8, u8, u8)>,
    pub background: Option<(u8, u8, u8)>,
    /// Its 16 ANSI colors, by number.
    pub ansi: [Option<(u8, u8, u8)>; 16],
}

impl HostColors {
    /// Its ANSI color as RGB: as it said it, else [`ANSI_PALETTE`]'s.
    pub fn ansi(&self, color: AnsiColor) -> (u8, u8, u8) {
        color.of(&self.ansi).unwrap_or(color.of(&ANSI_PALETTE))
    }

    /// What `color` looks like drawn in it; `None` for `Reset`.
    pub fn rgb(&self, color: Color) -> Option<(u8, u8, u8)> {
        AnsiColor::named_by(color)
            .map(|ansi| self.ansi(ansi))
            .or_else(|| color_to_rgb(color))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A theme of these terminal and editor colors, its ANSI colors unset.
    fn theme(terminal: (Color, Color), editor: (Color, Color)) -> Theme {
        let mut theme = Theme::load_builtin("dark").unwrap();
        (theme.terminal_fg, theme.terminal_bg) = terminal;
        (theme.editor_fg, theme.editor_bg) = editor;
        theme
    }

    const RESET: (Color, Color) = (Color::Reset, Color::Reset);

    #[test]
    fn theme_colors_fall_back_to_the_editor_then_the_default() {
        let colors = TerminalColors::new();
        let t = theme(
            (Color::Rgb(1, 2, 3), Color::Reset),
            (Color::Reset, Color::Rgb(9, 9, 9)),
        );
        colors.set_from_theme(&t, Some(&HostColors::default()));
        let pane = colors.get();
        assert_eq!((pane.foreground, pane.background), ((1, 2, 3), (9, 9, 9)));
        colors.set_from_theme(&theme(RESET, RESET), None);
        assert_eq!(colors.get(), PaneColors::default());
    }

    /// A theme's "Default" is the editor's own terminal's color, where that
    /// terminal said it, ahead of the theme's editor colors: it is what the
    /// terminal shows for it.
    #[test]
    fn default_colors_are_the_host_terminals() {
        let colors = TerminalColors::new();
        let host = HostColors {
            foreground: Some((10, 20, 30)),
            background: Some((250, 250, 240)),
            ..HostColors::default()
        };
        let t = theme(RESET, (Color::Rgb(255, 255, 255), Color::Rgb(0, 0, 0)));
        assert!(colors.set_from_theme(&t, Some(&host)));
        let pane = colors.get();
        assert_eq!(
            (pane.foreground, pane.background),
            ((10, 20, 30), (250, 250, 240))
        );
        assert!(!pane.is_dark());
        assert!(
            !colors.set_from_theme(&t, Some(&host)),
            "the same colors again are no change"
        );
    }

    fn ansi(n: u8) -> AnsiColor {
        AnsiColor::new(n).unwrap()
    }

    fn drawn(colors: &TerminalColors, n: u8) -> Color {
        colors.get().drawn(CellColor::Ansi(ansi(n)))
    }

    /// Each ANSI color is the theme's, else the host terminal's own, which
    /// draws it by number; its program is told what the host said it is.
    #[test]
    fn ansi_colors_are_the_themes_then_the_hosts() {
        let colors = TerminalColors::new();
        let mut t = theme(RESET, RESET);
        t.terminal_ansi_red = Some(Color::Rgb(1, 2, 3));
        t.terminal_ansi_blue = Some(Color::LightBlue);
        t.terminal_ansi_cyan = Some(Color::Reset);
        let mut host = HostColors::default();
        for n in [1, 2, 6, 12] {
            host.ansi[n] = Some((n as u8, 0, 0));
        }
        assert!(colors.set_from_theme(&t, Some(&host)));
        let told = colors.get().ansi.map(PaneAnsi::rgb);
        for (n, shown, rgb) in [
            (1, Color::Rgb(1, 2, 3), (1, 2, 3)),
            (2, Color::Indexed(2), (2, 0, 0)),
            // The one the theme names, and "Default", which is unset.
            (4, Color::Indexed(12), (12, 0, 0)),
            (6, Color::Indexed(6), (6, 0, 0)),
            // The host did not say what it looks like.
            (5, Color::Indexed(5), ANSI_PALETTE[5]),
        ] {
            assert_eq!((drawn(&colors, n), told[usize::from(n)]), (shown, rgb));
        }
    }

    /// A window of the editor's own has no terminal to leave a color to.
    #[test]
    fn ansi_colors_with_no_host_terminal_are_rgb() {
        let colors = TerminalColors::new();
        let mut t = theme(RESET, RESET);
        t.terminal_ansi_blue = Some(Color::LightBlue);
        colors.set_from_theme(&t, None);
        for (n, from) in [(1, 1), (4, 12)] {
            let (r, g, b) = ANSI_PALETTE[from];
            assert_eq!(drawn(&colors, n), Color::Rgb(r, g, b));
        }
    }

    /// Colors the workspace server says a pane is drawn in are this
    /// editor's, its terminal's own among them, only where they are the same.
    #[test]
    fn colors_said_back_are_the_editors_own() {
        let colors = TerminalColors::new();
        colors.set_from_theme(&theme(RESET, RESET), Some(&HostColors::default()));
        let own = colors.get();
        let mut said = PaneColors::default();
        said.ansi[1] = PaneAnsi::Rgb(9, 8, 7);
        let pane = said.matched_to(&own);
        assert_eq!(pane.drawn(CellColor::Ansi(ansi(1))), Color::Rgb(9, 8, 7));
        assert_eq!(pane.drawn(CellColor::Ansi(ansi(2))), Color::Indexed(2));
    }
}
