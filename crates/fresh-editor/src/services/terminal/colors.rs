//! The colors a terminal pane is drawn in, for programs that ask.
//!
//! Programs pick a light or dark look by asking the terminal for its
//! foreground and background (`OSC 10 ; ?`, `OSC 11 ; ?`). The emulator
//! leaves the answer to its embedder, and the answer is the theme's: a pane
//! shows the theme's terminal colors, not the outer terminal's. One
//! [`TerminalColors`] per editor, shared by every terminal and kept current
//! by the frame (a theme change takes effect for the next question).

use std::sync::{Arc, Mutex};

/// The 16 ANSI colors a pane is drawn in (black, red, green, yellow, blue,
/// magenta, cyan, white, then their bright forms), and what a program that
/// asks one (`OSC 4 ; n ; ?`) is told. Every client draws them as these RGB
/// values, whatever terminal the client itself runs in, so the answer is
/// what shows.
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

/// A terminal pane's foreground and background, as RGB.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PaneColors {
    pub foreground: (u8, u8, u8),
    pub background: (u8, u8, u8),
}

impl Default for PaneColors {
    /// Light text on black, until a theme says otherwise.
    fn default() -> Self {
        Self {
            foreground: (229, 229, 229),
            background: (0, 0, 0),
        }
    }
}

impl PaneColors {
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

    /// The pane colors from a theme's terminal colors. Where those are the
    /// terminal's own default (`Reset`), they are `host`'s (the colors of
    /// the terminal the editor runs in, where it said them: what `Reset`
    /// shows), else the theme's editor colors, else
    /// [`PaneColors::default`]. Whether they changed.
    pub fn set_from_theme(
        &self,
        terminal_fg: ratatui::style::Color,
        terminal_bg: ratatui::style::Color,
        editor_fg: ratatui::style::Color,
        editor_bg: ratatui::style::Color,
        host: HostColors,
    ) -> bool {
        let rgb = |c: ratatui::style::Color| match c {
            ratatui::style::Color::Rgb(r, g, b) => Some((r, g, b)),
            _ => None,
        };
        let default = PaneColors::default();
        self.set(PaneColors {
            foreground: rgb(terminal_fg)
                .or(host.foreground)
                .or_else(|| rgb(editor_fg))
                .unwrap_or(default.foreground),
            background: rgb(terminal_bg)
                .or(host.background)
                .or_else(|| rgb(editor_bg))
                .unwrap_or(default.background),
        })
    }
}

/// The colors of the terminal the editor itself runs in, as it answered
/// the editor's questions (`OSC 10 ; ?`, `OSC 11 ; ?`): what a theme's
/// "Default" color is on screen. `None` where it has not answered (it may
/// never: not every terminal does).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct HostColors {
    pub foreground: Option<(u8, u8, u8)>,
    pub background: Option<(u8, u8, u8)>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use ratatui::style::Color;

    #[test]
    fn theme_colors_fall_back_to_the_editor_then_the_default() {
        let colors = TerminalColors::new();
        colors.set_from_theme(
            Color::Rgb(1, 2, 3),
            Color::Reset,
            Color::Reset,
            Color::Rgb(9, 9, 9),
            HostColors::default(),
        );
        assert_eq!(
            colors.get(),
            PaneColors {
                foreground: (1, 2, 3),
                background: (9, 9, 9),
            }
        );
        let none = HostColors::default();
        colors.set_from_theme(Color::Reset, Color::Reset, Color::Reset, Color::Reset, none);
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
        };
        let changed = colors.set_from_theme(
            Color::Reset,
            Color::Reset,
            Color::Rgb(255, 255, 255),
            Color::Rgb(0, 0, 0),
            host,
        );
        assert!(changed);
        assert_eq!(
            colors.get(),
            PaneColors {
                foreground: (10, 20, 30),
                background: (250, 250, 240),
            }
        );
        assert!(!colors.get().is_dark());
        assert!(
            !colors.set_from_theme(
                Color::Reset,
                Color::Reset,
                Color::Rgb(255, 255, 255),
                Color::Rgb(0, 0, 0),
                host
            ),
            "the same colors again are no change"
        );
    }
}
