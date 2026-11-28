//! The colors a terminal pane is drawn in, for programs that ask.
//!
//! Programs pick a light or dark look by asking the terminal for its
//! foreground and background (`OSC 10 ; ?`, `OSC 11 ; ?`). The emulator
//! leaves the answer to its embedder, and the answer is the theme's: a pane
//! shows the theme's terminal colors, not the outer terminal's. One
//! [`TerminalColors`] per editor, shared by every terminal and kept current
//! by the frame (a theme change takes effect for the next question).

use std::sync::{Arc, Mutex};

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

/// The pane colors, shared editor-wide (an `Arc`).
#[derive(Debug, Clone, Default)]
pub struct TerminalColors(Arc<Mutex<PaneColors>>);

impl TerminalColors {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn get(&self) -> PaneColors {
        self.0.lock().map(|c| *c).unwrap_or_default()
    }

    pub fn set(&self, colors: PaneColors) {
        if let Ok(mut c) = self.0.lock() {
            *c = colors;
        }
    }

    /// The pane colors from a theme's terminal colors, falling back to its
    /// editor colors where those are the terminal's own default (`Reset`),
    /// and to [`PaneColors::default`] where neither is a concrete color.
    pub fn set_from_theme(
        &self,
        terminal_fg: ratatui::style::Color,
        terminal_bg: ratatui::style::Color,
        editor_fg: ratatui::style::Color,
        editor_bg: ratatui::style::Color,
    ) {
        let rgb = |c: ratatui::style::Color| match c {
            ratatui::style::Color::Rgb(r, g, b) => Some((r, g, b)),
            _ => None,
        };
        let default = PaneColors::default();
        self.set(PaneColors {
            foreground: rgb(terminal_fg)
                .or_else(|| rgb(editor_fg))
                .unwrap_or(default.foreground),
            background: rgb(terminal_bg)
                .or_else(|| rgb(editor_bg))
                .unwrap_or(default.background),
        });
    }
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
        );
        assert_eq!(
            colors.get(),
            PaneColors {
                foreground: (1, 2, 3),
                background: (9, 9, 9),
            }
        );
        colors.set_from_theme(Color::Reset, Color::Reset, Color::Reset, Color::Reset);
        assert_eq!(colors.get(), PaneColors::default());
    }
}
