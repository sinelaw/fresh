//! Terminal mode management
//!
//! This module handles enabling and disabling various terminal modes:
//! - Raw mode
//! - Alternate screen
//! - Mouse capture
//! - Keyboard enhancement flags
//! - Bracketed paste
//!
//! It provides a `TerminalModes` struct that tracks which modes were enabled
//! and can restore the terminal to its original state via the `undo()` method.
//!
//! The `sequences` submodule provides raw ANSI escape sequence constants
//! shared between direct mode (crossterm) and client/server mode (raw bytes).

use anyhow::Result;
use crossterm::{
    cursor::SetCursorStyle,
    event::{
        DisableBracketedPaste, DisableMouseCapture, EnableBracketedPaste, EnableMouseCapture,
        KeyboardEnhancementFlags, PopKeyboardEnhancementFlags, PushKeyboardEnhancementFlags,
    },
    terminal::{disable_raw_mode, enable_raw_mode, EnterAlternateScreen, LeaveAlternateScreen},
    ExecutableCommand,
};
use std::io::{stdout, Write};

/// The outer terminal, as far as its own handling of right-to-left text goes.
///
/// Fresh writes rows in visual order and puts the terminal in explicit bidi
/// mode (`sequences::BIDI_EXPLICIT`). A terminal with no bidi of its own, or
/// one that honours that mode (VTE), shows the rows as written. These do not:
///
/// - **mlterm** and **Konsole** reorder every row again and ignore BDSM; each
///   has its own switch, which Fresh sends while it holds the screen and
///   turns back on (the terminal's default) when it leaves.
/// - **kitty** does no reordering but shapes each run of right-to-left
///   letters right to left, so every word comes out mirrored. Nothing a
///   program sends turns that off: the user sets `force_ltr yes` in
///   `kitty.conf`. Fresh only notes it in the log.
///
/// Detected from the environment the terminal sets (`MLTERM`,
/// `KONSOLE_VERSION`, `KITTY_WINDOW_ID` / `TERM=xterm-kitty`), so not across
/// SSH (where the user sets the terminal's own option) nor inside a
/// multiplexer (which draws the screen itself; its outer terminal is not
/// Fresh's to switch).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum BidiTerminal {
    /// No special handling needed (or known).
    #[default]
    Plain,
    Mlterm,
    Konsole,
    Kitty,
}

impl BidiTerminal {
    /// The terminal the environment (`get` reads a variable) names.
    pub fn detect(get: impl Fn(&str) -> Option<String>) -> Self {
        let set = |name: &str| get(name).is_some_and(|v| !v.is_empty());
        if set("TMUX") || set("STY") || set("ZELLIJ") {
            Self::Plain
        } else if set("MLTERM") {
            Self::Mlterm
        } else if set("KONSOLE_VERSION") {
            Self::Konsole
        } else if set("KITTY_WINDOW_ID") || get("TERM").as_deref() == Some("xterm-kitty") {
            Self::Kitty
        } else {
            Self::Plain
        }
    }

    /// The terminal this process runs in.
    pub fn host() -> Self {
        Self::detect(|name| std::env::var(name).ok())
    }

    /// What stops the terminal reordering Fresh's rows.
    pub fn explicit(self) -> Vec<u8> {
        let extra: &[u8] = match self {
            Self::Mlterm => sequences::MLTERM_CTL_OFF,
            Self::Konsole => sequences::KONSOLE_BIDI_OFF,
            Self::Plain | Self::Kitty => b"",
        };
        [sequences::BIDI_EXPLICIT, extra].concat()
    }

    /// What hands the terminal its own bidi handling back.
    pub fn restore(self) -> Vec<u8> {
        let extra: &[u8] = match self {
            Self::Mlterm => sequences::MLTERM_CTL_ON,
            Self::Konsole => sequences::KONSOLE_BIDI_ON,
            Self::Plain | Self::Kitty => b"",
        };
        [sequences::BIDI_RESTORE, extra].concat()
    }

    /// A note for the log about what the terminal does to right-to-left
    /// text that Fresh cannot change, if anything.
    pub fn limitation(self) -> Option<&'static str> {
        match self {
            Self::Kitty => Some(
                "kitty shapes right-to-left words right to left on top of Fresh's \
                 reordering, mirroring them; set `force_ltr yes` in kitty.conf",
            ),
            _ => None,
        }
    }
}

/// Raw ANSI escape sequences for terminal mode control.
///
/// These constants are the canonical source of truth for terminal escape sequences
/// used by both direct mode (`TerminalModes`) and client/server mode
/// (`terminal_setup_sequences` / `terminal_teardown_sequences`).
pub mod sequences {
    // Alternate screen
    pub const ENTER_ALTERNATE_SCREEN: &[u8] = b"\x1b[?1049h";
    pub const LEAVE_ALTERNATE_SCREEN: &[u8] = b"\x1b[?1049l";

    // Mouse tracking (SGR format)
    pub const ENABLE_MOUSE_CLICK: &[u8] = b"\x1b[?1000h";
    pub const ENABLE_MOUSE_DRAG: &[u8] = b"\x1b[?1002h";
    pub const ENABLE_MOUSE_MOTION: &[u8] = b"\x1b[?1003h";
    pub const ENABLE_SGR_MOUSE: &[u8] = b"\x1b[?1006h";
    pub const DISABLE_MOUSE_CLICK: &[u8] = b"\x1b[?1000l";
    pub const DISABLE_MOUSE_DRAG: &[u8] = b"\x1b[?1002l";
    pub const DISABLE_MOUSE_MOTION: &[u8] = b"\x1b[?1003l";
    pub const DISABLE_SGR_MOUSE: &[u8] = b"\x1b[?1006l";

    // Focus events
    pub const ENABLE_FOCUS_EVENTS: &[u8] = b"\x1b[?1004h";
    pub const DISABLE_FOCUS_EVENTS: &[u8] = b"\x1b[?1004l";

    // Bidirectional text (terminal-wg BiDi recommendation). Fresh lays out
    // right-to-left and mixed text itself and writes cells in visual order,
    // so the terminal must not reorder them again: explicit mode
    // (ECMA-48 BDSM reset), a left-to-right screen paragraph (SCP 1), and no
    // arrow-key swapping in RTL paragraphs (Fresh decides what arrows do).
    // Terminals without bidi ignore all three. Restored on exit to the
    // recommendation's defaults: implicit mode, default direction, swapping on.
    pub const BIDI_EXPLICIT: &[u8] = b"\x1b[8l\x1b[1 k\x1b[?1243l";
    pub const BIDI_RESTORE: &[u8] = b"\x1b[8h\x1b[0 k\x1b[?1243h";

    // Terminals that reorder rows and ignore BDSM, told in their own words
    // (see `BidiTerminal`). mlterm: its OSC 5379 configuration protocol,
    // complex text layout (bidi and Indic shaping) off; on is its default.
    // Konsole: its OSC 50 profile command, the profile's
    // "Bi-Directional text rendering" off; on is its default.
    pub const MLTERM_CTL_OFF: &[u8] = b"\x1b]5379;use_ctl=false\x07";
    pub const MLTERM_CTL_ON: &[u8] = b"\x1b]5379;use_ctl=true\x07";
    pub const KONSOLE_BIDI_OFF: &[u8] = b"\x1b]50;BidiRenderingEnabled=false\x07";
    pub const KONSOLE_BIDI_ON: &[u8] = b"\x1b]50;BidiRenderingEnabled=true\x07";

    // Bracketed paste
    pub const ENABLE_BRACKETED_PASTE: &[u8] = b"\x1b[?2004h";
    pub const DISABLE_BRACKETED_PASTE: &[u8] = b"\x1b[?2004l";

    // The terminal's own colors, asked (OSC 10 / OSC 11 with `?`): a theme's
    // "Default" terminal colors are what it answers (`Event::Color`). A
    // terminal that does not know the question ignores it.
    pub const QUERY_COLORS: &[u8] = b"\x1b]10;?\x1b\\\x1b]11;?\x1b\\";

    // Cursor
    pub const SHOW_CURSOR: &[u8] = b"\x1b[?25h";
    pub const HIDE_CURSOR: &[u8] = b"\x1b[?25l";
    pub const RESET_CURSOR_STYLE: &[u8] = b"\x1b[0 q";

    // Attributes
    pub const RESET_ATTRIBUTES: &[u8] = b"\x1b[0m";

    // Kitty keyboard protocol: pop one entry off the current screen's stack.
    pub const POP_KEYBOARD_ENHANCEMENT: &[u8] = b"\x1b[<1u";

    /// Kitty keyboard protocol: push `flags` onto the current screen's
    /// stack — the bytes crossterm's `PushKeyboardEnhancementFlags` writes.
    pub fn push_keyboard_enhancement(flags: crossterm::event::KeyboardEnhancementFlags) -> Vec<u8> {
        format!("\x1b[>{}u", flags.bits()).into_bytes()
    }
}

/// Configuration for keyboard enhancement flags.
#[derive(Debug, Clone)]
pub struct KeyboardConfig {
    /// Enable CSI-u sequences for unambiguous escape code reading.
    pub disambiguate_escape_codes: bool,
    /// Enable key repeat and release events.
    pub report_event_types: bool,
    /// Enable alternate keycodes.
    pub report_alternate_keys: bool,
    /// Represent all keys as CSI-u escape codes.
    pub report_all_keys_as_escape_codes: bool,
}

impl Default for KeyboardConfig {
    fn default() -> Self {
        Self {
            disambiguate_escape_codes: true,
            report_event_types: false,
            report_alternate_keys: true,
            report_all_keys_as_escape_codes: false,
        }
    }
}

impl KeyboardConfig {
    /// The `editor.keyboard_*` settings of `editor`.
    pub fn from_editor_config(editor: &crate::config::EditorConfig) -> Self {
        Self {
            disambiguate_escape_codes: editor.keyboard_disambiguate_escape_codes,
            report_event_types: editor.keyboard_report_event_types,
            report_alternate_keys: editor.keyboard_report_alternate_keys,
            report_all_keys_as_escape_codes: editor.keyboard_report_all_keys_as_escape_codes,
        }
    }

    /// Build crossterm KeyboardEnhancementFlags from this config.
    pub fn to_flags(&self) -> KeyboardEnhancementFlags {
        let mut flags = KeyboardEnhancementFlags::empty();
        if self.disambiguate_escape_codes {
            flags |= KeyboardEnhancementFlags::DISAMBIGUATE_ESCAPE_CODES;
        }
        if self.report_event_types {
            flags |= KeyboardEnhancementFlags::REPORT_EVENT_TYPES;
        }
        if self.report_alternate_keys {
            flags |= KeyboardEnhancementFlags::REPORT_ALTERNATE_KEYS;
        }
        if self.report_all_keys_as_escape_codes {
            flags |= KeyboardEnhancementFlags::REPORT_ALL_KEYS_AS_ESCAPE_CODES;
        }
        flags
    }

    /// Returns true if any flags are enabled.
    pub fn any_enabled(&self) -> bool {
        self.disambiguate_escape_codes
            || self.report_event_types
            || self.report_alternate_keys
            || self.report_all_keys_as_escape_codes
    }
}

/// Tracks which terminal modes have been enabled and provides cleanup.
///
/// Use `TerminalModes::enable()` to set up the terminal, then call `undo()`
/// to restore the original state (e.g., on exit or panic).
#[derive(Debug, Default)]
pub struct TerminalModes {
    raw_mode: bool,
    alternate_screen: bool,
    mouse_capture: bool,
    keyboard_enhancement: bool,
    bracketed_paste: bool,
    stderr_redirected: bool,
}

impl TerminalModes {
    /// Create a new TerminalModes with nothing enabled.
    pub fn new() -> Self {
        Self::default()
    }

    /// Enable all terminal modes, checking support for each.
    ///
    /// The `keyboard_config` parameter controls which keyboard enhancement flags
    /// to enable. Pass `None` to use defaults, or `Some(config)` for custom flags.
    ///
    /// Returns Ok(Self) with tracked state of what was enabled.
    /// On error, automatically undoes any partially enabled modes.
    pub fn enable(keyboard_config: Option<&KeyboardConfig>) -> Result<Self> {
        let mut modes = Self::new();
        let keyboard_config = keyboard_config.cloned().unwrap_or_default();

        // Enable raw mode
        if let Err(e) = enable_raw_mode() {
            tracing::error!("Failed to enable raw mode: {}", e);
            return Err(e.into());
        }
        modes.raw_mode = true;
        tracing::debug!("Enabled raw mode");

        // Enable alternate screen BEFORE keyboard enhancement.
        // This is critical: the Kitty keyboard protocol specifies that main and
        // alternate screens maintain independent keyboard mode stacks. If we push
        // keyboard enhancement before entering alternate screen, it goes to the
        // main screen's stack. Then when we pop before leaving (in undo), we pop
        // from the alternate screen's stack, leaving the main screen corrupted.
        // See: https://sw.kovidgoyal.net/kitty/keyboard-protocol/
        if let Err(e) = stdout().execute(EnterAlternateScreen) {
            tracing::error!("Failed to enter alternate screen: {}", e);
            modes.undo();
            return Err(e.into());
        }
        modes.alternate_screen = true;
        tracing::debug!("Entered alternate screen");

        // Push keyboard enhancement flags (if any are configured).
        //
        // Must happen AFTER entering alternate screen so the flags land on
        // the alternate screen's stack, not the main screen's.
        //
        // We push optimistically — no detection probe. The kitty keyboard
        // protocol [1] is explicit that push/pop CSIs are silently ignored
        // by terminals that don't implement it, so an unconditional push
        // is safe; we still pop in `undo()` to leave the user's terminal
        // exactly as we found it.
        //
        // The detection probe `crossterm::supports_keyboard_enhancement`
        // exists, but at version 0.29 it has a 2-second timeout that
        // fires on every terminal answering the universal `\x1B[c`
        // (primary device attributes) query but not the kitty-specific
        // `\x1B[?u` query — i.e., gnome-terminal, konsole, xterm, Apple
        // Terminal, screen, tmux without kitty passthrough, etc. That's
        // a 2 s hang on every startup for those users, with no upside
        // (the editor still works fine without the enhancement).
        //
        // [1] https://sw.kovidgoyal.net/kitty/keyboard-protocol/
        if keyboard_config.any_enabled() {
            let flags = keyboard_config.to_flags();
            if let Err(e) = stdout().execute(PushKeyboardEnhancementFlags(flags)) {
                tracing::info!("Failed to push keyboard enhancement flags: {}", e);
                // Non-fatal, continue without it
            } else {
                modes.keyboard_enhancement = true;
                tracing::debug!(
                    "Pushed keyboard enhancement flags optimistically: {:?}",
                    flags
                );
            }
        } else {
            tracing::debug!("Keyboard enhancement disabled by config");
        }

        // Enable mouse capture.
        // On Windows, skip crossterm's EnableMouseCapture — it replaces the
        // entire console mode with ENABLE_MOUSE_INPUT (removing VT input mode)
        // and doesn't write VT tracking sequences. Mouse is handled by
        // win_vt_input::enable_vt_input() + enable_mouse_tracking() instead.
        #[cfg(not(windows))]
        {
            if let Err(e) = stdout().execute(EnableMouseCapture) {
                tracing::warn!("Failed to enable mouse capture: {}", e);
                // Non-fatal, continue without it
            } else {
                modes.mouse_capture = true;
                tracing::debug!("Enabled mouse capture");
            }
        }
        #[cfg(windows)]
        {
            modes.mouse_capture = true;
            tracing::debug!(
                "Skipped crossterm EnableMouseCapture on Windows (handled by win_vt_input)"
            );
        }

        // Bidi: the terminal shows cells as written (Fresh reorders itself).
        {
            let bidi = BidiTerminal::host();
            if let Some(note) = bidi.limitation() {
                tracing::info!("{}", note);
            }
            let mut out = stdout();
            if let Err(e) = out.write_all(&bidi.explicit()).and_then(|()| out.flush()) {
                tracing::debug!("Failed to put the terminal in explicit bidi mode: {}", e);
            }
        }

        // Enable bracketed paste
        if let Err(e) = stdout().execute(EnableBracketedPaste) {
            tracing::warn!("Failed to enable bracketed paste: {}", e);
            // Non-fatal, continue without it
        } else {
            modes.bracketed_paste = true;
            tracing::debug!("Enabled bracketed paste mode");
        }

        // Ask the terminal its own colors, and how it draws images where its
        // environment leaves that open: the answers come with the input.
        {
            let mut out = stdout();
            let graphics: &[u8] =
                if crate::services::terminal::GraphicsBackend::worth_asking(|name| {
                    std::env::var(name).ok()
                }) {
                    crate::services::terminal::GRAPHICS_QUERY
                } else {
                    b""
                };
            if let Err(e) = out
                .write_all(sequences::QUERY_COLORS)
                .and_then(|()| out.write_all(graphics))
                .and_then(|()| out.flush())
            {
                tracing::debug!("Failed to ask the terminal its colors: {}", e);
            }
        }

        // Keep anything written to fd 2 from painting over the frame (#3662).
        modes.stderr_redirected = super::stderr_redirect::redirect_to_log();

        Ok(modes)
    }

    /// Restore terminal to original state by disabling all enabled modes.
    ///
    /// This is safe to call multiple times - it tracks what was enabled
    /// and only disables those modes.
    #[allow(clippy::let_underscore_must_use)]
    pub fn undo(&mut self) {
        // Give stderr back first, so whatever is printed after teardown
        // reaches the user's terminal.
        if self.stderr_redirected {
            super::stderr_redirect::restore();
            self.stderr_redirected = false;
        }

        // Best-effort terminal teardown — if stdout is broken, we can't recover.
        // Disable mouse capture
        // On Windows, skip crossterm's DisableMouseCapture (same reason as enable).
        // Mouse cleanup is handled by win_vt_input::disable_mouse_tracking() +
        // restore_console_mode() in the event loop.
        if self.mouse_capture {
            #[cfg(not(windows))]
            let _ = stdout().execute(DisableMouseCapture);
            self.mouse_capture = false;
            tracing::debug!("Disabled mouse capture");
        }

        // Bidi: hand the terminal back its own bidi handling.
        {
            let mut out = stdout();
            if let Err(e) = out
                .write_all(&BidiTerminal::host().restore())
                .and_then(|()| out.flush())
            {
                tracing::debug!("Failed to restore the terminal's bidi mode: {}", e);
            }
        }

        // Disable bracketed paste
        if self.bracketed_paste {
            let _ = stdout().execute(DisableBracketedPaste);
            self.bracketed_paste = false;
            tracing::debug!("Disabled bracketed paste");
        }

        // Reset cursor style to default. Not the cursor *colour*: the editor
        // never sets one, so there is nothing of ours to put back and a colour
        // the user's shell set is theirs to keep.
        let _ = stdout().execute(SetCursorStyle::DefaultUserShape);

        // Pop keyboard enhancement flags
        if self.keyboard_enhancement {
            let _ = stdout().execute(PopKeyboardEnhancementFlags);
            self.keyboard_enhancement = false;
            tracing::debug!("Popped keyboard enhancement flags");
        }

        // Disable raw mode (before leaving alternate screen for cleaner output)
        if self.raw_mode {
            let _ = disable_raw_mode();
            self.raw_mode = false;
            tracing::debug!("Disabled raw mode");
        }

        // Leave alternate screen last
        if self.alternate_screen {
            let _ = stdout().execute(LeaveAlternateScreen);
            self.alternate_screen = false;
            tracing::debug!("Left alternate screen");
        }

        // Flush stdout to ensure all escape sequences are sent
        let _ = stdout().flush();
    }

    /// Returns true if mouse capture is enabled.
    pub fn mouse_capture_enabled(&self) -> bool {
        self.mouse_capture
    }
}

impl Drop for TerminalModes {
    fn drop(&mut self) {
        self.undo();
    }
}

/// Suspend the editor process with SIGTSTP and restore terminal modes on resume.
///
/// Tears the terminal back down to a normal cooked-mode shell, raises SIGTSTP
/// so the shell regains control (the user can then `fg` to resume), and on
/// resume re-enables the same set of modes we started with.
///
/// The caller is responsible for requesting a full redraw after this returns —
/// the screen has been wiped and repainted by the shell.
#[cfg(unix)]
pub fn suspend_and_resume(
    terminal_modes: &mut TerminalModes,
    keyboard_config: Option<&KeyboardConfig>,
) -> Result<()> {
    use nix::sys::signal::{raise, Signal};

    terminal_modes.undo();

    // Block until the shell sends SIGCONT (typically via `fg`).
    raise(Signal::SIGTSTP)?;

    // Re-enable everything we tore down. If enable() fails we drop the
    // old (empty) TerminalModes and return the error — the caller can
    // surface it and still keep running in a degraded state.
    let restored = TerminalModes::enable(keyboard_config)?;
    *terminal_modes = restored;
    Ok(())
}

/// Unconditionally restore terminal state without tracking.
///
/// This is intended for use in panic hooks where we don't have access
/// to the TerminalModes instance. It attempts to disable all modes
/// regardless of whether they were actually enabled.
#[allow(clippy::let_underscore_must_use)]
pub fn emergency_cleanup() {
    // Give stderr back first: the panic message printed after this hook
    // must reach the user's terminal, not the log.
    super::stderr_redirect::restore();

    // Best-effort emergency terminal restore — if stdout is broken, we can't recover.
    // Disable mouse capture
    let _ = stdout().execute(DisableMouseCapture);

    // Hand the terminal back its own bidi handling.
    let _ = stdout().write_all(&BidiTerminal::host().restore());

    // Disable bracketed paste
    let _ = stdout().execute(DisableBracketedPaste);

    // Reset cursor style to default (never the colour — see `restore`).
    let _ = stdout().execute(SetCursorStyle::DefaultUserShape);

    // Pop keyboard enhancement flags
    let _ = stdout().execute(PopKeyboardEnhancementFlags);

    // Stop win32-input-mode key reports, or the shell would receive them raw.
    #[cfg(windows)]
    let _ = fresh_winterm::disable_win32_input_mode();

    // Disable raw mode
    let _ = disable_raw_mode();

    // Leave alternate screen
    let _ = stdout().execute(LeaveAlternateScreen);

    // Flush stdout
    let _ = stdout().flush();
}

#[cfg(test)]
mod tests {
    use super::{sequences, BidiTerminal};

    fn env<'a>(vars: &'a [(&'a str, &'a str)]) -> impl Fn(&str) -> Option<String> + 'a {
        move |name| {
            vars.iter()
                .find(|(n, _)| *n == name)
                .map(|(_, v)| v.to_string())
        }
    }

    fn contains(haystack: &[u8], needle: &[u8]) -> bool {
        haystack.windows(needle.len()).any(|w| w == needle)
    }

    #[test]
    fn detects_terminals_that_reorder_by_their_environment() {
        assert_eq!(
            BidiTerminal::detect(env(&[("MLTERM", "3.9.3")])),
            BidiTerminal::Mlterm
        );
        assert_eq!(
            BidiTerminal::detect(env(&[("KONSOLE_VERSION", "230805")])),
            BidiTerminal::Konsole
        );
        assert_eq!(
            BidiTerminal::detect(env(&[("TERM", "xterm-kitty")])),
            BidiTerminal::Kitty
        );
        assert_eq!(
            BidiTerminal::detect(env(&[("KITTY_WINDOW_ID", "1")])),
            BidiTerminal::Kitty
        );
        assert_eq!(
            BidiTerminal::detect(env(&[("TERM", "xterm-256color")])),
            BidiTerminal::Plain
        );
        // An empty variable says nothing.
        assert_eq!(
            BidiTerminal::detect(env(&[("MLTERM", "")])),
            BidiTerminal::Plain
        );
    }

    /// Inside a multiplexer the variables are the outer terminal's, but the
    /// multiplexer draws the screen: nothing it would not pass on is sent.
    #[test]
    fn a_multiplexer_hides_the_outer_terminal() {
        for mux in ["TMUX", "STY", "ZELLIJ"] {
            assert_eq!(
                BidiTerminal::detect(env(&[(mux, "x"), ("KONSOLE_VERSION", "230805")])),
                BidiTerminal::Plain
            );
        }
    }

    #[test]
    fn each_terminal_gets_its_own_switch_and_has_it_undone() {
        for t in [
            BidiTerminal::Plain,
            BidiTerminal::Kitty,
            BidiTerminal::Mlterm,
            BidiTerminal::Konsole,
        ] {
            assert!(t.explicit().starts_with(sequences::BIDI_EXPLICIT));
            assert!(t.restore().starts_with(sequences::BIDI_RESTORE));
        }
        let m = BidiTerminal::Mlterm;
        assert!(contains(&m.explicit(), sequences::MLTERM_CTL_OFF));
        assert!(contains(&m.restore(), sequences::MLTERM_CTL_ON));
        let k = BidiTerminal::Konsole;
        assert!(contains(&k.explicit(), sequences::KONSOLE_BIDI_OFF));
        assert!(contains(&k.restore(), sequences::KONSOLE_BIDI_ON));
        // Konsole's OSC 50 is xterm's font change: nobody else gets it.
        for t in [
            BidiTerminal::Plain,
            BidiTerminal::Kitty,
            BidiTerminal::Mlterm,
        ] {
            assert!(!contains(&t.explicit(), b"\x1b]50;"));
            assert!(!contains(&t.restore(), b"\x1b]50;"));
        }
        assert_eq!(BidiTerminal::Plain.explicit(), sequences::BIDI_EXPLICIT);
        assert!(BidiTerminal::Kitty.limitation().is_some());
        assert!(BidiTerminal::Plain.limitation().is_none());
    }
}
