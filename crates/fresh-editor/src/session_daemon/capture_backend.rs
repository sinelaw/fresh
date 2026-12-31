//! Capturing backend for ratatui
//!
//! Instead of writing to a terminal, this backend captures all output
//! to a buffer that can be sent to clients.

use ratatui::backend::{Backend, ClearType, WindowSize};
use ratatui::buffer::Cell;
use ratatui::layout::{Position, Size};
use ratatui::style::{Color, Modifier};
use std::io::{self, Write};

/// A backend that captures output to a buffer
pub struct CaptureBackend {
    /// Buffer holding the captured ANSI output
    buffer: Vec<u8>,
    /// Current terminal size
    size: Size,
    /// Current cursor position
    cursor: Position,
    /// Whether cursor is visible
    cursor_visible: bool,
    /// Current style state for diff optimization
    current_fg: Color,
    current_bg: Color,
    current_underline: Color,
    current_modifiers: Modifier,
}

impl CaptureBackend {
    /// Create a new capture backend with the given size
    pub fn new(cols: u16, rows: u16) -> Self {
        Self {
            buffer: Vec::with_capacity(16 * 1024), // 16KB initial capacity
            size: Size::new(cols, rows),
            cursor: Position::new(0, 0),
            cursor_visible: true,
            current_fg: Color::Reset,
            current_bg: Color::Reset,
            current_underline: Color::Reset,
            current_modifiers: Modifier::empty(),
        }
    }

    /// Take the captured output buffer, leaving an empty buffer
    pub fn take_buffer(&mut self) -> Vec<u8> {
        std::mem::take(&mut self.buffer)
    }

    /// Clear the buffer without returning it
    #[cfg(test)]
    pub fn clear_buffer(&mut self) {
        self.buffer.clear();
    }

    /// Resize the backend
    pub fn resize(&mut self, cols: u16, rows: u16) {
        self.size = Size::new(cols, rows);
    }

    /// Reset style state to force full output on next draw
    /// Call this when a new client connects to ensure they get a complete frame
    pub fn reset_style_state(&mut self) {
        self.emit_style_reset();
    }

    /// Return the client terminal to default colors/attributes and forget the
    /// tracked style.
    ///
    /// The tracked fields describe what the *client* terminal is currently
    /// showing, so they may never be cleared without telling the client: doing
    /// so leaves the two out of sync, and the diffing in `write_style` then
    /// skips the SGR that would have repainted a cell.
    ///
    /// This matters most around erase operations. `ED`/`EL` fill the erased
    /// cells with the currently active background (background-color-erase), so
    /// an erase issued while, say, the status bar's background is still active
    /// paints the whole screen in that color (issue #2723).
    fn emit_style_reset(&mut self) {
        self.buffer
            .extend_from_slice(crate::services::terminal_modes::sequences::RESET_ATTRIBUTES);
        self.current_fg = Color::Reset;
        self.current_bg = Color::Reset;
        self.current_underline = Color::Reset;
        self.current_modifiers = Modifier::empty();
    }

    /// Write ANSI escape sequence to move cursor
    fn write_cursor_position(&mut self, x: u16, y: u16) {
        // CSI row ; col H (1-based)
        write!(self.buffer, "\x1b[{};{}H", y + 1, x + 1).unwrap();
        self.cursor = Position::new(x, y);
    }

    /// Write ANSI escape sequence for style
    fn write_style(&mut self, cell: &Cell) {
        let mut needs_reset = false;
        let mut sgr_params = Vec::new();

        // Check if we need to reset
        if cell.modifier != self.current_modifiers {
            // Check for removed modifiers that require reset
            let removed = self.current_modifiers - cell.modifier;
            if !removed.is_empty() {
                needs_reset = true;
            }
        }

        if needs_reset {
            sgr_params.push(0);
            self.current_fg = Color::Reset;
            self.current_bg = Color::Reset;
            self.current_underline = Color::Reset;
            self.current_modifiers = Modifier::empty();
        }

        // Add modifiers
        if cell.modifier.contains(Modifier::BOLD)
            && !self.current_modifiers.contains(Modifier::BOLD)
        {
            sgr_params.push(1);
        }
        if cell.modifier.contains(Modifier::DIM) && !self.current_modifiers.contains(Modifier::DIM)
        {
            sgr_params.push(2);
        }
        if cell.modifier.contains(Modifier::ITALIC)
            && !self.current_modifiers.contains(Modifier::ITALIC)
        {
            sgr_params.push(3);
        }
        if cell.modifier.contains(Modifier::UNDERLINED)
            && !self.current_modifiers.contains(Modifier::UNDERLINED)
        {
            sgr_params.push(4);
        }
        if cell.modifier.contains(Modifier::SLOW_BLINK)
            && !self.current_modifiers.contains(Modifier::SLOW_BLINK)
        {
            sgr_params.push(5);
        }
        if cell.modifier.contains(Modifier::RAPID_BLINK)
            && !self.current_modifiers.contains(Modifier::RAPID_BLINK)
        {
            sgr_params.push(6);
        }
        if cell.modifier.contains(Modifier::REVERSED)
            && !self.current_modifiers.contains(Modifier::REVERSED)
        {
            sgr_params.push(7);
        }
        if cell.modifier.contains(Modifier::HIDDEN)
            && !self.current_modifiers.contains(Modifier::HIDDEN)
        {
            sgr_params.push(8);
        }
        if cell.modifier.contains(Modifier::CROSSED_OUT)
            && !self.current_modifiers.contains(Modifier::CROSSED_OUT)
        {
            sgr_params.push(9);
        }

        // Foreground color
        if cell.fg != self.current_fg {
            self.write_color_params(&mut sgr_params, cell.fg, true);
        }

        // Background color
        if cell.bg != self.current_bg {
            self.write_color_params(&mut sgr_params, cell.bg, false);
        }

        // Underline color (SGR 58/59). Besides styling, a kitty graphics
        // placeholder cell names its placement with it.
        if cell.underline_color != self.current_underline {
            match cell.underline_color {
                Color::Reset => sgr_params.push(59),
                Color::Rgb(r, g, b) => sgr_params.extend([58, 2, r, g, b]),
                Color::Indexed(i) => sgr_params.extend([58, 5, i]),
                // Named colors have no SGR 58 form of their own.
                _ => sgr_params.push(59),
            }
        }

        // Write SGR sequence if needed
        if !sgr_params.is_empty() {
            self.buffer.extend_from_slice(b"\x1b[");
            for (i, param) in sgr_params.iter().enumerate() {
                if i > 0 {
                    self.buffer.push(b';');
                }
                write!(self.buffer, "{}", param).unwrap();
            }
            self.buffer.push(b'm');
        }

        self.current_fg = cell.fg;
        self.current_bg = cell.bg;
        self.current_underline = cell.underline_color;
        self.current_modifiers = cell.modifier;
    }

    /// Add color parameters to SGR sequence
    fn write_color_params(&self, params: &mut Vec<u8>, color: Color, foreground: bool) {
        let base = if foreground { 30 } else { 40 };

        match color {
            Color::Reset => params.push(if foreground { 39 } else { 49 }),
            Color::Black => params.push(base),
            Color::Red => params.push(base + 1),
            Color::Green => params.push(base + 2),
            Color::Yellow => params.push(base + 3),
            Color::Blue => params.push(base + 4),
            Color::Magenta => params.push(base + 5),
            Color::Cyan => params.push(base + 6),
            Color::Gray => params.push(base + 7),
            Color::DarkGray => params.push(base + 60),
            Color::LightRed => params.push(base + 61),
            Color::LightGreen => params.push(base + 62),
            Color::LightYellow => params.push(base + 63),
            Color::LightBlue => params.push(base + 64),
            Color::LightMagenta => params.push(base + 65),
            Color::LightCyan => params.push(base + 66),
            Color::White => params.push(base + 67),
            Color::Indexed(i) => {
                params.push(if foreground { 38 } else { 48 });
                params.push(5);
                params.push(i);
            }
            Color::Rgb(r, g, b) => {
                params.push(if foreground { 38 } else { 48 });
                params.push(2);
                params.push(r);
                params.push(g);
                params.push(b);
            }
        }
    }
}

impl Backend for CaptureBackend {
    type Error = io::Error;

    fn draw<'a, I>(&mut self, content: I) -> io::Result<()>
    where
        I: Iterator<Item = (u16, u16, &'a Cell)>,
    {
        let mut last_pos: Option<(u16, u16)> = None;
        let mut wrote_any = false;

        for (x, y, cell) in content {
            // Move cursor if not at expected position
            let needs_move = match last_pos {
                None => true,
                Some((lx, ly)) => {
                    // Check if this is the next position
                    !(ly == y && lx + 1 == x)
                }
            };

            if needs_move {
                self.write_cursor_position(x, y);
            }

            // Write style changes
            self.write_style(cell);

            // Write the character
            let symbol = cell.symbol();
            self.buffer.extend_from_slice(symbol.as_bytes());

            last_pos = Some((x, y));
            wrote_any = true;
        }

        // Leave the client terminal at default colors/attributes between
        // frames, the way ratatui's own `CrosstermBackend` does. Otherwise the
        // last cell's style stays active on the client, and whatever the next
        // frame starts with — an erase in particular — inherits it.
        //
        // Skipped when the frame changed nothing: ratatui only hands us the
        // cells that differ, and an unchanged frame must stay byte-empty so
        // the server can skip the broadcast entirely.
        if wrote_any {
            self.emit_style_reset();
        }

        Ok(())
    }

    fn hide_cursor(&mut self) -> io::Result<()> {
        // Always emit hide cursor - don't optimize based on state
        // This ensures client terminal always gets the correct state
        self.buffer.extend_from_slice(b"\x1b[?25l");
        self.cursor_visible = false;
        Ok(())
    }

    fn show_cursor(&mut self) -> io::Result<()> {
        // Always emit show cursor for hardware cursor visibility
        self.buffer.extend_from_slice(b"\x1b[?25h");
        self.cursor_visible = true;
        Ok(())
    }

    fn get_cursor_position(&mut self) -> io::Result<Position> {
        Ok(self.cursor)
    }

    fn set_cursor_position<P: Into<Position>>(&mut self, position: P) -> io::Result<()> {
        let pos = position.into();
        self.write_cursor_position(pos.x, pos.y);
        Ok(())
    }

    fn clear(&mut self) -> io::Result<()> {
        // The erase inherits the active background, so drop back to the
        // default one first.
        self.emit_style_reset();
        // Clear entire screen
        self.buffer.extend_from_slice(b"\x1b[2J");
        // Move cursor to home
        self.buffer.extend_from_slice(b"\x1b[H");
        self.cursor = Position::new(0, 0);
        Ok(())
    }

    fn clear_region(&mut self, clear_type: ClearType) -> io::Result<()> {
        // Every erase below fills with the active background, so drop back to
        // the default one first. `Terminal::clear()` — and therefore the
        // autoresize path — reaches the erase through here, not `clear()`.
        self.emit_style_reset();
        match clear_type {
            ClearType::All => {
                self.buffer.extend_from_slice(b"\x1b[2J");
            }
            ClearType::AfterCursor => {
                self.buffer.extend_from_slice(b"\x1b[J");
            }
            ClearType::BeforeCursor => {
                self.buffer.extend_from_slice(b"\x1b[1J");
            }
            ClearType::CurrentLine => {
                self.buffer.extend_from_slice(b"\x1b[2K");
            }
            ClearType::UntilNewLine => {
                self.buffer.extend_from_slice(b"\x1b[K");
            }
        }
        Ok(())
    }

    fn append_lines(&mut self, n: u16) -> io::Result<()> {
        // Scroll up by n lines
        for _ in 0..n {
            self.buffer.extend_from_slice(b"\x1b[S");
        }
        Ok(())
    }

    fn size(&self) -> io::Result<Size> {
        Ok(self.size)
    }

    fn window_size(&mut self) -> io::Result<WindowSize> {
        // We don't know pixel size, return a reasonable default
        Ok(WindowSize {
            columns_rows: self.size,
            pixels: Size::new(self.size.width * 8, self.size.height * 16),
        })
    }

    fn flush(&mut self) -> io::Result<()> {
        // Nothing to flush - we're just capturing
        Ok(())
    }
}

/// Generate terminal setup sequences
///
/// Uses shared constants from `terminal_modes::sequences` to stay in sync
/// with the direct-mode terminal setup in `TerminalModes::enable()`.
///
/// When `mouse_hover_enabled` is false on Windows, mode 1003 (all motion) is
/// omitted and only mode 1002 (cell motion) is enabled, reducing event volume
/// and avoiding input corruption. On non-Windows platforms the parameter is
/// ignored and full mouse tracking is always enabled.
///
/// The keyboard enhancement flags `keyboard` enables are pushed as in direct
/// mode, so an attached client's terminal reports Super and the other
/// modifiers legacy encoding can't carry (#3618). Not on Windows, where direct
/// mode pushes none either (crossterm refuses to): the client asks for
/// win32-input-mode, which carries Shift, Ctrl and Alt on every key, and a
/// terminal that honours both may encode keys the kitty way and lose some
/// (WezTerm drops a single character committed by an IME).
pub fn terminal_setup_sequences(
    mouse_hover_enabled: bool,
    keyboard: &crate::services::terminal_modes::KeyboardConfig,
    bidi: crate::services::terminal_modes::BidiSetup,
) -> Vec<u8> {
    use crate::services::terminal_modes::sequences as seq;

    let mut buf = Vec::new();

    // Enter alternate screen
    buf.extend_from_slice(seq::ENTER_ALTERNATE_SCREEN);
    // Push keyboard enhancement flags, after entering the alternate screen:
    // the kitty protocol keeps a separate stack per screen, so this push must
    // land on the alternate one (see `TerminalModes::enable`).
    if cfg!(not(windows)) && keyboard.any_enabled() {
        buf.extend_from_slice(&seq::push_keyboard_enhancement(keyboard.to_flags()));
    }
    // Enable mouse tracking (SGR format)
    buf.extend_from_slice(seq::ENABLE_MOUSE_CLICK);
    buf.extend_from_slice(seq::ENABLE_MOUSE_DRAG);
    // On Windows, only enable all-motion tracking (mode 1003) when hover is
    // enabled. Mode 1003 generates extreme event volume that can cause input
    // corruption on Windows. On other platforms, always enable it.
    if cfg!(windows) {
        if mouse_hover_enabled {
            buf.extend_from_slice(seq::ENABLE_MOUSE_MOTION);
        }
    } else {
        buf.extend_from_slice(seq::ENABLE_MOUSE_MOTION);
    }
    buf.extend_from_slice(seq::ENABLE_SGR_MOUSE);
    // Enable focus events
    buf.extend_from_slice(seq::ENABLE_FOCUS_EVENTS);
    // Bidi: the terminal shows cells as written where Fresh reorders them
    buf.extend_from_slice(&bidi.enter());
    // Enable bracketed paste
    buf.extend_from_slice(seq::ENABLE_BRACKETED_PASTE);
    // Ask the client's terminal its colors and its name (its answers come
    // with its input)
    buf.extend_from_slice(seq::QUERY_COLORS);
    buf.extend_from_slice(seq::QUERY_TERMINAL_VERSION);
    // Hide cursor initially
    buf.extend_from_slice(seq::HIDE_CURSOR);

    buf
}

/// Generate terminal teardown sequences
///
/// Uses shared constants from `terminal_modes::sequences` to stay in sync
/// with the cleanup in `TerminalModes::undo()` and `emergency_cleanup()`.
pub fn terminal_teardown_sequences(bidi: crate::services::terminal_modes::BidiSetup) -> Vec<u8> {
    use crate::services::terminal_modes::sequences as seq;

    let mut buf = Vec::new();

    // Show cursor
    buf.extend_from_slice(seq::SHOW_CURSOR);
    // Reset cursor style to default
    buf.extend_from_slice(seq::RESET_CURSOR_STYLE);
    // Hand the terminal back its own bidi handling
    buf.extend_from_slice(&bidi.leave());
    // Disable bracketed paste
    buf.extend_from_slice(seq::DISABLE_BRACKETED_PASTE);
    // Disable focus events
    buf.extend_from_slice(seq::DISABLE_FOCUS_EVENTS);
    // Disable mouse tracking
    buf.extend_from_slice(seq::DISABLE_SGR_MOUSE);
    buf.extend_from_slice(seq::DISABLE_MOUSE_MOTION);
    buf.extend_from_slice(seq::DISABLE_MOUSE_DRAG);
    buf.extend_from_slice(seq::DISABLE_MOUSE_CLICK);
    // Reset attributes
    buf.extend_from_slice(seq::RESET_ATTRIBUTES);
    // Pop the keyboard enhancement flags the setup pushed, while still on the
    // alternate screen whose stack holds them. With nothing pushed, the pop
    // leaves the flags at their default.
    if cfg!(not(windows)) {
        buf.extend_from_slice(seq::POP_KEYBOARD_ENHANCEMENT);
    }
    // Leave alternate screen
    buf.extend_from_slice(seq::LEAVE_ALTERNATE_SCREEN);

    buf
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::BidiReordering;
    use crate::services::terminal_modes::{BidiSetup, BidiTerminal, KeyboardConfig};
    use ratatui::buffer::Buffer;
    use ratatui::style::Style;

    /// Fresh reorders, switching off `terminal`'s own reordering.
    fn auto(terminal: BidiTerminal) -> BidiSetup {
        BidiSetup {
            reordering: BidiReordering::Auto,
            terminal,
        }
    }

    #[test]
    fn test_size_tracks_dimensions() {
        let mut backend = CaptureBackend::new(80, 24);
        assert_eq!(backend.size().unwrap(), Size::new(80, 24));

        backend.resize(120, 40);
        assert_eq!(backend.size().unwrap(), Size::new(120, 40));
    }

    #[test]
    fn test_clear_emits_ansi_clear_sequence() {
        let mut backend = CaptureBackend::new(80, 24);
        backend.clear().unwrap();

        let output = backend.take_buffer();
        // SGR reset first, so the erase does not fill with a stale background
        // (issue #2723), then ED (Erase Display): CSI 2 J
        assert!(output.starts_with(b"\x1b[0m\x1b[2J"));
    }

    #[test]
    fn test_draw_outputs_cell_content() {
        let mut backend = CaptureBackend::new(80, 24);

        let mut buffer = Buffer::empty(ratatui::layout::Rect::new(0, 0, 5, 1));
        buffer.set_string(0, 0, "Hello", Style::default());

        let area = buffer.area;
        backend
            .draw(buffer.content.iter().enumerate().map(|(i, cell)| {
                let x = (i as u16) % area.width;
                let y = (i as u16) / area.width;
                (x + area.x, y + area.y, cell)
            }))
            .unwrap();

        let buf = backend.take_buffer();
        let output = String::from_utf8_lossy(&buf);
        assert!(output.contains("Hello"));
    }

    #[test]
    fn test_cursor_visibility_emits_correct_sequences() {
        let mut backend = CaptureBackend::new(80, 24);

        backend.hide_cursor().unwrap();
        let output = backend.take_buffer();
        assert_eq!(output, b"\x1b[?25l"); // DECTCEM hide

        backend.show_cursor().unwrap();
        let output = backend.take_buffer();
        assert_eq!(output, b"\x1b[?25h"); // DECTCEM show
    }

    #[test]
    fn test_cursor_visibility_always_emits_hide() {
        let mut backend = CaptureBackend::new(80, 24);

        backend.hide_cursor().unwrap();
        backend.clear_buffer();

        // Second hide should still emit (no optimization - ensures client sync)
        backend.hide_cursor().unwrap();
        assert_eq!(backend.take_buffer(), b"\x1b[?25l");
    }

    #[test]
    fn test_take_buffer_clears_internal_buffer() {
        let mut backend = CaptureBackend::new(80, 24);
        backend.clear().unwrap();

        let first = backend.take_buffer();
        assert!(!first.is_empty());

        let second = backend.take_buffer();
        assert!(second.is_empty());
    }

    #[test]
    fn test_setup_sequences_enable_features() {
        let setup =
            terminal_setup_sequences(true, &KeyboardConfig::default(), auto(BidiTerminal::Plain));
        let setup_str = String::from_utf8_lossy(&setup);

        // Alternate screen
        assert!(setup_str.contains("\x1b[?1049h"));
        // Mouse tracking
        assert!(setup_str.contains("\x1b[?1000h"));
        // Focus events
        assert!(setup_str.contains("\x1b[?1004h"));
        // The terminal's colors, asked
        assert!(setup_str.contains("\x1b]10;?\x1b\\\x1b]11;?\x1b\\"));
        // And its name (XTVERSION), which comes over SSH too
        assert!(setup_str.contains("\x1b[>q"));
    }

    /// `editor.bidi_reordering`: `editor` sends only the standard request
    /// even to Konsole; `terminal` sends nothing either way, leaving the
    /// terminal's own reordering on.
    #[test]
    fn test_setup_follows_the_bidi_reordering_setting() {
        let konsole = |reordering| BidiSetup {
            reordering,
            terminal: BidiTerminal::Konsole,
        };
        let setup = |b| {
            String::from_utf8(terminal_setup_sequences(
                true,
                &KeyboardConfig::default(),
                b,
            ))
            .unwrap()
        };
        let teardown = |b| String::from_utf8(terminal_teardown_sequences(b)).unwrap();

        let editor = setup(konsole(BidiReordering::Editor));
        assert!(editor.contains("\x1b[8l"));
        assert!(!editor.contains("\x1b]50;"));
        assert!(teardown(konsole(BidiReordering::Editor)).contains("\x1b[8h"));

        let terminal = setup(konsole(BidiReordering::Terminal));
        assert!(!terminal.contains("\x1b[8l") && !terminal.contains("\x1b]50;"));
        let terminal = teardown(konsole(BidiReordering::Terminal));
        assert!(!terminal.contains("\x1b[8h") && !terminal.contains("\x1b]50;"));
    }

    #[test]
    fn test_teardown_sequences_disable_features() {
        let teardown = terminal_teardown_sequences(auto(BidiTerminal::Plain));
        let teardown_str = String::from_utf8_lossy(&teardown);

        // Leave alternate screen
        assert!(teardown_str.contains("\x1b[?1049l"));
        // Reset attributes
        assert!(teardown_str.contains("\x1b[0m"));
    }

    /// A client in mlterm or Konsole (from the environment it sent) gets the
    /// terminal's own switch for its bidi in the setup, and it is turned
    /// back on in the teardown.
    #[test]
    fn test_setup_turns_off_a_reordering_terminals_bidi() {
        let setup = String::from_utf8(terminal_setup_sequences(
            true,
            &KeyboardConfig::default(),
            auto(BidiTerminal::Konsole),
        ))
        .unwrap();
        assert!(setup.contains("\x1b[8l"));
        assert!(setup.contains("\x1b]50;BidiRenderingEnabled=false\x07"));
        let teardown =
            String::from_utf8(terminal_teardown_sequences(auto(BidiTerminal::Konsole))).unwrap();
        assert!(teardown.contains("\x1b]50;BidiRenderingEnabled=true\x07"));

        let setup = String::from_utf8(terminal_setup_sequences(
            true,
            &KeyboardConfig::default(),
            auto(BidiTerminal::Mlterm),
        ))
        .unwrap();
        assert!(setup.contains("\x1b]5379;use_ctl=false\x07"));
        let plain = String::from_utf8(terminal_setup_sequences(
            true,
            &KeyboardConfig::default(),
            auto(BidiTerminal::Plain),
        ))
        .unwrap();
        assert!(!plain.contains("\x1b]50;") && !plain.contains("\x1b]5379;"));
    }

    /// Issue #3618: an attached client gets the same keyboard enhancement
    /// push a standalone editor writes (`CSI > 5 u` for disambiguate +
    /// alternate keys), on the alternate screen, and teardown pops it there.
    #[cfg(not(windows))]
    #[test]
    fn test_setup_pushes_configured_keyboard_flags_on_the_alternate_screen() {
        let keyboard = KeyboardConfig {
            disambiguate_escape_codes: true,
            report_event_types: false,
            report_alternate_keys: true,
            report_all_keys_as_escape_codes: false,
        };
        let setup = String::from_utf8(terminal_setup_sequences(
            true,
            &keyboard,
            auto(BidiTerminal::Plain),
        ))
        .unwrap();
        let alt = setup.find("\x1b[?1049h").unwrap();
        let push = setup.find("\x1b[>5u").expect("keyboard flags pushed");
        assert!(alt < push, "push must follow entering the alternate screen");

        let teardown =
            String::from_utf8(terminal_teardown_sequences(auto(BidiTerminal::Plain))).unwrap();
        let pop = teardown.find("\x1b[<1u").expect("keyboard flags popped");
        assert!(pop < teardown.find("\x1b[?1049l").unwrap());
    }

    /// On Windows keys come by win32-input-mode; asking for the kitty encoding
    /// too would let the terminal pick that one.
    #[cfg(windows)]
    #[test]
    fn test_windows_neither_pushes_nor_pops_keyboard_flags() {
        let keyboard = KeyboardConfig::default();
        assert!(keyboard.any_enabled());
        let setup = String::from_utf8(terminal_setup_sequences(
            true,
            &keyboard,
            auto(BidiTerminal::Plain),
        ))
        .unwrap();
        // (`CSI > q` is the XTVERSION question, not a push.)
        assert!(!setup.replace("\x1b[>q", "").contains("\x1b[>"));
        let teardown =
            String::from_utf8(terminal_teardown_sequences(auto(BidiTerminal::Plain))).unwrap();
        assert!(!teardown.contains("\x1b[<1u"));
    }

    #[test]
    fn test_setup_pushes_nothing_when_keyboard_flags_are_off() {
        let keyboard = KeyboardConfig {
            disambiguate_escape_codes: false,
            report_event_types: false,
            report_alternate_keys: false,
            report_all_keys_as_escape_codes: false,
        };
        let setup = String::from_utf8(terminal_setup_sequences(
            true,
            &keyboard,
            auto(BidiTerminal::Plain),
        ))
        .unwrap();
        // (`CSI > q` is the XTVERSION question, not a push.)
        assert!(!setup.replace("\x1b[>q", "").contains("\x1b[>"));
    }

    /// A cell's underline color reaches the client (a kitty graphics
    /// placeholder cell names its placement with it), and is reset after.
    #[test]
    fn underline_color_is_sent() {
        use ratatui::Terminal;
        let backend = CaptureBackend::new(4, 1);
        let mut terminal = Terminal::new(backend).unwrap();
        terminal
            .draw(|frame| {
                let cell = &mut frame.buffer_mut()[(0, 0)];
                cell.set_symbol("x");
                cell.underline_color = ratatui::style::Color::Rgb(1, 2, 3);
            })
            .unwrap();
        let out = String::from_utf8(terminal.backend_mut().take_buffer()).unwrap();
        assert!(out.contains("58;2;1;2;3mx\x1b[0m"), "{out:?}");
    }

    /// Issue #2723: a resize inside a daemon session left blank cells filled
    /// with the status bar's background color.
    ///
    /// This drives the real path: `Terminal::draw` -> `autoresize` ->
    /// `Terminal::clear` -> `clear_region(All)`, with a first frame whose last
    /// painted cell carries a magenta background (the `terminal` theme's
    /// "Palette: Ctrl+P" chip). The captured stream is then replayed into a
    /// terminal emulator, so the assertion is on what a client would actually
    /// display rather than on the bytes.
    #[test]
    fn resize_does_not_leave_blank_cells_filled_with_the_previous_frames_color() {
        use ratatui::Terminal;

        let backend = CaptureBackend::new(20, 4);
        let mut terminal = Terminal::new(backend).unwrap();

        // Frame 1: text on the first row, and a magenta-background chip as the
        // very last cell painted — the state the erase would otherwise inherit.
        terminal
            .draw(|frame| {
                let magenta = Style::default().bg(ratatui::style::Color::Magenta);
                frame
                    .buffer_mut()
                    .set_string(0, 0, "File", Style::default());
                frame.buffer_mut().set_string(16, 3, "Chip", magenta);
            })
            .unwrap();

        // Frame 2, at a new size: this is what a terminal resize triggers.
        terminal.backend_mut().resize(18, 4);
        terminal
            .draw(|frame| {
                frame
                    .buffer_mut()
                    .set_string(0, 0, "File", Style::default());
            })
            .unwrap();

        let stream = terminal.backend_mut().take_buffer();

        let mut parser = vt100::Parser::new(4, 18, 0);
        parser.process(&stream);
        let screen = parser.screen();

        // The gap between the glyphs of the first row is the cell the
        // incremental redraw skips; before the fix it kept the erase fill.
        for (row, col) in [(0, 5), (0, 17), (1, 0), (2, 9), (3, 17)] {
            let cell = screen.cell(row, col).unwrap();
            assert_eq!(
                cell.bgcolor(),
                vt100::Color::Default,
                "blank cell at row {row}, col {col} kept a background from the previous frame"
            );
        }
    }

    #[test]
    fn test_clear_region_variants() {
        let mut backend = CaptureBackend::new(80, 24);

        backend.clear_region(ClearType::AfterCursor).unwrap();
        assert!(backend.take_buffer().ends_with(b"\x1b[J"));

        backend.clear_region(ClearType::CurrentLine).unwrap();
        assert!(backend.take_buffer().ends_with(b"\x1b[2K"));
    }

    /// Erase sequences fill with the active background, so the reset has to be
    /// emitted *before* them, not merely tracked internally.
    ///
    /// `Terminal::clear()` erases via `clear_region(All)`, so that is the
    /// variant that has to hold the ordering; `clear()` is pinned alongside it.
    #[test]
    fn style_reset_is_emitted_before_every_hard_clear() {
        let mut backend = CaptureBackend::new(80, 24);
        backend.current_bg = ratatui::style::Color::Magenta;
        backend.clear_region(ClearType::All).unwrap();
        assert_eq!(backend.take_buffer(), b"\x1b[0m\x1b[2J");

        backend.current_bg = ratatui::style::Color::Magenta;
        backend.clear().unwrap();
        assert_eq!(backend.take_buffer(), b"\x1b[0m\x1b[2J\x1b[H");
    }

    /// A frame that changed nothing must stay byte-empty: `render_and_broadcast`
    /// skips the broadcast on an empty buffer, so an unconditional trailing
    /// reset would send traffic to every client on every idle render.
    #[test]
    fn unchanged_frame_emits_no_bytes() {
        let mut backend = CaptureBackend::new(80, 24);
        backend.draw(std::iter::empty()).unwrap();
        assert!(backend.take_buffer().is_empty());
    }
}
