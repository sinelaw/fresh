//! Terminal state using alacritty_terminal for emulation
//!
//! This module wraps alacritty_terminal to provide:
//! - VT100/ANSI escape sequence parsing
//! - Terminal grid management
//! - Cursor state tracking
//! - Incremental scrollback streaming to backing file
//!
//! # Role in Incremental Streaming Architecture
//!
//! This module provides the core state management and streaming methods.
//! See `super` module docs for the full architecture overview.
//!
//! ## Key Methods
//!
//! - `process_output`: Feed PTY bytes into the terminal emulator
//! - `flush_new_scrollback`: Stream new scrollback lines to backing file
//! - `append_visible_screen`: Append visible screen on mode exit
//! - `write_backing_file_tail` / `cut_backing_file_tail`: Write the visible
//!   screen as the file's temporary tail, and take it back out
//!
//! ## State Tracking
//!
//! `synced_history_lines` tracks how many scrollback lines have been written to the
//! backing file. When `grid.history_size() > synced_history_lines`, new lines need
//! to be flushed.
//!
//! That pointer counts rows from the *oldest surviving* history row, so it only
//! stays meaningful while that row does. The emulator must therefore never evict
//! history on its own: its grid is sized `SCROLLBACK_LINES + SCROLLBACK_DRAIN_MARGIN`
//! and `flush_new_scrollback` trims history back to `SCROLLBACK_LINES` itself,
//! dropping only already-written rows and decrementing the pointer in step. Letting
//! the emulator saturate instead pins `history_size()` at the cap, which makes the
//! `history <= synced_history_lines` guard permanently true and stops streaming for
//! the rest of the session (fresh#2820).
//!
//! `backing_file_history_end` tracks the byte offset where scrollback ends in the
//! backing file, used for truncation when re-entering terminal mode.

use super::colors::TerminalColors;
use super::graphics::scrollback::{ScrollbackImages, WrittenRow};
use super::graphics::{self, GraphicsHost, ImageDraw, TerminalGraphics, ViewRow};
use crate::model::filesystem::FileSystem;
use alacritty_terminal::event::{Event, EventListener};
use alacritty_terminal::grid::Scroll;
use alacritty_terminal::index::{Column, Line};
use alacritty_terminal::term::test::TermSize;
use alacritty_terminal::term::{Config as TermConfig, Term, TermMode};
use alacritty_terminal::vte::ansi::Processor;
use fresh_editor_core::model::host_path::AsHostPath;
use ratatui::style::Color;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

// Keep a generous scrollback so sync-to-buffer can include deep history.
const SCROLLBACK_LINES: usize = 200_000;

/// Rows of grid history kept *above* the retained window as staging space.
///
/// `flush_new_scrollback` indexes history rows relative to the oldest surviving
/// row, so a row the emulator evicts on its own shifts that origin and
/// invalidates the sync pointer. To keep the origin stable we never let the
/// emulator evict: the grid's cap is `scrollback_lines + SCROLLBACK_DRAIN_MARGIN`
/// and the flush trims history back down to `scrollback_lines` itself, dropping
/// only rows it has already written (see `trim_synced_history`).
///
/// The margin therefore has to cover the rows one flush cycle can scroll in.
/// The PTY reader flushes after every read and reads at most 4 KiB, so at most
/// 4096 rows can scroll between flushes; 8192 is 2x that.
const SCROLLBACK_DRAIN_MARGIN: usize = 8192;

/// Event listener that captures PtyWrite events for sending back to the PTY.
///
/// When the terminal emulator needs to respond to queries (like DSR cursor position
/// requests `\x1b[6n`), it generates `Event::PtyWrite` events. These must be captured
/// and sent back to the PTY for the shell to receive the response.
#[derive(Clone)]
struct PtyWriteListener {
    /// Queue of data to write back to the PTY
    write_queue: Arc<Mutex<Vec<Reply>>>,
    /// Latest title requested by the program via OSC 0/1/2 (or a reset
    /// via the OSC reset sequence). `Some` means a change is pending;
    /// the inner string is the new title (empty string for a reset).
    /// `process_output` drains this after parsing to update the
    /// terminal's stored title.
    pending_title: Arc<Mutex<Option<String>>>,
    /// Clipboard writes requested by the program via OSC 52. Drained by
    /// the terminal manager after each read and forwarded to the editor's
    /// clipboard, so a copy made inside the terminal reaches the host.
    pending_clipboard: Arc<Mutex<Vec<String>>>,
    /// How many times the program rang the bell.
    bells: Arc<std::sync::atomic::AtomicU64>,
}

impl PtyWriteListener {
    fn new() -> Self {
        Self {
            write_queue: Arc::new(Mutex::new(Vec::new())),
            pending_title: Arc::new(Mutex::new(None)),
            pending_clipboard: Arc::new(Mutex::new(Vec::new())),
            bells: Arc::default(),
        }
    }
}

/// An answer queued for the program, in the order it asked.
enum Reply {
    Text(String),
    /// A color it asked (OSC 4/10/11/12 with `?`): the emulator's color
    /// `index`, written by `format`. Read when the queue is drained, from
    /// the colors the program set itself or else the pane's.
    Color(
        usize,
        Arc<dyn Fn(alacritty_terminal::vte::ansi::Rgb) -> String + Send + Sync>,
    ),
}

impl EventListener for PtyWriteListener {
    fn send_event(&self, event: Event) {
        match event {
            Event::PtyWrite(text) => {
                if let Ok(mut queue) = self.write_queue.lock() {
                    queue.push(Reply::Text(text));
                }
            }
            // OSC 0 (icon + window title), OSC 1 (icon title), and OSC 2
            // (window title) all surface as `Title`. Record the latest;
            // `process_output` propagates it to `terminal_title` so the
            // buffer's tab auto-adjusts to whatever the running program set.
            Event::Title(title) => {
                if let Ok(mut pending) = self.pending_title.lock() {
                    *pending = Some(title);
                }
            }
            // Title reset (OSC with empty payload) — clear back to the
            // buffer's default name by recording an empty title.
            Event::ResetTitle => {
                if let Ok(mut pending) = self.pending_title.lock() {
                    *pending = Some(String::new());
                }
            }
            // OSC 52 write. Only stores are forwarded; `ClipboardLoad`
            // (OSC 52 read) stays ignored so a child can't read the
            // host clipboard.
            Event::ClipboardStore(_, text) => {
                if let Ok(mut queue) = self.pending_clipboard.lock() {
                    queue.push(text);
                }
            }
            // A program asked a color (OSC 4/10/11/12 with `?`): answered
            // with the color the pane is drawn in. Queued with the other
            // replies, in order.
            Event::ColorRequest(index, format) => {
                if let Ok(mut queue) = self.write_queue.lock() {
                    queue.push(Reply::Color(index, format));
                }
            }
            Event::Bell => {
                self.bells
                    .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            }
            // Other events (ClipboardLoad, etc.) are ignored for now.
            _ => {}
        }
    }
}

/// A color scheme request a program makes (see [`ColorSchemeScanner`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ColorSchemeRequest {
    /// Tell it, or stop telling it, when the pane turns light or dark
    /// (`CSI ? 2031 h` / `l`; a reset, `ESC c`, stops it).
    Updates(bool),
    /// Say whether the pane is light or dark now (`CSI ? 996 n`).
    Query,
}

/// Incremental scanner for the color scheme requests in the raw PTY stream
/// (the convention Contour started and kitty, Ghostty and Neovim follow):
/// `CSI ? … 2031 … h` / `l` among a mode list, `CSI ? 996 n`, and a reset.
/// The emulator we embed knows none of them. Sequences can straddle reads,
/// so it resumes where the last chunk left off.
#[derive(Debug, Default)]
struct ColorSchemeScanner {
    state: ColorSchemeState,
    /// The parameters read so far, of a `CSI ?` sequence.
    params: Vec<u8>,
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
enum ColorSchemeState {
    #[default]
    Ground,
    Esc,
    Csi,
    Private,
}

/// More parameter bytes than any request here has: a sequence this long is
/// none of them.
const COLOR_SCHEME_PARAMS_MAX: usize = 64;

impl ColorSchemeScanner {
    fn feed(&mut self, data: &[u8], out: &mut Vec<ColorSchemeRequest>) {
        use ColorSchemeState::*;
        for &b in data {
            self.state = match (self.state, b) {
                (_, 0x1b) => Esc,
                (Esc, b'[') => Csi,
                (Esc, b'c') => {
                    out.push(ColorSchemeRequest::Updates(false));
                    Ground
                }
                (Csi, b'?') => {
                    self.params.clear();
                    Private
                }
                (Private, b'0'..=b'9' | b';') if self.params.len() < COLOR_SCHEME_PARAMS_MAX => {
                    self.params.push(b);
                    Private
                }
                (Private, b'h' | b'l' | b'n') => {
                    self.finish(b, out);
                    Ground
                }
                _ => Ground,
            };
        }
    }

    fn finish(&mut self, last: u8, out: &mut Vec<ColorSchemeRequest>) {
        let mut params = self.params.split(|&b| b == b';');
        match last {
            b'h' | b'l' if params.any(|p| p == b"2031") => {
                out.push(ColorSchemeRequest::Updates(last == b'h'));
            }
            b'n' if self.params == b"996" => out.push(ColorSchemeRequest::Query),
            _ => {}
        }
    }
}

/// Incremental scanner that extracts the working directory a shell reports via
/// the OSC 7 escape sequence (`ESC ] 7 ; file://host/path BEL`, or terminated
/// by `ST` = `ESC \`).
///
/// The terminal emulator we embed (`alacritty_terminal` 0.25 / `vte` 0.15) does
/// not surface OSC 7 — its OSC dispatcher drops the sequence as "unhandled" and
/// the `Handler` trait has no cwd hook — so we sniff it out of the raw PTY byte
/// stream ourselves. Sequences can straddle PTY reads, so the scanner is a
/// resumable state machine: callers feed every byte that flows to the emulator
/// and collect a payload once a complete sequence terminates.
#[derive(Debug, Default)]
struct Osc7Scanner {
    /// How many bytes of the introducer `ESC ] 7 ;` have matched so far (0..4).
    intro_match: usize,
    /// True once the introducer matched and we're accumulating the payload.
    collecting: bool,
    /// True when the previous collected byte was `ESC`, i.e. a possible start
    /// of the `ST` (`ESC \`) string terminator.
    saw_esc: bool,
    /// Accumulated payload bytes (between the introducer and the terminator).
    buf: Vec<u8>,
}

/// Introducer bytes for OSC 7: `ESC ] 7 ;`.
const OSC7_INTRO: [u8; 4] = [0x1b, b']', b'7', b';'];
/// Cap on the OSC 7 payload we'll buffer. A `file://` cwd URI is far shorter;
/// anything longer is malformed (or not really OSC 7) and is abandoned so a
/// stray `ESC ] 7 ;` without a terminator can't grow the buffer unboundedly.
const OSC7_MAX_PAYLOAD: usize = 4096;

impl Osc7Scanner {
    /// Feed one chunk of PTY output. Returns the payload string of each OSC 7
    /// sequence that *completes* within this chunk (usually zero or one).
    fn feed(&mut self, data: &[u8], out: &mut Vec<String>) {
        for &byte in data {
            if self.collecting {
                if self.saw_esc {
                    // Inside the payload we only treat `ESC \` (ST) as a
                    // terminator. Any other byte after ESC means the sequence
                    // is malformed — abandon it rather than risk swallowing
                    // unrelated output.
                    self.saw_esc = false;
                    if byte == b'\\' {
                        self.finish(out);
                    } else {
                        self.reset();
                    }
                } else if byte == 0x07 {
                    // BEL terminator.
                    self.finish(out);
                } else if byte == 0x1b {
                    self.saw_esc = true;
                } else if self.buf.len() >= OSC7_MAX_PAYLOAD {
                    self.reset();
                } else {
                    self.buf.push(byte);
                }
            } else if byte == OSC7_INTRO[self.intro_match] {
                self.intro_match += 1;
                if self.intro_match == OSC7_INTRO.len() {
                    self.collecting = true;
                    self.intro_match = 0;
                    self.buf.clear();
                }
            } else {
                // Restart the introducer match. The introducer's only repeated
                // prefix byte is its first (ESC), so a one-byte re-check
                // suffices to avoid missing a sequence like `ESC ESC ] 7 ;`.
                self.intro_match = usize::from(byte == OSC7_INTRO[0]);
            }
        }
    }

    /// Emit the collected payload and reset to searching.
    fn finish(&mut self, out: &mut Vec<String>) {
        if let Ok(s) = std::str::from_utf8(&self.buf) {
            out.push(s.to_owned());
        }
        self.reset();
    }

    fn reset(&mut self) {
        self.collecting = false;
        self.saw_esc = false;
        self.intro_match = 0;
        self.buf.clear();
    }
}

/// Introducer for any OSC sequence: `ESC ]`.
const OSC_INTRO: [u8; 2] = [0x1b, b']'];
/// Cap on an activity OSC payload. The sequences we recognise (OSC 133
/// command markers, OSC 9;4 progress) are short; a longer payload is a
/// different OSC (title, clipboard, …) we don't track, so abandon it rather
/// than buffer unboundedly.
const OSC_ACTIVITY_MAX_PAYLOAD: usize = 64;

/// Sniffs the out-of-band "activity" signals a program emits so the editor
/// can tell a workspace is *working* even while it prints nothing (an agent
/// thinking between commands, a long build). Two conventions are recognised,
/// both dropped by the embedded emulator (`vte` surfaces no hook for them),
/// so they're scanned from the raw PTY byte stream — the same technique
/// [`Osc7Scanner`] uses for cwd reports:
///
///   * **OSC 133** shell-integration command markers (FinalTerm / iTerm2):
///     `133;C` — a command's output began (running); `133;D[;exit]` — the
///     command finished; `133;A` — a fresh prompt (idle / ready).
///   * **OSC 9;4** progress (ConEmu / Windows Terminal): `9;4;1|3` sets an
///     active / indeterminate progress (running); `9;4;0|2` clears it.
///
/// A program that emits neither leaves [`Self::activity`] at `None`, and the
/// caller keeps its output-timing heuristic unchanged.
#[derive(Debug, Default)]
struct OscActivityScanner {
    /// How many bytes of the `ESC ]` introducer have matched (0..2).
    intro_match: usize,
    /// True once the introducer matched and we're accumulating the payload.
    collecting: bool,
    /// True when the previous collected byte was `ESC` (possible `ST`).
    saw_esc: bool,
    /// Accumulated payload bytes (between the introducer and the terminator).
    buf: Vec<u8>,
    /// Any recognised signal seen so far — until then `activity()` is `None`.
    seen: bool,
    /// Whether the most recent signal says a command / task is running.
    running: bool,
}

impl OscActivityScanner {
    /// Feed one chunk of PTY output, updating `seen` / `running` for every
    /// recognised sequence that completes within it.
    fn feed(&mut self, data: &[u8]) {
        for &byte in data {
            if self.collecting {
                if self.saw_esc {
                    self.saw_esc = false;
                    if byte == b'\\' {
                        self.finish();
                    } else {
                        self.reset();
                    }
                } else if byte == 0x07 {
                    self.finish();
                } else if byte == 0x1b {
                    self.saw_esc = true;
                } else if self.buf.len() >= OSC_ACTIVITY_MAX_PAYLOAD {
                    self.reset();
                } else {
                    self.buf.push(byte);
                }
            } else if byte == OSC_INTRO[self.intro_match] {
                self.intro_match += 1;
                if self.intro_match == OSC_INTRO.len() {
                    self.collecting = true;
                    self.intro_match = 0;
                    self.buf.clear();
                }
            } else {
                // Restart the introducer match; its only repeated prefix byte
                // is ESC, so a one-byte re-check suffices.
                self.intro_match = usize::from(byte == OSC_INTRO[0]);
            }
        }
    }

    /// Classify a completed OSC payload (the text between `ESC ]` and its
    /// terminator) and reset to searching. Unrecognised payloads are ignored.
    fn finish(&mut self) {
        if let Ok(s) = std::str::from_utf8(&self.buf) {
            if let Some(rest) = s.strip_prefix("133;") {
                match rest.as_bytes().first().copied() {
                    // Command output started → running.
                    Some(b'C') => {
                        self.seen = true;
                        self.running = true;
                    }
                    // Command finished, or a fresh prompt → idle / ready.
                    Some(b'D') | Some(b'A') => {
                        self.seen = true;
                        self.running = false;
                    }
                    // 'B' (command line entered, pre-exec) and anything else
                    // aren't a running/idle edge on their own.
                    _ => {}
                }
            } else if let Some(rest) = s.strip_prefix("9;4;") {
                match rest.as_bytes().first().copied() {
                    // Progress set (normal) / indeterminate → running.
                    Some(b'1') | Some(b'3') => {
                        self.seen = true;
                        self.running = true;
                    }
                    // Progress cleared / error → not running.
                    Some(b'0') | Some(b'2') => {
                        self.seen = true;
                        self.running = false;
                    }
                    _ => {}
                }
            }
        }
        self.reset();
    }

    fn reset(&mut self) {
        self.collecting = false;
        self.saw_esc = false;
        self.intro_match = 0;
        self.buf.clear();
    }

    /// `Some(true)` = a command / task is running, `Some(false)` = idle /
    /// done, `None` = no activity signal has ever been seen (caller keeps its
    /// own heuristic).
    fn activity(&self) -> Option<bool> {
        if self.seen {
            Some(self.running)
        } else {
            None
        }
    }
}

/// Parse the payload of an OSC 7 sequence into a working-directory path.
///
/// The conventional payload is a `file://host/path` URI (the host is usually
/// the local hostname or empty), but some shells emit a bare absolute path.
/// Percent-escapes in the URI form are decoded. Returns `None` for payloads
/// that don't resolve to an absolute path.
fn parse_osc7_path(payload: &str) -> Option<PathBuf> {
    let raw = if let Some(rest) = payload.strip_prefix("file://") {
        // Strip the authority (host) component: everything up to the first
        // '/', which begins the absolute path.
        let path_part = match rest.find('/') {
            Some(idx) => &rest[idx..],
            None => return None,
        };
        percent_decode(path_part)
    } else {
        // Bare path fallback (non-standard, but seen in the wild).
        payload.to_owned()
    };

    if raw.is_empty() {
        return None;
    }

    // A `file:///C:/dir` URI decodes to `/C:/dir`; drop the leading slash so it
    // reads as a drive-absolute Windows path. Done unconditionally (not behind
    // cfg) because Fresh may run on Linux while editing a Windows host, or vice
    // versa — the OSC 7 payload's flavour follows the *shell's* OS, not ours.
    let raw = {
        let bytes = raw.as_bytes();
        if bytes.len() >= 3 && bytes[0] == b'/' && bytes[2] == b':' {
            raw[1..].to_owned()
        } else {
            raw
        }
    };

    // Accept the path if it's absolute in *either* convention. We can't use
    // `Path::is_absolute()` — it's host-OS-specific, so it would reject a POSIX
    // path on Windows (and a `C:\` path on Unix), discarding valid cwds from a
    // remote shell of the other OS.
    if is_osc7_absolute(&raw) {
        Some(PathBuf::from(raw))
    } else {
        None
    }
}

/// Whether an OSC 7 path string is absolute in POSIX or Windows terms: a
/// leading `/` (POSIX), a UNC `\\…` prefix, or a `X:` drive (Windows).
fn is_osc7_absolute(s: &str) -> bool {
    let bytes = s.as_bytes();
    s.starts_with('/')
        || s.starts_with('\\')
        || (bytes.len() >= 2 && bytes[0].is_ascii_alphabetic() && bytes[1] == b':')
}

/// Decode `%XX` percent-escapes in an OSC 7 URI path. Invalid escapes are left
/// verbatim. Operates on bytes so non-ASCII (already-UTF-8) paths survive.
fn percent_decode(input: &str) -> String {
    let bytes = input.as_bytes();
    let mut out: Vec<u8> = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%' && i + 2 < bytes.len() {
            let hi = (bytes[i + 1] as char).to_digit(16);
            let lo = (bytes[i + 2] as char).to_digit(16);
            if let (Some(hi), Some(lo)) = (hi, lo) {
                out.push((hi * 16 + lo) as u8);
                i += 3;
                continue;
            }
        }
        out.push(bytes[i]);
        i += 1;
    }
    String::from_utf8_lossy(&out).into_owned()
}

/// Terminal state wrapping alacritty_terminal
pub struct TerminalState {
    /// The terminal emulator
    term: Term<PtyWriteListener>,
    /// ANSI parser
    parser: Processor,
    /// Current dimensions
    cols: u16,
    rows: u16,
    /// Whether content has changed since last render
    dirty: bool,
    /// Terminal title (set via escape sequences)
    terminal_title: String,
    /// Number of grid history *rows* already streamed to the backing file in the
    /// current epoch (an epoch resets when the scrollback is cleared). Only ever
    /// advances past complete logical lines (rows that don't continue via
    /// `WRAPLINE`), so the file always ends on a logical-line boundary. Flush
    /// only ever advances this past lines it *wrote*, so nothing is skipped —
    /// scrollback is never lost (a grow may re-write a bounded few lines instead).
    ///
    /// Counted from the *oldest surviving history row*, so it is only meaningful
    /// while that row stays put. `trim_synced_history` is what keeps it so: it
    /// evicts old rows itself (decrementing this pointer in step) instead of
    /// letting the emulator drop them silently underneath the pointer.
    synced_history_lines: usize,
    /// Rows of scrollback the emulator's grid retains. History past this is
    /// trimmed by `trim_synced_history` once streamed to the backing file, which
    /// holds the full scrollback. The grid's own cap sits `SCROLLBACK_DRAIN_MARGIN`
    /// rows higher so the emulator never evicts before the flush has run.
    scrollback_lines: usize,
    /// The emulator evicted history rows before they could be streamed — the
    /// flush pointer's origin moved by an unknown amount. Cleared by the next
    /// flush, which restarts the epoch rather than trusting the stale pointer.
    history_overrun: bool,
    /// Count of complete logical lines streamed this epoch. Invariant under
    /// width reflow (a logical line keeps its identity when re-wrapped), so it's
    /// the anchor used to rebuild `synced_history_lines` after a resize re-wraps
    /// the grid and invalidates the physical row count.
    synced_logical_lines: usize,
    /// A width resize happened while the alternate screen was active, so the
    /// primary grid's history was reflowed but couldn't be re-anchored yet
    /// (the grid in view was the alt grid). Deferred until alt-screen exit.
    pending_reflow_resync: bool,
    /// Byte offset in backing file where scrollback ends (for truncation)
    backing_file_history_end: u64,
    /// Where the temporary visible-screen tail (written by
    /// [`Self::write_backing_file_tail`]) ends in the backing file, while
    /// one is there; it starts at `backing_file_history_end`.
    ///
    /// The tail is not scrollback: it is the screen as it was, the exit frame
    /// the scroll-back view anchors to and what a checkpoint saves. The read
    /// loop can't remove it (a scroll-back view may be reading those bytes),
    /// so scrollback it streams meanwhile goes after it; whoever next deals
    /// with the tail cuts it out from between the two
    /// ([`Self::cut_backing_file_tail`]), so the file never keeps a screen
    /// that later scrolled into history as well (fresh#3151, #3645). Those
    /// writers run on the UI thread, which first has a view reading the file
    /// lazily load the bytes past the history end (`pin_terminal_view_tail`).
    backing_file_tail_end: Option<u64>,
    /// Where the next line of scrollback goes in the backing file, once any
    /// tail is cut out: the history end, plus what the read loop streamed
    /// after a tail. Places the image cells of each line written
    /// (`TerminalGraphics::scrollback_written`) where the file will have it.
    scrollback_write_at: u64,
    /// Queue of data to write back to the PTY (for DSR responses, etc.)
    pty_write_queue: Arc<Mutex<Vec<Reply>>>,
    /// Pending title set by the program via OSC 0/1/2 (shared with the
    /// event listener). Drained in `process_output` into `terminal_title`.
    pending_title: Arc<Mutex<Option<String>>>,
    /// OSC 52 clipboard writes captured by the event listener, drained via
    /// `drain_clipboard_queue`.
    pending_clipboard: Arc<Mutex<Vec<String>>>,
    /// Working directory most recently reported by the shell via OSC 7, used
    /// to resolve relative paths the running program prints (e.g. for
    /// Ctrl+Click to open). `None` until the shell emits OSC 7.
    cwd: Option<PathBuf>,
    /// Resumable scanner that extracts OSC 7 payloads from the raw PTY stream.
    osc7: Osc7Scanner,
    /// Resumable scanner for out-of-band activity markers (OSC 133 command
    /// lifecycle, OSC 9;4 progress) — the emulator drops these, so we sniff
    /// them from the raw stream too. Drives the workspace working/idle dot.
    osc_activity: OscActivityScanner,
    /// Images programs draw with the kitty graphics protocol: the commands
    /// taken out of the PTY output before the emulator sees it, and where the
    /// images are in the grid.
    graphics: TerminalGraphics,
    /// The pane's colors: those of the workspace (or of the editor, for a
    /// terminal it runs itself), shared. The colors the program set itself
    /// are the emulator's, over them.
    colors: TerminalColors,
    /// Reads the program's color scheme requests out of the stream: the
    /// emulator knows neither (see [`ColorSchemeScanner`]).
    color_scheme: ColorSchemeScanner,
    /// The program asked to be told when the pane turns light or dark
    /// (`CSI ? 2031 h`).
    color_scheme_updates: bool,
    /// The bells rung, counted by the event listener.
    bells: Arc<std::sync::atomic::AtomicU64>,
    /// OSC 7577 state; `None` when this terminal got no token.
    program_resume: Option<crate::services::program_resume::ResumeTracker>,
    program_resume_scanner: crate::services::program_resume::ReportScanner,
    program_resume_clock: fn() -> u64,
}

/// What `append_visible_screen` re-attached ahead of the first visible
/// logical line: the in-history wrapped rows (and their byte length in the
/// emitted stream) of a line taller than the pane that is still in
/// progress (fresh#2649). `rows` lets the scroll-back viewport start at
/// the live grid's row 0 (`top_view_line_offset`), `bytes` locates that
/// row's first cell in the backing file (cursor anchor).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PrependedHead {
    pub rows: usize,
    pub bytes: usize,
}

/// A terminal's backing file, as the tail's writers use it under the
/// terminal's lock (see [`TerminalState::write_backing_file_tail`]).
pub trait BackingFile {
    /// How many bytes the file holds.
    fn size(&mut self) -> io::Result<u64>;
    /// The bytes from `offset` to the end (none past the end).
    fn read_from(&mut self, offset: u64) -> io::Result<Vec<u8>>;
    fn truncate(&mut self, len: u64) -> io::Result<()>;
    fn append(&mut self, bytes: &[u8]) -> io::Result<()>;
}

/// The backing file at `path` on `fs`.
pub struct BackingFileAt<'a> {
    pub fs: &'a (dyn FileSystem + Send + Sync),
    pub path: &'a Path,
}

impl BackingFile for BackingFileAt<'_> {
    fn size(&mut self) -> io::Result<u64> {
        Ok(self.fs.metadata(self.path.as_host())?.size)
    }

    fn read_from(&mut self, offset: u64) -> io::Result<Vec<u8>> {
        let len = self.size()?;
        if offset >= len {
            return Ok(Vec::new());
        }
        self.fs
            .read_range(self.path.as_host(), offset, (len - offset) as usize)
    }

    fn truncate(&mut self, len: u64) -> io::Result<()> {
        self.fs.set_file_length(self.path.as_host(), len)
    }

    fn append(&mut self, bytes: &[u8]) -> io::Result<()> {
        let mut file = self.fs.open_file_for_append(self.path.as_host())?;
        file.write_all(bytes)?;
        file.flush()
    }
}

/// A backing file in memory, for tests.
impl BackingFile for Vec<u8> {
    fn size(&mut self) -> io::Result<u64> {
        Ok(self.len() as u64)
    }

    fn read_from(&mut self, offset: u64) -> io::Result<Vec<u8>> {
        Ok(self.get(offset as usize..).unwrap_or_default().to_vec())
    }

    fn truncate(&mut self, len: u64) -> io::Result<()> {
        Vec::truncate(self, len as usize);
        Ok(())
    }

    fn append(&mut self, bytes: &[u8]) -> io::Result<()> {
        self.extend_from_slice(bytes);
        Ok(())
    }
}

impl TerminalState {
    /// Create a new terminal state
    pub fn new(cols: u16, rows: u16) -> Self {
        Self::with_scrollback(cols, rows, SCROLLBACK_LINES)
    }

    /// Create a terminal state retaining `scrollback_lines` rows of grid history.
    ///
    /// The full scrollback lives in the backing file; this only sizes the
    /// emulator's in-memory window (what the live viewport can scroll over
    /// without reading the file back).
    pub fn with_scrollback(cols: u16, rows: u16, scrollback_lines: usize) -> Self {
        // Staging space above the retained window: the flush trims history
        // down to `scrollback_lines` itself so the emulator never evicts a
        // row out from under the sync pointer. See SCROLLBACK_DRAIN_MARGIN.
        Self::with_history(
            cols,
            rows,
            scrollback_lines,
            scrollback_lines.saturating_add(SCROLLBACK_DRAIN_MARGIN),
        )
    }

    /// The screen alone, keeping no scrollback: what is read of a terminal
    /// that nothing draws (the workspace server's, for what its program
    /// shows: a question, its title, its bells).
    pub fn screen_only(cols: u16, rows: u16) -> Self {
        Self::with_history(cols, rows, 0, 0)
    }

    fn with_history(cols: u16, rows: u16, scrollback_lines: usize, history: usize) -> Self {
        let size = TermSize::new(cols as usize, rows as usize);
        let config = TermConfig {
            scrolling_history: history,
            // Answer the kitty keyboard protocol's query and track the flags a
            // child pushes, so a TUI can ask for Shift+Enter and friends in
            // CSI-u form (see `kitty_key_flags`). Not on Windows:
            // there the child sits behind ConPTY, whose handling of CSI-u
            // input is unverified.
            kitty_keyboard: cfg!(not(windows)),
            ..Default::default()
        };
        let listener = PtyWriteListener::new();
        let pty_write_queue = listener.write_queue.clone();
        let pending_title = listener.pending_title.clone();
        let pending_clipboard = listener.pending_clipboard.clone();
        let bells = listener.bells.clone();
        let term = Term::new(config, &size, listener);

        Self {
            term,
            parser: Processor::new(),
            cols,
            rows,
            dirty: true,
            terminal_title: String::new(),
            synced_history_lines: 0,
            synced_logical_lines: 0,
            scrollback_lines,
            history_overrun: false,
            pending_reflow_resync: false,
            backing_file_history_end: 0,
            backing_file_tail_end: None,
            scrollback_write_at: 0,
            pty_write_queue,
            pending_title,
            pending_clipboard,
            cwd: None,
            osc7: Osc7Scanner::default(),
            osc_activity: OscActivityScanner::default(),
            graphics: TerminalGraphics::default(),
            colors: TerminalColors::new(),
            color_scheme: ColorSchemeScanner::default(),
            color_scheme_updates: false,
            bells,
            program_resume: None,
            program_resume_scanner: Default::default(),
            program_resume_clock: crate::services::program_resume::unix_now,
        }
    }

    /// Connect this terminal to the outer terminal's graphics, so programs
    /// in it can show kitty graphics there (see [`super::graphics`]).
    pub fn set_graphics_host(&mut self, host: GraphicsHost) {
        self.graphics.set_host(host);
    }

    /// End a synchronized update (`CSI ? 2026 h`) whose time is up, applying
    /// what it held back — kitty's rule, so a program that dies mid-update
    /// does not freeze its terminal. Whether one did.
    pub fn expire_sync(&mut self) -> bool {
        let due = self
            .parser
            .sync_timeout()
            .sync_timeout()
            .is_some_and(|deadline| std::time::Instant::now() >= deadline);
        if due {
            self.parser.stop_sync(&mut self.term);
            self.dirty = true;
        }
        due
    }

    /// The program runs on another machine (over SSH, in a container): its
    /// image transfers can't name files or shared memory here.
    pub fn set_remote_program(&mut self, remote: bool) {
        self.graphics.set_remote(remote);
    }

    /// Answer programs' color queries with these colors (see
    /// [`super::colors`]).
    pub fn set_colors(&mut self, colors: TerminalColors) {
        self.colors = colors;
    }

    /// The colors the pane is drawn in, and answers with: those the program
    /// set itself (OSC 10/11), else the pane's.
    pub fn pane_colors(&self) -> super::colors::PaneColors {
        use alacritty_terminal::vte::ansi::NamedColor;
        super::colors::PaneColors {
            foreground: self.color(NamedColor::Foreground as usize),
            background: self.color(NamedColor::Background as usize),
        }
    }

    /// The 256-color palette the pane is drawn in: the colors the program
    /// set itself (OSC 4), else the standard ones.
    pub fn palette(&self) -> [(u8, u8, u8); 256] {
        std::array::from_fn(|i| self.color(i))
    }

    /// The emulator's color `index` (the palette, then the named colors):
    /// what the program set, else the pane's (the cursor is drawn in the
    /// foreground).
    fn color(&self, index: usize) -> (u8, u8, u8) {
        use alacritty_terminal::vte::ansi::NamedColor;
        if let Some(rgb) = self.term.colors()[index] {
            return (rgb.r, rgb.g, rgb.b);
        }
        match index {
            0..=255 => standard_color(index as u8),
            i if i == NamedColor::Background as usize => self.colors.get().background,
            _ => self.colors.get().foreground,
        }
    }

    /// The color a cell is drawn in: [`to_editor_color`], except where the
    /// program redefined that palette entry itself (OSC 4), which only an
    /// RGB color can carry.
    ///
    /// Handing the palette number on asks the host terminal for *its* color
    /// N, and the host is never told about the program's OSC 4 — the
    /// emulator consumes it (there is no path that forwards OSC 4 on). So an
    /// entry the program redefined has to be resolved here, through
    /// [`Self::color`], the same table [`Self::palette`] answers OSC 4
    /// queries from. An entry it left alone is not a request for any
    /// particular RGB: the program asked for "color N", and sinelaw/fresh#3210
    /// is that the user's own palette should decide what that looks like.
    fn cell_color(&self, color: &alacritty_terminal::vte::ansi::Color) -> Option<Color> {
        match to_editor_color(color)? {
            // `to_editor_color` only ever yields 0-255 here, which
            // `self.color` reads as the palette.
            Color::Indexed(idx) if self.term.colors()[idx as usize].is_some() => {
                let (r, g, b) = self.color(idx as usize);
                Some(Color::Rgb(r, g, b))
            }
            color => Some(color),
        }
    }

    /// The pane's colors changed: a program that asked to be told
    /// (`CSI ? 2031 h`) is, among its answers (drain them with
    /// [`Self::drain_pty_write_queue`]).
    pub fn colors_changed(&self) {
        if self.color_scheme_updates {
            self.queue_color_scheme_report();
        }
    }

    /// Whether the pane is dark or light, as a program that follows the
    /// terminal's look reads it (`CSI ? 997 ; 1 n`: dark; `2`: light).
    fn queue_color_scheme_report(&self) {
        let scheme = if self.pane_colors().is_dark() { 1 } else { 2 };
        if let Ok(mut queue) = self.pty_write_queue.lock() {
            queue.push(Reply::Text(format!("\x1b[?997;{scheme}n")));
        }
    }

    pub fn enable_program_resume(
        &mut self,
        tracker: crate::services::program_resume::ResumeTracker,
    ) {
        self.program_resume = Some(tracker);
    }

    pub fn adopt_program_resume(
        &mut self,
        pid: u32,
        record: crate::services::program_resume::ResumeRecord,
    ) {
        if let Some(tracker) = self.program_resume.as_mut() {
            tracker.adopt(pid, record);
        }
    }

    pub fn program_resume_command(
        &mut self,
        now: std::time::Instant,
    ) -> Option<crate::services::program_resume::ResumeRecord> {
        self.program_resume.as_mut()?.current(now)
    }

    /// Whether the OSC 7577 records changed since the last call.
    pub fn poll_program_resume(&mut self, now: std::time::Instant) -> bool {
        let Some(tracker) = self.program_resume.as_mut() else {
            return false;
        };
        tracker.observe_exits(now);
        tracker.take_changed()
    }

    /// For tests.
    pub fn set_program_resume_clock(&mut self, clock: fn() -> u64) {
        self.program_resume_clock = clock;
    }

    /// The terminal's current working directory as last reported by the shell
    /// via OSC 7, if any. Tracks `cd` within the session (when the shell is
    /// configured to emit OSC 7); `None` otherwise.
    pub fn cwd(&self) -> Option<&std::path::Path> {
        self.cwd.as_deref()
    }

    /// The program's most recent out-of-band activity signal, if any:
    /// `Some(true)` while a command / task is running (OSC 133 `C`..`D`, or
    /// an active OSC 9;4 progress), `Some(false)` when it has finished, and
    /// `None` when the program has never emitted such a marker (the caller
    /// then falls back to output-timing). See [`OscActivityScanner`].
    pub fn osc_activity(&self) -> Option<bool> {
        self.osc_activity.activity()
    }

    /// Drain any pending data that needs to be written back to the PTY.
    ///
    /// This is used for responses to terminal queries like DSR (cursor position report).
    /// The caller should write this data to the PTY writer.
    pub fn drain_pty_write_queue(&self) -> Vec<String> {
        let replies = match self.pty_write_queue.lock() {
            Ok(mut queue) => std::mem::take(&mut *queue),
            Err(_) => return Vec::new(),
        };
        replies
            .into_iter()
            .map(|reply| match reply {
                Reply::Text(text) => text,
                Reply::Color(index, format) => {
                    let (r, g, b) = self.color(index);
                    format(alacritty_terminal::vte::ansi::Rgb { r, g, b })
                }
            })
            .collect()
    }

    /// Drain clipboard writes the program requested via OSC 52
    pub fn drain_clipboard_queue(&self) -> Vec<String> {
        if let Ok(mut queue) = self.pending_clipboard.lock() {
            std::mem::take(&mut *queue)
        } else {
            Vec::new()
        }
    }

    /// Process output from the PTY
    pub fn process_output(&mut self, data: &[u8]) {
        use alacritty_terminal::grid::Dimensions;

        // A synchronized update that timed out ends before anything new is
        // parsed, so what it held lands ahead of what follows.
        self.expire_sync();

        let history_before = self.term.grid().history_size();
        let alt_before = self.term.mode().contains(TermMode::ALT_SCREEN);

        // Sniff OSC 7 (working-directory reports) out of the raw stream before
        // it reaches the emulator, which discards the sequence. Take the latest
        // valid payload — only the final cwd in this chunk matters.
        let mut osc7_payloads = Vec::new();
        self.osc7.feed(data, &mut osc7_payloads);
        if let Some(path) = osc7_payloads.iter().rev().find_map(|p| parse_osc7_path(p)) {
            self.cwd = Some(path);
        }

        // Sniff activity markers (OSC 133 / OSC 9;4) out of the same raw
        // stream — the emulator discards them too.
        self.osc_activity.feed(data);

        if let Some(tracker) = self.program_resume.as_mut() {
            let mut reports = Vec::new();
            self.program_resume_scanner.feed(data, &mut reports);
            if !reports.is_empty() {
                let now = (self.program_resume_clock)();
                for report in &reports {
                    tracker.handle_payload(report, now);
                }
            }
        }

        // Graphics commands are run in order with the rest of the output,
        // their replies queued among the emulator's own.
        let replies = &self.pty_write_queue;
        let colors_before = self.pane_colors();
        self.graphics
            .feed(data, &mut self.term, &mut self.parser, &mut |reply| {
                if let Ok(mut queue) = replies.lock() {
                    queue.push(Reply::Text(reply));
                }
            });
        // The program set its own colors: one that asked is told, as when
        // the pane's change.
        if self.pane_colors() != colors_before {
            self.colors_changed();
        }

        // The color scheme's requests, which the emulator drops: being
        // told of changes (mode 2031), and asking it now (`CSI ? 996 n`).
        let mut requests = Vec::new();
        self.color_scheme.feed(data, &mut requests);
        for request in requests {
            match request {
                ColorSchemeRequest::Updates(on) => self.color_scheme_updates = on,
                ColorSchemeRequest::Query => self.queue_color_scheme_report(),
            }
        }
        // The parser may have emitted OSC title events (0/1/2) into the
        // listener's pending slot during `advance`. Apply the latest so
        // the stored title reflects what the program requested.
        if let Ok(mut pending) = self.pending_title.lock() {
            if let Some(title) = pending.take() {
                self.terminal_title = title;
            }
        }

        let alt_after = self.term.mode().contains(TermMode::ALT_SCREEN);
        if !alt_after {
            // What a program placed on the alternate screen left with it —
            // even when it came and went within this one read.
            self.graphics.left_alt_screen();
        }
        if alt_before && !alt_after && self.pending_reflow_resync {
            // Returned from the alternate screen after a width resize happened
            // while it was active: the primary grid (now back in view) was
            // reflowed, so re-anchor against it now.
            self.resync_after_reflow();
            self.pending_reflow_resync = false;
        }

        // Output never shrinks scrollback during normal printing — only a
        // scrollback clear (`ESC[3J`) or terminal reset (`RIS`, `ESC c`) does.
        // (The alternate screen also reports zero history, but that's transient
        // and restored on exit, so exclude it.) When it happens, the grid
        // history we were tracking is gone; the backing file keeps everything
        // already streamed, so start a fresh epoch — subsequent output is
        // appended after the existing scrollback in the file.
        if !alt_after {
            let history_after = self.term.grid().history_size();
            if history_after < history_before {
                self.synced_history_lines = 0;
                self.synced_logical_lines = 0;
                self.graphics.history_cleared(&self.term);
            }
            // History reached the grid's hard cap, so the emulator started
            // evicting its own oldest rows — the origin `synced_history_lines`
            // counts from has moved by an unknown amount. Normally
            // `trim_synced_history` keeps history a full `SCROLLBACK_DRAIN_MARGIN`
            // below the cap, so this needs more rows to scroll in one read than
            // the margin covers (e.g. `CSI Ps S` with a huge parameter).
            if history_after >= self.grid_history_cap() {
                self.history_overrun = true;
            }
        }

        self.dirty = true;
    }

    /// The images to draw over the screen as it is shown now (scrolled back
    /// or not). Positions are screen cells and may lie partly off screen.
    pub fn image_draws(&self) -> Vec<ImageDraw> {
        self.graphics.draws(&self.term)
    }

    /// The images to draw over a scroll-back view of this terminal, whose
    /// rows show the backing file's bytes as `rows` say (see
    /// [`graphics::scrollback`]). Positions are the view's cells and may lie
    /// partly outside it.
    pub fn scrollback_image_draws(&self, rows: &[ViewRow]) -> Vec<ImageDraw> {
        self.graphics.scrollback_draws(rows)
    }

    /// The scroll-back view was loaded from the backing file as
    /// [`Self::write_backing_file_tail`] last left it: its images are the
    /// ones of that tail until it is loaded again, whatever tails are written
    /// and cut meanwhile.
    pub fn scrollback_view_loaded(&mut self) {
        self.graphics.view_loaded();
    }

    /// The images the program holds, placed or not (see
    /// [`TerminalGraphics::held_images`]).
    pub fn held_images(&self) -> Vec<std::sync::Arc<graphics::image::ImageData>> {
        self.graphics.held_images()
    }

    /// The outer terminal's graphics, as this terminal was told of them.
    pub fn graphics_host(&self) -> &GraphicsHost {
        self.graphics.host()
    }

    /// Resize the terminal.
    ///
    /// Scrollback is streamed to the backing file as complete *logical* lines.
    /// A resize perturbs the visible/history boundary and — on a width change —
    /// re-wraps already-persisted content, changing its physical row count.
    /// Reconciliation depends on *why* history changed:
    ///
    /// * Pure height change (no reflow): physical rows are still valid, so leave
    ///   `synced_history_lines` alone. A shrink pushes the top rows into
    ///   scrollback — new content the next flush writes (no loss). A grow pulls
    ///   rows back onto the screen; the `current <= synced` flush guard suppresses
    ///   them until genuinely new lines scroll off (no duplicates).
    ///
    /// * Width change (reflow): the physical count is meaningless now, but the
    ///   logical line count is invariant under re-wrapping. Re-derive
    ///   `synced_history_lines` from `synced_logical_lines` by walking the
    ///   reflowed history (a cheap flag-only scan, no I/O) so the next flush
    ///   appends exactly the logical lines not yet persisted — width spill
    ///   included, re-wraps excluded. (Deferred if the alternate screen is up,
    ///   since the primary grid isn't the one in view.)
    pub fn resize(&mut self, cols: u16, rows: u16) {
        if cols != self.cols || rows != self.rows {
            let cols_changed = cols != self.cols;
            if cols < self.cols {
                self.graphics.narrowing(&mut self.term, usize::from(cols));
            }
            self.cols = cols;
            self.rows = rows;
            let size = TermSize::new(cols as usize, rows as usize);
            self.term.resize(size);

            if cols_changed {
                if self.term.mode().contains(TermMode::ALT_SCREEN) {
                    // The grid in view is the alt screen (no scrollback); the
                    // primary grid reflowed underneath. Re-anchor on alt exit.
                    self.pending_reflow_resync = true;
                } else {
                    self.resync_after_reflow();
                }
            }

            self.dirty = true;
        }
    }

    /// Rebuild `synced_history_lines` (physical rows) after a width reflow
    /// invalidated the physical row count.
    ///
    /// The logical-line position the pointer sat at (`synced_logical_lines`) is
    /// invariant under re-wrapping, so we walk the reflowed history oldest→newest
    /// counting complete logical lines until we've re-reached that position, and
    /// set the physical pointer to the rows consumed. A flag-only scan (no
    /// allocation, no I/O). If a simultaneous grow pulled rows back onto the
    /// screen so history now holds fewer logical lines, the pointer lands at the
    /// end of what remains; those lines may then be re-written (a bounded
    /// duplicate) when they scroll off again — never lost.
    fn resync_after_reflow(&mut self) {
        use alacritty_terminal::grid::Dimensions;

        let history = self.term.grid().history_size();
        let target = self.synced_logical_lines;
        let mut logical_seen = 0usize;
        let mut synced = 0usize;
        let mut k = 0usize;
        while k < history && logical_seen < target {
            let line_idx = -((history - k) as i32);
            if !self.row_wraps(Line(line_idx)) {
                logical_seen += 1;
                synced = k + 1;
            }
            k += 1;
        }
        self.synced_history_lines = synced;
        self.synced_logical_lines = logical_seen;
    }

    /// Get current dimensions
    pub fn size(&self) -> (u16, u16) {
        (self.cols, self.rows)
    }

    /// Check if content has changed
    pub fn is_dirty(&self) -> bool {
        self.dirty
    }

    /// Mark as clean after rendering
    #[cfg(test)]
    pub fn mark_clean(&mut self) {
        self.dirty = false;
    }

    /// Get the cursor position (column, row)
    pub fn cursor_position(&self) -> (u16, u16) {
        let cursor = self.term.grid().cursor.point;
        (cursor.column.0 as u16, cursor.line.0 as u16)
    }

    /// Check if cursor is visible
    pub fn cursor_visible(&self) -> bool {
        // DECTCEM (`CSI ? 25 l` / `h`): full-screen programs hide the cursor
        // while they draw, and some for good.
        self.term.mode().contains(TermMode::SHOW_CURSOR)
    }

    /// Snapshot of the cursor row's text content as a plain string.
    ///
    /// Used by the `terminal_output` plugin hook so listeners (e.g.
    /// the Orchestrator agent state machine) can match prompt patterns
    /// without a separate readback API. Returns cells `[0..cursor_col)`
    /// of the cursor row so a legitimate trailing space typed by the
    /// program (typical for prompts like `"... (Y/n): "`) is
    /// preserved while the unwritten right-edge padding past the
    /// cursor is dropped. Falls back to trimming the whole row when
    /// the cursor has wrapped to the start of a freshly-allocated
    /// next row (col == 0): the visible content lives one row up,
    /// and the trailing space ambiguity doesn't apply (a wrap means
    /// the line was full).
    pub fn last_visible_line(&self) -> String {
        let (col, row) = self.cursor_position();
        if row >= self.rows {
            return String::new();
        }
        if col == 0 && row > 0 {
            // Cursor wrapped to a fresh row; the meaningful prompt
            // content sits on the row above. Take that row whole and
            // strip any right-edge padding from it.
            let cells = self.get_line(row - 1);
            let mut s: String = cells.iter().map(|cell| cell.c).collect();
            let trimmed_len = s.trim_end_matches(' ').len();
            s.truncate(trimmed_len);
            return s;
        }
        let cells = self.get_line(row);
        let take = (col as usize).min(cells.len());
        cells.iter().take(take).map(|cell| cell.c).collect()
    }

    /// Get a line of content for rendering
    ///
    /// Colors are palette indices (0-255), RGB, or None for the pane default.
    /// Accounts for scroll offset (display_offset) when accessing lines.
    pub fn get_line(&self, row: u16) -> Vec<TerminalCell> {
        use alacritty_terminal::index::{Column, Line};
        use alacritty_terminal::term::cell::Flags;

        let grid = self.term.grid();
        let display_offset = grid.display_offset();

        // Adjust line index for scroll offset
        // When scrolled up by N lines, row 0 should show content from N lines back in history
        let line = Line(row as i32 - display_offset as i32);

        // Check if line is in valid range (use rows as the limit)
        if row >= self.rows {
            return vec![TerminalCell::default(); self.cols as usize];
        }

        let row_data = &grid[line];
        let mut cells = Vec::with_capacity(self.cols as usize);

        for col in 0..self.cols as usize {
            let cell = &row_data[Column(col)];
            let c = cell.c;

            if graphics::is_image_cell(c) {
                // A piece of an image, drawn over the cell by the frame.
                cells.push(TerminalCell {
                    bg: self.cell_color(&cell.bg),
                    ..TerminalCell::default()
                });
                continue;
            }

            let fg = self.cell_color(&cell.fg);
            let bg = self.cell_color(&cell.bg);

            // Check flags
            let flags = cell.flags;
            let bold = flags.contains(Flags::BOLD);
            let dim = flags.contains(Flags::DIM);
            let italic = flags.contains(Flags::ITALIC);
            let underline = flags.contains(Flags::UNDERLINE);
            let inverse = flags.contains(Flags::INVERSE);

            let marks: String = cell
                .zerowidth()
                .map(|z| z.iter().collect())
                .unwrap_or_default();
            cells.push(TerminalCell {
                c,
                marks,
                fg,
                bg,
                bold,
                dim,
                italic,
                underline,
                inverse,
            });
        }

        cells
    }

    /// The screen as it is now (not scrolled back) as plain text, for
    /// searching it: one entry per logical line, the rows a wrap continues
    /// joined, wide characters' spacer cells and right-edge padding left out.
    pub fn screen_lines(&self) -> Vec<String> {
        self.screen_lines_from(0)
    }

    /// What the program shows where it waits for input, as
    /// [`Self::screen_lines`] gives it: the screen from the line the cursor
    /// is on down (what a shell printed before its prompt is history, and a
    /// full-screen program parks the cursor at the top of what it asks); all
    /// of it while the cursor is hidden.
    pub fn input_lines(&self) -> Vec<String> {
        if !self.cursor_visible() {
            return self.screen_lines();
        }
        let mut row = self.cursor_position().1.min(self.rows.saturating_sub(1));
        while row > 0 && self.row_wraps(Line(row as i32 - 1)) {
            row -= 1;
        }
        self.screen_lines_from(row)
    }

    fn screen_lines_from(&self, first: u16) -> Vec<String> {
        use alacritty_terminal::term::cell::Flags;
        let grid = self.term.grid();
        let rows = self.rows as i32;
        let mut lines = Vec::new();
        let mut line = String::new();
        for row in first as i32..rows {
            let cells = &grid[Line(row)];
            for col in 0..self.cols as usize {
                let cell = &cells[Column(col)];
                if !cell
                    .flags
                    .intersects(Flags::WIDE_CHAR_SPACER | Flags::LEADING_WIDE_CHAR_SPACER)
                {
                    line.push(graphics::plain_char(cell.c));
                }
            }
            if !self.row_wraps(Line(row)) || row + 1 == rows {
                lines.push(line.trim_end().to_string());
                line.clear();
            }
        }
        lines
    }

    /// [`Self::screen_lines`] in their colors: each logical line as the
    /// backing file holds one, its styles as SGR escape codes.
    pub fn screen_styled_lines(&self) -> Vec<String> {
        let rows = self.rows as i32;
        let mut lines = Vec::new();
        let mut start = 0;
        for row in 0..rows {
            if self.row_wraps(Line(row)) && row + 1 < rows {
                continue;
            }
            let mut out = Vec::new();
            if self
                .write_logical_line(&mut out, (start..=row).map(Line))
                .is_ok()
            {
                let mut line = String::from_utf8_lossy(&out).into_owned();
                line.truncate(line.trim_end_matches('\n').len());
                lines.push(line);
            }
            start = row + 1;
        }
        lines
    }

    /// Get all visible content as a string (for testing/debugging)
    pub fn content_string(&self) -> String {
        let mut result = String::new();
        for row in 0..self.rows {
            let line = self.get_line(row);
            for cell in line {
                result.push(cell.c);
            }
            result.push('\n');
        }
        result
    }

    /// Get the number of scrollback history lines
    pub fn history_size(&self) -> usize {
        use alacritty_terminal::grid::Dimensions;
        self.term.grid().history_size()
    }

    /// How many times the program rang the bell.
    pub fn bells(&self) -> u64 {
        self.bells.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Get the title (if set by escape sequence)
    pub fn title(&self) -> &str {
        &self.terminal_title
    }

    /// Scroll to the bottom of the terminal (display offset = 0)
    /// Used when re-entering terminal mode from scrollback view
    pub fn scroll_to_bottom(&mut self) {
        self.term.scroll_display(Scroll::Bottom);
        self.dirty = true;
    }

    // =========================================================================
    // Terminal mode flags
    // =========================================================================

    /// Check if the terminal is in alternate screen mode.
    /// Programs like vim, less, htop use alternate screen.
    pub fn is_alternate_screen(&self) -> bool {
        self.term.mode().contains(TermMode::ALT_SCREEN)
    }

    /// Check if the terminal wants mouse events reported.
    /// Returns true if any mouse reporting mode is enabled.
    pub fn wants_mouse_events(&self) -> bool {
        let mode = self.term.mode();
        mode.intersects(
            TermMode::MOUSE_REPORT_CLICK | TermMode::MOUSE_MOTION | TermMode::MOUSE_DRAG,
        )
    }

    /// Check if the terminal wants ALL motion reported (DECSET 1003).
    /// Click-only (1000) and button-drag (1002) modes must not receive
    /// buttonless motion events.
    pub fn wants_mouse_motion(&self) -> bool {
        self.term.mode().contains(TermMode::MOUSE_MOTION)
    }

    /// Check if SGR mouse encoding is enabled (modern mouse protocol).
    pub fn uses_sgr_mouse(&self) -> bool {
        self.term.mode().contains(TermMode::SGR_MOUSE)
    }

    /// Check if alternate scroll mode is enabled.
    /// When enabled, scroll wheel should be sent as up/down arrow keys.
    pub fn uses_alternate_scroll(&self) -> bool {
        self.term.mode().contains(TermMode::ALTERNATE_SCROLL)
    }

    /// Check if application cursor keys mode (DECCKM) is enabled.
    /// Programs like less, git log set this mode so that arrow keys
    /// send `\x1bOA` (SS3) instead of `\x1b[A` (CSI).
    pub fn is_app_cursor(&self) -> bool {
        self.term.mode().contains(TermMode::APP_CURSOR)
    }

    /// The kitty keyboard protocol flags the child has pushed, which decide
    /// how keys are encoded for it (see `pty::kitty_encoded_key`). Empty
    /// for a child that never enabled the protocol.
    pub fn kitty_key_flags(&self) -> super::pty::KittyKeyFlags {
        use super::pty::KittyKeyFlags as F;
        let mode = self.term.mode();
        [
            (TermMode::DISAMBIGUATE_ESC_CODES, F::DISAMBIGUATE),
            (TermMode::REPORT_EVENT_TYPES, F::REPORT_EVENT_TYPES),
            (TermMode::REPORT_ALTERNATE_KEYS, F::REPORT_ALTERNATE_KEYS),
            (TermMode::REPORT_ALL_KEYS_AS_ESC, F::REPORT_ALL_KEYS),
            (TermMode::REPORT_ASSOCIATED_TEXT, F::REPORT_ASSOCIATED_TEXT),
        ]
        .into_iter()
        .filter(|(term_mode, _)| mode.contains(*term_mode))
        .fold(F::empty(), |flags, (_, flag)| flags | flag)
    }

    /// Check if the child asked for bracketed paste (DECSET 2004).
    ///
    /// Every line editor worth the name — bash/zsh/fish's readline, and the
    /// input box of a TUI like an agent CLI — turns this on so it can tell a
    /// paste apart from typing. Text sent to such a child *without* the
    /// `ESC [ 200 ~` … `ESC [ 201 ~` wrapper is read as keystrokes: each
    /// newline is an Enter that submits the line before it, so a multi-line
    /// paste runs (or sends) every line but the last and only the tail is
    /// left on the input line.
    pub fn is_bracketed_paste(&self) -> bool {
        self.term.mode().contains(TermMode::BRACKETED_PASTE)
    }

    // =========================================================================
    // Incremental scrollback streaming
    // =========================================================================

    /// Flush newly scrolled-off scrollback to the writer as complete logical
    /// lines, returning the number of logical lines written.
    ///
    /// Call after `process_output()` (and before reading the backing file) to
    /// incrementally persist scrollback. Rows that alacritty wrapped (`WRAPLINE`)
    /// are joined into one unwrapped logical line, so the backing file stores
    /// logical lines — the editor then soft-wraps them to whatever width the
    /// scroll-back view happens to be, instead of being frozen at the width they
    /// were captured. Only logical lines that have *fully* scrolled into history
    /// are written; a trailing line still continuing into the visible screen is
    /// left for a later flush, keeping the file on a logical-line boundary.
    pub fn flush_new_scrollback<W: Write>(&mut self, writer: &mut W) -> io::Result<usize> {
        use alacritty_terminal::grid::Dimensions;

        if self.history_overrun {
            // The emulator dropped rows before we streamed them, so the pointer
            // no longer refers to the rows it was set against. Restart the epoch:
            // re-emit everything still in history (bounded duplication) rather
            // than skip past it (unbounded loss).
            tracing::warn!(
                "Terminal scrollback overran the grid's {}-row cap; re-streaming \
                 the surviving history (some lines may be duplicated or lost)",
                self.grid_history_cap()
            );
            self.synced_history_lines = 0;
            self.synced_logical_lines = 0;
            self.history_overrun = false;
        }

        let history = self.term.grid().history_size();
        if history <= self.synced_history_lines {
            // Nothing new — but history may still sit above the retained window
            // (an in-progress wrapped line can block a trim), so still try.
            self.trim_synced_history();
            return Ok(0);
        }

        // History rows oldest→newest map to k = 0..history via line index
        // -(history - k); -history is oldest, -1 is newest (just above visible).
        // Write every complete logical line past the pointer, advancing the
        // pointer only past lines actually written — so a line is never skipped,
        // i.e. never lost. (A grow that rewinds the boundary may re-write a
        // bounded handful of lines; duplication is the accepted trade-off.)
        let mut written = 0usize;
        let mut line_start = self.synced_history_lines;
        let mut k = self.synced_history_lines;
        while k < history {
            let line_idx = -((history - k) as i32);
            if self.row_wraps(Line(line_idx)) {
                // Logical line continues onto the next row.
                k += 1;
                continue;
            }
            // Row k ends a logical line spanning rows [line_start ..= k].
            let lines = (line_start..=k).map(|j| Line(-((history - j) as i32)));
            let (len, rows) = self.write_logical_line(writer, lines)?;
            self.graphics
                .scrollback_written(self.scrollback_write_at, rows, len);
            self.scrollback_write_at += len as u64 + 1;
            written += 1;
            self.synced_logical_lines += 1;
            k += 1;
            self.synced_history_lines = k;
            line_start = k;
        }
        // Any rows past `synced_history_lines` form an incomplete logical line
        // (its final row wraps into the visible screen); leave them uncommitted.
        self.trim_synced_history();
        Ok(written)
    }

    /// The grid's hard history cap — the retained window plus staging margin.
    fn grid_history_cap(&self) -> usize {
        self.scrollback_lines
            .saturating_add(SCROLLBACK_DRAIN_MARGIN)
    }

    /// Drop history rows past the retained window, keeping `synced_history_lines`
    /// anchored to the oldest surviving row.
    ///
    /// This is what makes streaming survive a saturated emulator. The flush
    /// pointer counts rows from the oldest surviving row, so an eviction the
    /// emulator performs on its own silently shifts every index — and since
    /// `history_size()` is pinned at the cap once saturated, the
    /// `history <= synced_history_lines` guard would then be true forever and
    /// streaming would stop for the rest of the session (fresh#2820). Evicting
    /// here instead keeps the two in step: we drop `n` rows and subtract `n`, so
    /// the pointer keeps pointing at the same row and the guard keeps releasing
    /// newly scrolled lines.
    ///
    /// Only rows already written to the backing file are dropped, so trimming
    /// can never discard unstreamed scrollback.
    fn trim_synced_history(&mut self) {
        use alacritty_terminal::grid::Dimensions;

        let history = self.term.grid().history_size();
        let excess = history.saturating_sub(self.scrollback_lines);
        let drop = excess.min(self.synced_history_lines);
        if drop == 0 {
            return;
        }

        // `update_history` shrinks from the oldest end and also sets the cap, so
        // restore the cap afterwards to keep the staging margin available.
        let cap = self.grid_history_cap();
        self.term.grid_mut().update_history(history - drop);
        self.term.grid_mut().update_history(cap);
        self.synced_history_lines -= drop;
    }

    /// Append the visible screen content to the writer as logical lines,
    /// returning the number of in-history rows that were *prepended* to the
    /// first visible logical line (see below).
    ///
    /// Call this when exiting terminal mode (or saving a session) to add the
    /// current screen to the backing file. Wrapped rows are joined like
    /// `flush_new_scrollback`, but every visible row is emitted (including the
    /// trailing logical line and blank rows) so the scroll-back viewport can
    /// anchor to the start of this block and line up with the live PTY frame.
    /// The block is temporary — re-entering terminal mode truncates the file
    /// back to `backing_file_history_end`.
    ///
    /// # Complete capture of an in-progress wrapped line (fresh#2649)
    ///
    /// When a single logical line is taller than the pane, its earlier wrapped
    /// rows scroll into grid history while its terminator is still on screen.
    /// `flush_new_scrollback` deliberately leaves such an *in-progress* line
    /// uncommitted (the file must end on a logical-line boundary), so those
    /// in-history rows are captured by NEITHER path and are lost — the leading
    /// characters of the line become unreachable at any scroll position and
    /// vanish on session save.
    ///
    /// To fix this, when the first visible row continues a logical line whose
    /// head is in grid history (`row_wraps(Line(-1))`), we walk backward
    /// through history to the logical-line start and *prepend* those rows to
    /// the first emitted logical line, so the FULL line reaches the backing
    /// file. The returned count lets the caller offset the scroll-back anchor
    /// past the prepended rows so the exit frame still lands on the live grid's
    /// row 0.
    pub fn append_visible_screen<W: Write>(&self, writer: &mut W) -> io::Result<PrependedHead> {
        self.append_visible_screen_images(writer)
            .map(|(head, _)| head)
    }

    /// [`Self::append_visible_screen`], also saying what image cells the
    /// lines written have, by where they start in what was written.
    fn append_visible_screen_images<W: Write>(
        &self,
        writer: &mut W,
    ) -> io::Result<(PrependedHead, ScrollbackImages)> {
        use alacritty_terminal::grid::Dimensions;

        let rows = self.rows as i32;

        // Detect an in-progress logical line whose head is in grid history.
        // `row_wraps(Line(-1))` means the last history row continues into
        // visible row 0, i.e. row 0 is a continuation of a still-in-progress
        // line. Walk upward while each further-back row also wraps into the
        // one below it (and still exists in history) to find the line start.
        let history = self.term.grid().history_size();
        let mut prefix_rows = 0usize;
        if rows > 0 && history > 0 && self.row_wraps(Line(-1)) {
            prefix_rows = 1;
            while prefix_rows < history && self.row_wraps(Line(-((prefix_rows + 1) as i32))) {
                prefix_rows += 1;
            }
        }

        let mut start = 0i32;
        let mut row = 0i32;
        let mut first_logical = true;
        let mut prefix_bytes = 0usize;
        let mut written = 0u64;
        let mut images = ScrollbackImages::default();
        while row < rows {
            if self.row_wraps(Line(row)) && row + 1 < rows {
                row += 1;
                continue;
            }
            let visible = (start..=row).map(Line);
            let (len, rows) = if first_logical && prefix_rows > 0 {
                // The first visible logical line continues a line whose head
                // rows are in history (oldest, `-prefix_rows`, to newest,
                // `-1`); prepend them so the full line is stored. Everything
                // before the first visible row is prepended in-history
                // content: the byte where that row starts (relative to the
                // line start in the backing file) is the first cell of the
                // live grid's row 0.
                let head = (1..=prefix_rows).rev().map(|j| Line(-(j as i32)));
                let (len, rows) = self.write_logical_line(writer, head.chain(visible))?;
                prefix_bytes = rows[prefix_rows].start;
                (len, rows)
            } else {
                self.write_logical_line(writer, visible)?
            };
            images.insert(written, rows, len);
            written += len as u64 + 1;
            first_logical = false;
            row += 1;
            start = row;
        }
        Ok((
            PrependedHead {
                rows: prefix_rows,
                bytes: prefix_bytes,
            },
            images,
        ))
    }

    /// True if the last cell of `line` carries the `WRAPLINE` flag, i.e. the row
    /// is a soft-wrap continuation point (the logical line continues on the next
    /// physical row).
    fn row_wraps(&self, line: Line) -> bool {
        use alacritty_terminal::term::cell::Flags;
        if self.cols == 0 {
            return false;
        }
        let grid = self.term.grid();
        grid[line][Column(self.cols as usize - 1)]
            .flags
            .contains(Flags::WRAPLINE)
    }

    /// Write grid rows `lines` (history or screen, in order) as one joined
    /// logical line. Returns the length of the text written (without the
    /// line ending) and where each row starts in it, with its image cells.
    fn write_logical_line<W: Write>(
        &self,
        writer: &mut W,
        lines: impl Iterator<Item = Line>,
    ) -> io::Result<(usize, Vec<WrittenRow>)> {
        let mut sgr = SgrState::default();
        let mut out = String::with_capacity(self.cols as usize * 2);
        let mut rows = Vec::new();
        for line in lines {
            rows.push(WrittenRow {
                start: out.len(),
                images: self.graphics.row_images(&self.term, line),
            });
            self.append_row_cells(line, &mut sgr, &mut out);
        }
        Self::finish_logical_line(&mut out, &sgr);
        writeln!(writer, "{}", out)?;
        Ok((out.len(), rows))
    }

    /// Close out an in-progress logical line: emit a final SGR reset if any
    /// style is active, then trim trailing blanks (color codes are preserved).
    fn finish_logical_line(out: &mut String, sgr: &SgrState) {
        if sgr.has_style() {
            out.push_str("\x1b[0m");
        }
        let trimmed_len = out.trim_end_matches([' ', '\0']).len();
        out.truncate(trimmed_len);
    }

    /// Append all cells of one grid row to `out`, threading the SGR state so a
    /// joined logical line carries continuous colors across wrapped rows and
    /// only resets once at the end. Palette colors are written as palette
    /// numbers and RGB as truecolor, so the buffer renderer (see
    /// `src/primitives/ansi.rs`) reads back the colors the live screen drew.
    fn append_row_cells(&self, line: Line, sgr: &mut SgrState, out: &mut String) {
        use alacritty_terminal::term::cell::Flags;

        let grid = self.term.grid();
        let row_data = &grid[line];

        for col in 0..self.cols as usize {
            let cell = &row_data[Column(col)];
            // A wide character fills two columns, and the second is a spacer
            // cell holding a blank. So is the last column of a row whose next
            // character was too wide to fit and wrapped. Neither is text:
            // written out, every CJK character in the scrollback gained a
            // space after it (sinelaw/fresh#3235).
            if cell
                .flags
                .intersects(Flags::WIDE_CHAR_SPACER | Flags::LEADING_WIDE_CHAR_SPACER)
            {
                continue;
            }
            let fg = self.cell_color(&cell.fg);
            let bg = self.cell_color(&cell.bg);
            let flags = cell.flags;
            let bold = flags.contains(Flags::BOLD);
            let dim = flags.contains(Flags::DIM);
            let italic = flags.contains(Flags::ITALIC);
            let underline = flags.contains(Flags::UNDERLINE);

            let fg_changed = fg != sgr.fg;
            let bg_changed = bg != sgr.bg;
            let bold_changed = bold != sgr.bold;
            let dim_changed = dim != sgr.dim;
            let italic_changed = italic != sgr.italic;
            let underline_changed = underline != sgr.underline;

            if fg_changed
                || bg_changed
                || bold_changed
                || dim_changed
                || italic_changed
                || underline_changed
            {
                let mut codes: Vec<String> = Vec::new();

                // A turned-off attribute requires a full reset + reapply.
                if (sgr.bold && !bold)
                    || (sgr.dim && !dim)
                    || (sgr.italic && !italic)
                    || (sgr.underline && !underline)
                {
                    codes.push("0".to_string());
                    if bold {
                        codes.push("1".to_string());
                    }
                    if dim {
                        codes.push("2".to_string());
                    }
                    if italic {
                        codes.push("3".to_string());
                    }
                    if underline {
                        codes.push("4".to_string());
                    }
                    if let Some(code) = fg.and_then(|c| sgr_color(38, c)) {
                        codes.push(code);
                    }
                    if let Some(code) = bg.and_then(|c| sgr_color(48, c)) {
                        codes.push(code);
                    }
                } else {
                    if bold_changed && bold {
                        codes.push("1".to_string());
                    }
                    if dim_changed && dim {
                        codes.push("2".to_string());
                    }
                    if italic_changed && italic {
                        codes.push("3".to_string());
                    }
                    if underline_changed && underline {
                        codes.push("4".to_string());
                    }
                    if fg_changed {
                        codes.push(
                            fg.and_then(|c| sgr_color(38, c))
                                .unwrap_or_else(|| "39".to_string()),
                        );
                    }
                    if bg_changed {
                        codes.push(
                            bg.and_then(|c| sgr_color(48, c))
                                .unwrap_or_else(|| "49".to_string()),
                        );
                    }
                }

                if !codes.is_empty() {
                    out.push_str(&format!("\x1b[{}m", codes.join(";")));
                }

                sgr.fg = fg;
                sgr.bg = bg;
                sgr.bold = bold;
                sgr.dim = dim;
                sgr.italic = italic;
                sgr.underline = underline;
            }

            out.push(graphics::plain_char(cell.c));
        }
    }

    /// Get the byte offset where scrollback history ends in the backing file.
    ///
    /// Used for truncating the file when re-entering terminal mode
    /// (to remove the visible screen portion).
    pub fn backing_file_history_end(&self) -> u64 {
        self.backing_file_history_end
    }

    /// Set the byte offset where scrollback history ends.
    ///
    /// Call this after flushing scrollback to record the file position.
    pub fn set_backing_file_history_end(&mut self, offset: u64) {
        self.backing_file_history_end = offset;
        self.scrollback_write_at = offset;
    }

    /// The read loop streamed scrollback to the backing file, which is now
    /// `file_len` long. With no tail there, that is where history ends;
    /// with one, the lines wait after it until it is cut out.
    pub fn scrollback_streamed(&mut self, file_len: u64) {
        if self.backing_file_tail_end.is_none() {
            self.backing_file_history_end = file_len;
            self.scrollback_write_at = file_len;
        }
    }

    /// Take the visible-screen tail out of the backing file, if one is there,
    /// keeping whatever scrollback the read loop streamed in after it: the
    /// file is cut back to the history end and those lines appended again.
    /// Costs what was streamed since the tail was written.
    pub fn cut_backing_file_tail(&mut self, file: &mut impl BackingFile) -> io::Result<()> {
        let Some(tail_end) = self.backing_file_tail_end else {
            return Ok(());
        };
        let after = file.read_from(tail_end)?;
        file.truncate(self.backing_file_history_end)?;
        self.backing_file_tail_end = None;
        file.append(&after)?;
        self.backing_file_history_end += after.len() as u64;
        Ok(())
    }

    /// Bring the backing file up to date with the screen as it is now: the
    /// old tail cut out, every line that has scrolled off written, and the
    /// visible screen after them as the new tail. For scroll-back entry and
    /// workspace checkpoints. Returns what [`Self::append_visible_screen`]
    /// returns.
    pub fn write_backing_file_tail(
        &mut self,
        file: &mut impl BackingFile,
    ) -> io::Result<PrependedHead> {
        self.cut_backing_file_tail(file)?;
        self.scrollback_write_at = file.size()?;
        let mut scrollback = Vec::new();
        self.flush_new_scrollback(&mut scrollback)?;
        file.append(&scrollback)?;
        self.backing_file_history_end = file.size()?;
        self.scrollback_write_at = self.backing_file_history_end;
        let mut screen = Vec::new();
        let (head, images) = self.append_visible_screen_images(&mut screen)?;
        self.graphics
            .tail_written(self.backing_file_history_end, images);
        // Claimed before it is written: a part-written tail is cut off too
        self.backing_file_tail_end = Some(u64::MAX);
        let appended = file.append(&screen);
        // Where it ends, even part-written, so scrollback the read loop
        // streams after it is kept when it is cut
        if let Ok(end) = file.size() {
            self.backing_file_tail_end = Some(end);
        }
        appended?;
        Ok(head)
    }

    /// Get the number of scrollback lines that have been synced to the backing file.
    pub fn synced_history_lines(&self) -> usize {
        self.synced_history_lines
    }

    /// Reset sync state (e.g., when starting fresh or after truncation).
    #[cfg(test)]
    pub fn reset_sync_state(&mut self) {
        self.synced_history_lines = 0;
        self.synced_logical_lines = 0;
        self.pending_reflow_resync = false;
        self.backing_file_history_end = 0;
        self.backing_file_tail_end = None;
        self.scrollback_write_at = 0;
    }
}

/// A single cell in the terminal grid
#[derive(Debug, Clone)]
pub struct TerminalCell {
    /// The character
    pub c: char,
    /// Zero-width characters riding on it: combining marks such as Hebrew
    /// vowel points (niqqud) and Arabic harakat. Empty for most cells.
    pub marks: String,
    /// Foreground color; None is the pane's default
    pub fg: Option<Color>,
    /// Background color; None is the pane's default
    pub bg: Option<Color>,
    /// Bold flag
    pub bold: bool,
    /// Dim (faint) flag — SGR 2
    pub dim: bool,
    /// Italic flag
    pub italic: bool,
    /// Underline flag
    pub underline: bool,
    /// Inverse video flag
    pub inverse: bool,
}

impl Default for TerminalCell {
    fn default() -> Self {
        Self {
            c: ' ',
            marks: String::new(),
            fg: None,
            bg: None,
            bold: false,
            dim: false,
            italic: false,
            underline: false,
            inverse: false,
        }
    }
}

/// Running SGR (color/attribute) state while serializing a logical line, so a
/// joined line carries continuous styling across wrapped rows and resets once.
#[derive(Default)]
struct SgrState {
    fg: Option<Color>,
    bg: Option<Color>,
    bold: bool,
    dim: bool,
    italic: bool,
    underline: bool,
}

impl SgrState {
    fn has_style(&self) -> bool {
        self.fg.is_some()
            || self.bg.is_some()
            || self.bold
            || self.dim
            || self.italic
            || self.underline
    }
}

/// The standard 256-color palette: the 16 ANSI colors every client draws
/// them in, the 6x6x6 cube and the 24 grays.
fn standard_color(idx: u8) -> (u8, u8, u8) {
    let idx = idx as usize;
    if idx < 16 {
        super::colors::ANSI_PALETTE[idx]
    } else if idx < 232 {
        let idx = idx - 16;
        let r = (idx / 36) * 51;
        let g = ((idx / 6) % 6) * 51;
        let b = (idx % 6) * 51;
        (r as u8, g as u8, b as u8)
    } else {
        let gray = (idx - 232) * 10 + 8;
        (gray as u8, gray as u8, gray as u8)
    }
}

/// The editor color for an emulator color. Palette colors (named 0-15 and
/// indexed 0-255) stay palette numbers, so the host terminal draws them with
/// its own palette, as tmux does; the GUI and web front ends resolve them
/// with their own tables. Only truecolor is RGB. The emulator's default
/// colors are None, the pane's default.
fn to_editor_color(color: &alacritty_terminal::vte::ansi::Color) -> Option<Color> {
    use alacritty_terminal::vte::ansi::Color as Ansi;

    match *color {
        Ansi::Spec(rgb) => Some(Color::Rgb(rgb.r, rgb.g, rgb.b)),
        Ansi::Indexed(idx) => Some(Color::Indexed(idx)),
        // Black..=BrightWhite are 0-15; the rest (Foreground, Background,
        // Cursor, the dim variants) are not palette entries.
        Ansi::Named(named) => {
            let idx = named as usize;
            (idx < 16).then_some(Color::Indexed(idx as u8))
        }
    }
}

/// The SGR parameters selecting `color` as foreground (`base` 38) or
/// background (48); None for a color the terminal never produces.
fn sgr_color(base: u8, color: Color) -> Option<String> {
    match color {
        Color::Indexed(n) => Some(format!("{base};5;{n}")),
        Color::Rgb(r, g, b) => Some(format!("{base};2;{r};{g};{b}")),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_terminal_state_new() {
        let state = TerminalState::new(80, 24);
        assert_eq!(state.size(), (80, 24));
        assert!(state.is_dirty());
    }

    /// SGR 2 must survive the grid: alacritty records it as `Flags::DIM`, and
    /// both readback paths — the live cell grid and the ANSI serialization
    /// used for scrollback — have to carry it, or dim text renders at full
    /// brightness and is indistinguishable from normal text (issue #3123).
    #[test]
    fn dim_attribute_survives_the_grid() {
        let mut state = TerminalState::new(40, 4);
        state.process_output(b"\x1b[2mDIM\x1b[0m|\x1b[1mBOLD\x1b[0m|PLAIN");

        let cells = state.get_line(0);
        // "DIM" is dim and not bold; "BOLD" is bold and not dim.
        for (i, c) in "DIM".chars().enumerate() {
            assert_eq!(cells[i].c, c);
            assert!(cells[i].dim, "cell {i} lost its dim attribute");
            assert!(!cells[i].bold);
        }
        assert!(!cells[3].dim, "the reset after DIM was not honoured");
        for (i, c) in "BOLD".chars().enumerate() {
            let cell = &cells[4 + i];
            assert_eq!(cell.c, c);
            assert!(cell.bold);
            assert!(!cell.dim);
        }

        // The serialized form emits `ESC[2m` — the same shape bold already
        // got, which is what made the loss specific to SGR 2.
        let mut out = Vec::new();
        state
            .append_visible_screen(&mut out)
            .expect("serialization failed");
        let text = String::from_utf8(out).expect("not utf-8");
        let first = text.lines().next().unwrap_or_default();
        assert!(
            first.contains("\x1b[2m") && first.contains("DIM"),
            "dim was dropped on serialization: {first:?}"
        );
        assert!(first.contains("\x1b[1m"), "bold regressed: {first:?}");
    }

    /// The screen in its colors, line for line with its plain text.
    #[test]
    fn the_screen_comes_in_its_colors_too() {
        let mut state = TerminalState::new(10, 4);
        state.process_output(b"\x1b[1;31mred\x1b[0m plain\r\n0123456789abc\r\nend");
        let plain = state.screen_lines();
        let styled = state.screen_styled_lines();
        assert_eq!(plain.len(), styled.len());
        assert_eq!(plain[0], "red plain");
        assert!(
            styled[0].contains("\x1b[") && styled[0].contains("red"),
            "{:?}",
            styled[0]
        );
        assert_eq!(styled[1], "0123456789abc", "a wrapped line is one line");
        assert_eq!(styled[2], "end");
    }

    #[test]
    fn test_terminal_process_output() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"Hello, World!");
        let content = state.content_string();
        assert!(content.contains("Hello, World!"));
    }

    #[test]
    fn osc_activity_none_until_a_marker_is_seen() {
        let mut state = TerminalState::new(80, 24);
        assert_eq!(state.osc_activity(), None);
        // Plain output (even with an unrelated OSC title) is not a marker.
        state.process_output(b"ls -la\r\n\x1b]0;bash\x07done\r\n");
        assert_eq!(state.osc_activity(), None);
    }

    #[test]
    fn osc_133_command_markers_drive_running_state() {
        let mut state = TerminalState::new(80, 24);
        // Command output begins → running.
        state.process_output(b"\x1b]133;C\x07");
        assert_eq!(state.osc_activity(), Some(true));
        // Command finishes (with an exit code) → idle, even though more
        // output (the prompt) follows.
        state.process_output(b"build ok\r\n\x1b]133;D;0\x07\x1b]133;A\x07$ ");
        assert_eq!(state.osc_activity(), Some(false));
        // A fresh command starts again → running.
        state.process_output(b"\x1b]133;C\x07");
        assert_eq!(state.osc_activity(), Some(true));
    }

    #[test]
    fn osc_133_marker_split_across_reads_is_reassembled() {
        let mut state = TerminalState::new(80, 24);
        // The sequence straddles two PTY reads — the scanner is resumable.
        state.process_output(b"\x1b]13");
        state.process_output(b"3;C\x07");
        assert_eq!(state.osc_activity(), Some(true));
    }

    #[test]
    fn osc_9_4_progress_drives_running_state() {
        let mut state = TerminalState::new(80, 24);
        // ST-terminated (ESC \) instead of BEL, active progress → running.
        state.process_output(b"\x1b]9;4;1;40\x1b\\");
        assert_eq!(state.osc_activity(), Some(true));
        // Progress removed → idle.
        state.process_output(b"\x1b]9;4;0\x1b\\");
        assert_eq!(state.osc_activity(), Some(false));
    }

    #[test]
    fn test_terminal_resize() {
        let mut state = TerminalState::new(80, 24);
        state.mark_clean();
        assert!(!state.is_dirty());

        state.resize(100, 30);
        assert_eq!(state.size(), (100, 30));
        assert!(state.is_dirty());
    }

    /// Resize re-anchors `synced_history_lines` to the reflowed grid so the
    /// incremental streamer can't lose/duplicate lines afterwards.
    #[test]
    fn test_resize_reanchors_synced_history() {
        let mut state = TerminalState::new(80, 24);
        for i in 0..200 {
            state.process_output(format!("line {i}\r\n").as_bytes());
        }
        // Drain into the backing-file mirror (a Vec sink).
        let mut sink: Vec<u8> = Vec::new();
        state.flush_new_scrollback(&mut sink).unwrap();
        assert_eq!(state.synced_history_lines(), state.history_size());

        // Widen: reflow shrinks history; counter must follow, not stay stale.
        state.resize(200, 24);
        assert_eq!(state.synced_history_lines(), state.history_size());
        // No phantom "new" lines to flush right after a resize.
        let mut after: Vec<u8> = Vec::new();
        assert_eq!(state.flush_new_scrollback(&mut after).unwrap(), 0);
    }

    /// A pure height *shrink* (cols unchanged) pushes the top visible rows into
    /// scrollback. Those rows are genuinely new history, so the counter must
    /// stay low enough that the next flush writes them — they must not be
    /// dropped. Guards against re-anchoring `synced` on every resize.
    #[test]
    fn test_height_shrink_streams_spilled_rows() {
        let mut state = TerminalState::new(80, 24);
        // Fill the screen (no scroll-off yet) with identifiable rows.
        for i in 0..24 {
            state.process_output(format!("row{i:02}\r\n").as_bytes());
        }
        let mut sink: Vec<u8> = Vec::new();
        state.flush_new_scrollback(&mut sink).unwrap();
        let before = state.synced_history_lines();

        // Shrink height only — alacritty pushes the top rows into history.
        state.resize(80, 10);
        assert!(
            state.history_size() > before,
            "shrink should push rows into history"
        );
        // The spilled rows are new content and must be flushed (not skipped).
        let mut spill: Vec<u8> = Vec::new();
        let written = state.flush_new_scrollback(&mut spill).unwrap();
        assert!(written > 0, "spilled rows must be streamed, got {written}");
    }

    /// A pure height *grow* (cols unchanged) pulls rows from scrollback back
    /// onto the screen. Those rows are already in the backing file, so when
    /// they later scroll off again they must not be streamed a second time.
    #[test]
    fn test_height_grow_does_not_reflow_duplicate() {
        let mut state = TerminalState::new(80, 24);
        for i in 0..100 {
            state.process_output(format!("line {i}\r\n").as_bytes());
        }
        let mut sink: Vec<u8> = Vec::new();
        state.flush_new_scrollback(&mut sink).unwrap();
        let synced_before = state.synced_history_lines();

        // Grow height only: pulls rows from history back onto the screen.
        state.resize(80, 40);
        // Counter is left untouched; the flush guard suppresses the pulled rows.
        assert_eq!(state.synced_history_lines(), synced_before);
        let mut after: Vec<u8> = Vec::new();
        assert_eq!(
            state.flush_new_scrollback(&mut after).unwrap(),
            0,
            "growing height must not re-stream rows already in the backing file"
        );
    }

    // ---- #5 logical-line capture -------------------------------------------

    /// Min/max occurrences of each marker `L{i:05}#` for i in 0..n across the
    /// full captured record `text` (everything streamed plus the final screen).
    fn marker_counts(text: &str, n: usize) -> (usize, usize) {
        let mut min = usize::MAX;
        let mut max = 0;
        for i in 0..n {
            let c = text.matches(&format!("L{i:05}#")).count();
            min = min.min(c);
            max = max.max(c);
        }
        (min, max)
    }

    /// Wide (CJK) characters are written to the scrollback as themselves, not
    /// followed by the blank spacer cell that fills their second column —
    /// including one wrapped to the next row because it did not fit in the
    /// last column (sinelaw/fresh#3235).
    #[test]
    fn test_wide_chars_stored_without_spacer_cells() {
        let mut state = TerminalState::new(9, 24);
        // `ab你好世` is 8 columns, so `界` (2 wide) cannot fit in the 9th and
        // wraps, leaving a leading spacer at the end of the first row.
        state.process_output("你好世界test\r\nab你好世界x\r\n".as_bytes());
        for _ in 0..24 {
            state.process_output(b"y\r\n");
        }
        let mut sink: Vec<u8> = Vec::new();
        state.flush_new_scrollback(&mut sink).unwrap();
        let text = String::from_utf8_lossy(&sink);
        let lines: Vec<&str> = text.lines().take(2).collect();
        assert_eq!(
            lines,
            ["你好世界test", "ab你好世界x"],
            "scrollback:\n{text}"
        );
    }

    /// A wrapped line is stored as ONE unwrapped logical line in the backing
    /// file (not hard-split at the capture width), so the editor can re-wrap it.
    #[test]
    fn test_wrapped_line_stored_as_single_logical_line() {
        let mut state = TerminalState::new(40, 24);
        // ~100 chars at width 40 → wraps to 3 physical rows.
        let long = "X".repeat(100);
        state.process_output(format!("{long}\r\n").as_bytes());
        // Scroll it off the screen.
        for _ in 0..24 {
            state.process_output(b"y\r\n");
        }
        let mut sink: Vec<u8> = Vec::new();
        state.flush_new_scrollback(&mut sink).unwrap();
        let text = String::from_utf8_lossy(&sink);
        let xline = text.lines().find(|l| l.contains("XXXX")).unwrap();
        assert_eq!(
            xline.chars().filter(|&c| c == 'X').count(),
            100,
            "the wrapped line must be rejoined into one 100-char logical line"
        );
    }

    /// The headline scenario: lots of scrollback, then MANY resizes (including
    /// simultaneous width+height changes) with no viewing in between, then a
    /// final capture. Not a single logical line may be lost.
    #[test]
    fn test_no_scrollback_lost_across_many_mixed_resizes() {
        let mut state = TerminalState::new(80, 24);
        let n = 500;
        let mut sink: Vec<u8> = Vec::new();
        // Emit in batches, flushing after each (as the PTY read loop would),
        // and resize between batches — width, height, and both at once.
        let sizes = [
            (120u16, 24u16),
            (60, 30),
            (200, 18),
            (90, 40),
            (50, 22),
            (160, 50),
            (70, 20),
        ];
        for b in 0..n / 20 {
            for i in 0..20 {
                let idx = b * 20 + i;
                // Mix in lines long enough to wrap at the narrow widths.
                let pad = "=".repeat((idx % 90) + 5);
                state.process_output(format!("L{idx:05}# {pad}\r\n").as_bytes());
            }
            state.flush_new_scrollback(&mut sink).unwrap();
            let (w, h) = sizes[b % sizes.len()];
            state.resize(w, h);
        }
        // Capture the residual scrollback + visible screen into the same stream
        // a viewer/session-save would read.
        state.flush_new_scrollback(&mut sink).unwrap();
        state.append_visible_screen(&mut sink).unwrap();
        let text = String::from_utf8_lossy(&sink);

        let (min, max) = marker_counts(&text, n);
        // PRIMARY GOAL: never lose a scrollback line, no matter the resizes.
        assert!(
            min >= 1,
            "lost scrollback line(s): some marker missing (min={min})"
        );
        // Duplication is a tolerated last resort (a grow can overlap the visible
        // tail with committed history) but must stay bounded by the screen height,
        // never unbounded growth.
        assert!(max <= 3, "excessive duplication (max={max})");
    }

    /// `clear` (ESC[3J clears scrollback) must not stall capture: lines printed
    /// afterwards have to keep landing in the backing file, appended after the
    /// scrollback that was already committed.
    #[test]
    fn test_clear_scrollback_resumes_capture() {
        let mut state = TerminalState::new(80, 24);
        let mut sink: Vec<u8> = Vec::new();
        for i in 0..100 {
            state.process_output(format!("OLD{i:04}#\r\n").as_bytes());
        }
        state.flush_new_scrollback(&mut sink).unwrap();
        assert!(state.synced_logical_lines > 0);

        // Clear scrollback (what `clear` emits), then print more.
        state.process_output(b"\x1b[3J\x1b[H\x1b[2J");
        for i in 0..100 {
            state.process_output(format!("NEW{i:04}#\r\n").as_bytes());
        }
        state.flush_new_scrollback(&mut sink).unwrap();
        state.append_visible_screen(&mut sink).unwrap();

        let text = String::from_utf8_lossy(&sink);
        // Old scrollback preserved, AND post-clear output captured (the bug was
        // post-clear output being silently dropped).
        assert!(text.contains("OLD0000#"), "pre-clear scrollback lost");
        assert!(text.contains("NEW0000#"), "post-clear output dropped");
        assert!(text.contains("NEW0090#"), "later post-clear output dropped");
    }

    /// Entering/leaving the alternate screen (vim, less, htop) reports zero
    /// history transiently; it must not be mistaken for a clear, nor cause the
    /// pre-alt-screen scrollback to be re-emitted on exit.
    #[test]
    fn test_alt_screen_roundtrip_no_duplicate() {
        let mut state = TerminalState::new(80, 24);
        let mut sink: Vec<u8> = Vec::new();
        for i in 0..100 {
            state.process_output(format!("BASE{i:04}#\r\n").as_bytes());
        }
        state.flush_new_scrollback(&mut sink).unwrap();

        // Enter alt screen, draw, leave alt screen.
        state.process_output(b"\x1b[?1049h");
        state.process_output(b"full screen app drawing\r\nmore\r\n");
        state.process_output(b"\x1b[?1049l");
        // A couple of new real lines after returning.
        for i in 0..5 {
            state.process_output(format!("AFTER{i:04}#\r\n").as_bytes());
        }
        state.flush_new_scrollback(&mut sink).unwrap();
        state.append_visible_screen(&mut sink).unwrap();

        let text = String::from_utf8_lossy(&sink);
        // No base line duplicated by the alt-screen round trip.
        for i in 0..100 {
            assert!(
                text.matches(&format!("BASE{i:04}#")).count() <= 1,
                "alt-screen round trip duplicated BASE{i:04}"
            );
        }
        assert!(
            text.contains("AFTER0000#"),
            "post-alt-screen output dropped"
        );
    }

    /// Resizing the width *while* the alternate screen is up reflows the hidden
    /// primary grid; the re-anchor is deferred to alt-screen exit. Afterwards,
    /// new output must still be captured (no loss) and the pre-alt scrollback
    /// must not be wholesale re-written.
    #[test]
    fn test_resize_during_alt_screen_then_capture() {
        let mut state = TerminalState::new(80, 24);
        let mut sink: Vec<u8> = Vec::new();
        for i in 0..150 {
            // Lines long enough to wrap differently across the resize.
            let pad = "=".repeat(60);
            state.process_output(format!("PRE{i:04}# {pad}\r\n").as_bytes());
        }
        state.flush_new_scrollback(&mut sink).unwrap();

        // Enter alt screen, resize width (reflows primary underneath), exit.
        state.process_output(b"\x1b[?1049h");
        state.resize(40, 24);
        state.resize(120, 24);
        state.process_output(b"\x1b[?1049l");
        for i in 0..150 {
            state.process_output(format!("POST{i:04}# x\r\n").as_bytes());
        }
        state.flush_new_scrollback(&mut sink).unwrap();
        state.append_visible_screen(&mut sink).unwrap();

        let text = String::from_utf8_lossy(&sink);
        // Post-alt output fully captured (the deferred re-anchor must not skip).
        for i in 0..150 {
            assert!(
                text.contains(&format!("POST{i:04}#")),
                "post-alt output lost POST{i:04}"
            );
        }
        // Pre-alt scrollback preserved and not duplicated en masse.
        for i in 0..150 {
            assert!(
                text.matches(&format!("PRE{i:04}#")).count() <= 2,
                "pre-alt scrollback duplicated PRE{i:04}"
            );
        }
        assert!(text.contains("PRE0000#"), "pre-alt scrollback lost");
    }

    /// `last_visible_line` returns the text on the cursor row, with
    /// the alacritty right-edge padding trimmed. This is the payload
    /// the `terminal_output` plugin hook surfaces to the Orchestrator
    /// state machine for prompt detection.
    #[test]
    fn test_last_visible_line_returns_cursor_row() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"hello\r\nworld");
        // Cursor is now on the second line after writing "world".
        assert_eq!(state.last_visible_line(), "world");
    }

    /// Empty cells past the visible run are stripped, but a single
    /// trailing space typed by the program (typical for prompts like
    /// `"(Y/n): "`) is preserved.
    #[test]
    fn test_last_visible_line_preserves_prompt_trailing_space() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"Continue? (Y/n): ");
        // The literal trailing space is real prompt text, not grid
        // padding past the cursor, so it must survive.
        assert_eq!(state.last_visible_line(), "Continue? (Y/n): ");
    }

    /// A row that has only ever been the right-edge padding renders
    /// as the empty string, not 80 spaces.
    #[test]
    fn test_last_visible_line_blank_row_is_empty() {
        let state = TerminalState::new(80, 24);
        assert_eq!(state.last_visible_line(), "");
    }

    /// Collect the distinct `Line <n>` markers that reached the sink.
    fn persisted_line_numbers(sink: &[u8], upto: usize) -> Vec<usize> {
        let out = String::from_utf8_lossy(sink);
        let seen: std::collections::HashSet<&str> =
            out.lines().map(|l| l.trim_end_matches(' ')).collect();
        (1..=upto)
            .filter(|i| seen.contains(format!("Line {}", i).as_str()))
            .collect()
    }

    /// fresh#2820: once the emulator's grid history saturates, every row that
    /// scrolls in evicts the oldest one, so `history_size()` is pinned at the
    /// cap. `synced_history_lines` counts rows from the *oldest surviving row*,
    /// so those evictions used to shift the origin out from under it and leave
    /// the `history <= synced_history_lines` guard permanently true — streaming
    /// to the backing file stopped for the rest of the session.
    ///
    /// Without the fix this persists only the first `scrollback` lines and then
    /// nothing, forever.
    #[test]
    fn test_flush_streams_past_history_saturation() {
        let scrollback = 50;
        let mut state = TerminalState::with_scrollback(80, 10, scrollback);
        let mut sink: Vec<u8> = Vec::new();

        // Well past saturation, flushing after every line like the PTY reader.
        for i in 1..=400 {
            state.process_output(format!("Line {}\r\n", i).as_bytes());
            state.flush_new_scrollback(&mut sink).unwrap();
        }

        // Everything that has fully scrolled off the 10-row screen must be in
        // the file. Each line ends in a newline, so the last one sits above a
        // blank cursor row and only lines 392..=400 stay visible.
        let persisted = persisted_line_numbers(&sink, 400);
        assert_eq!(
            persisted,
            (1..=391).collect::<Vec<_>>(),
            "every scrolled-off line must reach the backing file across saturation"
        );

        // And the emulator's retained window stays bounded by what we asked for.
        assert!(
            state.history_size() <= scrollback,
            "history {} should be trimmed to the retained window {}",
            state.history_size(),
            scrollback
        );
    }

    /// The same failure at the shipped default: streaming must not stop once a
    /// long-running terminal has emitted `SCROLLBACK_LINES` rows. Guards against
    /// the bug being "fixed" by simply enlarging the window again.
    #[test]
    fn test_flush_streams_past_default_scrollback_window() {
        let mut state = TerminalState::with_scrollback(80, 10, SCROLLBACK_LINES);
        let mut sink: Vec<u8> = Vec::new();
        let total = SCROLLBACK_LINES + 500;

        for i in 1..=total {
            state.process_output(format!("Line {}\r\n", i).as_bytes());
            state.flush_new_scrollback(&mut sink).unwrap();
        }

        let scrolled_off = total - 10;
        let out = String::from_utf8_lossy(&sink);
        let seen: std::collections::HashSet<&str> =
            out.lines().map(|l| l.trim_end_matches(' ')).collect();
        for i in [1, SCROLLBACK_LINES - 1, SCROLLBACK_LINES + 1, scrolled_off] {
            assert!(
                seen.contains(format!("Line {}", i).as_str()),
                "line {} (of {} scrolled off) missing from the backing file",
                i,
                scrolled_off
            );
        }
    }

    /// Trimming must never drop a row that hasn't been written yet: with no
    /// writer draining it, history is allowed to fill the staging margin rather
    /// than silently discarding unstreamed scrollback.
    #[test]
    fn test_trim_never_drops_unstreamed_rows() {
        let scrollback = 50;
        let mut state = TerminalState::with_scrollback(80, 10, scrollback);
        for i in 1..=200 {
            state.process_output(format!("Line {}\r\n", i).as_bytes());
        }
        // Never flushed, so nothing is safe to trim: history holds every
        // scrolled-off row even though that is far past the retained window.
        assert_eq!(state.synced_history_lines(), 0);
        assert_eq!(state.history_size(), 191);

        // The first flush still sees — and writes — all 191 scrolled-off lines.
        let mut sink: Vec<u8> = Vec::new();
        state.flush_new_scrollback(&mut sink).unwrap();
        assert_eq!(
            persisted_line_numbers(&sink, 200),
            (1..=191).collect::<Vec<_>>()
        );
    }

    /// A width resize re-anchors the pointer by walking history; that walk must
    /// not resurrect the saturation stall.
    #[test]
    fn test_flush_streams_past_saturation_across_resize() {
        let mut state = TerminalState::with_scrollback(80, 10, 50);
        let mut sink: Vec<u8> = Vec::new();
        for i in 1..=200 {
            state.process_output(format!("Line {}\r\n", i).as_bytes());
            state.flush_new_scrollback(&mut sink).unwrap();
        }
        state.resize(100, 10);
        for i in 201..=300 {
            state.process_output(format!("Line {}\r\n", i).as_bytes());
            state.flush_new_scrollback(&mut sink).unwrap();
        }
        let persisted = persisted_line_numbers(&sink, 300);
        for i in [250, 289, 290] {
            assert!(
                persisted.contains(&i),
                "line {} missing after resize; got up to {:?}",
                i,
                persisted.last()
            );
        }
    }

    #[test]
    fn test_flush_new_scrollback_no_history() {
        // When there's no scrollback history, flush should return 0
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"Hello");

        let mut buffer = Vec::new();
        let count = state.flush_new_scrollback(&mut buffer).unwrap();

        assert_eq!(count, 0, "No scrollback yet, should flush 0 lines");
        assert!(buffer.is_empty(), "Buffer should be empty");
    }

    #[test]
    fn test_flush_new_scrollback_after_scroll() {
        // Generate enough output to create scrollback
        let mut state = TerminalState::new(80, 10); // Small terminal to trigger scrollback quickly

        // Generate output that exceeds the terminal height
        for i in 1..=20 {
            state.process_output(format!("Line {}\r\n", i).as_bytes());
        }

        let mut buffer = Vec::new();
        let count = state.flush_new_scrollback(&mut buffer).unwrap();

        // Should have some scrollback lines
        let output = String::from_utf8_lossy(&buffer);
        eprintln!(
            "Scrollback test: count={}, synced={}, buffer_len={}, output:\n{}",
            count,
            state.synced_history_lines(),
            buffer.len(),
            output
        );

        // The first lines should have scrolled off
        assert!(count > 0, "Should have some scrollback lines");
        assert!(
            output.contains("Line 1"),
            "Scrollback should contain Line 1"
        );
    }

    #[test]
    fn test_append_visible_screen() {
        let mut state = TerminalState::new(80, 5);
        state.process_output(b"Line A\r\nLine B\r\nLine C\r\n");

        let mut buffer = Vec::new();
        state.append_visible_screen(&mut buffer).unwrap();

        let output = String::from_utf8_lossy(&buffer);
        assert!(
            output.contains("Line A"),
            "Visible screen should contain Line A"
        );
        assert!(
            output.contains("Line B"),
            "Visible screen should contain Line B"
        );
        assert!(
            output.contains("Line C"),
            "Visible screen should contain Line C"
        );
    }

    /// fresh#2649: a single logical line taller than the pane leaves its
    /// leading rows in grid history while its cursor row is still on screen.
    /// `flush_new_scrollback` won't commit an in-progress line, so those
    /// in-history rows must be re-attached by `append_visible_screen` — the
    /// FULL line (leading `X`s included) has to reach the sink, and the
    /// returned prepended-row count must equal the in-history wrapped rows.
    #[test]
    fn test_append_visible_screen_reattaches_in_progress_line_head() {
        // 20 cols × 5 rows. Print 8 'X' + 200 'A' = 208 chars with NO newline,
        // so the line is still in progress (cursor mid-line). 208 / 20 = 11
        // physical rows; 5 are visible, so 6 rows sit in grid history.
        let mut state = TerminalState::new(20, 5);
        state.process_output(b"XXXXXXXX");
        state.process_output(&[b'A'; 200]);

        let history_rows = state.history_size();
        assert_eq!(history_rows, 6, "6 wrapped rows should be in history");

        let mut sink: Vec<u8> = Vec::new();
        // The line is in progress, so nothing is committed as scrollback yet.
        assert_eq!(state.flush_new_scrollback(&mut sink).unwrap(), 0);
        assert!(
            sink.is_empty(),
            "in-progress line must not be committed yet"
        );

        // Appending the visible screen must re-attach the in-history head.
        let prepended = state.append_visible_screen(&mut sink).unwrap();
        assert_eq!(
            prepended.rows, history_rows,
            "prepended rows must equal the in-history wrapped rows"
        );
        // The prepended head is plain uncolored text here, so its byte
        // length is exactly the prepended cell count: `rows` full-width
        // rows of 20 columns each.
        assert_eq!(
            prepended.bytes,
            history_rows * 20,
            "prepended byte length must cover exactly the in-history rows"
        );

        let text = String::from_utf8_lossy(&sink);
        let line = text
            .lines()
            .find(|l| l.contains("XXXXXXXX"))
            .expect("the leading XXXXXXXX must be captured, not just the A tail");
        assert_eq!(
            line.chars().filter(|&c| c == 'X').count(),
            8,
            "all 8 leading X's must be present"
        );
        assert_eq!(
            line.chars().filter(|&c| c == 'A').count(),
            200,
            "the full 200-char A tail must be present in the SAME logical line"
        );
    }

    /// The re-attachment must not fire for a normal visible line whose head is
    /// NOT in history (no data loss risk): the returned count is 0 and the
    /// existing per-line capture is unchanged.
    #[test]
    fn test_append_visible_screen_no_prepend_when_head_on_screen() {
        let mut state = TerminalState::new(80, 5);
        state.process_output(b"Line A\r\nLine B\r\nLine C\r\n");
        let mut sink: Vec<u8> = Vec::new();
        let prepended = state.append_visible_screen(&mut sink).unwrap();
        assert_eq!(prepended.rows, 0, "no in-history head to re-attach");
        assert_eq!(prepended.bytes, 0, "no in-history bytes to re-attach");
    }

    #[test]
    fn test_scrollback_then_visible_no_duplication() {
        // Test the full flow: scrollback lines + visible screen should not duplicate
        let mut state = TerminalState::new(80, 5); // Small terminal

        // Generate output that creates scrollback
        // Use unique markers that won't accidentally match each other
        for i in 1..=15 {
            state.process_output(format!("UNIQUELINE_{:02}\r\n", i).as_bytes());
        }

        // Flush scrollback
        let mut scrollback_buffer = Vec::new();
        let scrollback_count = state.flush_new_scrollback(&mut scrollback_buffer).unwrap();
        let scrollback_output = String::from_utf8_lossy(&scrollback_buffer);

        // Append visible screen
        let mut visible_buffer = Vec::new();
        state.append_visible_screen(&mut visible_buffer).unwrap();
        let visible_output = String::from_utf8_lossy(&visible_buffer);

        eprintln!(
            "Scrollback ({} lines):\n{}",
            scrollback_count, scrollback_output
        );
        eprintln!("Visible screen:\n{}", visible_output);

        // Combined output should have each line exactly once
        let combined = format!("{}{}", scrollback_output, visible_output);

        // Count occurrences of each line
        for i in 1..=15 {
            let pattern = format!("UNIQUELINE_{:02}", i);
            let count = combined.matches(&pattern).count();
            assert!(
                count >= 1,
                "Line {} should appear at least once, but found {} times",
                i,
                count
            );
            // Allow for some overlap at boundaries, but not excessive duplication
            assert!(
                count <= 2,
                "Line {} appears {} times - too much duplication",
                i,
                count
            );
        }
    }

    #[test]
    fn test_backing_file_history_end_tracking() {
        let mut state = TerminalState::new(80, 5);

        // Initially should be 0
        assert_eq!(state.backing_file_history_end(), 0);

        // Set it
        state.set_backing_file_history_end(1234);
        assert_eq!(state.backing_file_history_end(), 1234);

        // Reset should clear it
        state.reset_sync_state();
        assert_eq!(state.backing_file_history_end(), 0);
        assert_eq!(state.synced_history_lines(), 0);
    }

    #[test]
    fn test_multiple_flush_cycles_no_duplication() {
        use alacritty_terminal::grid::Dimensions;

        // Simulate multiple enter/exit terminal mode cycles
        let mut state = TerminalState::new(80, 5);

        // First batch of output (10 lines in 5-row terminal)
        // Lines 1-6 scroll into history, lines 7-10 are visible
        for i in 1..=10 {
            state.process_output(format!("Batch1-Line{}\r\n", i).as_bytes());
        }

        let history1 = state.term.grid().history_size();
        eprintln!("After Batch1: history_size={}", history1);
        assert_eq!(
            history1, 6,
            "After 10 lines in 5-row terminal, 6 should be in history"
        );

        // First flush - should get lines 1-6
        let mut buffer1 = Vec::new();
        let count1 = state.flush_new_scrollback(&mut buffer1).unwrap();
        let output1 = String::from_utf8_lossy(&buffer1);
        eprintln!("First flush: {} lines\n{}", count1, output1);

        assert_eq!(count1, 6);
        assert!(output1.contains("Batch1-Line1"));
        assert!(output1.contains("Batch1-Line6"));
        assert!(
            !output1.contains("Batch1-Line7"),
            "Line 7 should still be visible, not in scrollback"
        );

        // Second flush without new output should return 0
        let mut buffer2 = Vec::new();
        let count2 = state.flush_new_scrollback(&mut buffer2).unwrap();
        assert_eq!(count2, 0, "Second flush without new output should be 0");

        // More output (10 more lines)
        // This pushes Batch1-Line7-10 into history, plus Batch2-Line1-6
        for i in 1..=10 {
            state.process_output(format!("Batch2-Line{}\r\n", i).as_bytes());
        }

        let history3 = state.term.grid().history_size();
        eprintln!("After Batch2: history_size={}", history3);

        // Third flush should get lines that scrolled off since last flush
        // That's Batch1-Line7-10 (4 lines) + Batch2-Line1-6 (6 lines) = 10 lines
        let mut buffer3 = Vec::new();
        let count3 = state.flush_new_scrollback(&mut buffer3).unwrap();
        let output3 = String::from_utf8_lossy(&buffer3);
        eprintln!("Third flush: {} lines\n{}", count3, output3);

        assert_eq!(count3, 10, "Should flush 10 new lines");
        // Should include Batch1 lines 7-10 (they weren't flushed before, were still visible)
        assert!(
            output3.contains("Batch1-Line7"),
            "Batch1-Line7 should be in third flush (was visible, now scrolled)"
        );
        assert!(output3.contains("Batch1-Line10"));
        // Should include Batch2 lines 1-6 (new content that scrolled off)
        assert!(output3.contains("Batch2-Line1"));
        assert!(output3.contains("Batch2-Line6"));
        // Should NOT include Batch1-Line1-6 (already flushed)
        assert!(
            !output3.contains("Batch1-Line1\n"),
            "Batch1-Line1 was already flushed, shouldn't appear again"
        );
        assert!(
            !output3.contains("Batch1-Line6\n"),
            "Batch1-Line6 was already flushed, shouldn't appear again"
        );
    }

    #[test]
    fn test_dsr_cursor_position_response() {
        // Test that sending a DSR (Device Status Report) query generates a response
        // This is critical for Windows ConPTY where PowerShell waits for this response
        let mut state = TerminalState::new(80, 24);

        // Initially the write queue should be empty
        assert!(
            state.drain_pty_write_queue().is_empty(),
            "Write queue should be empty initially"
        );

        // Send DSR query: ESC [ 6 n (request cursor position)
        state.process_output(b"\x1b[6n");

        // The terminal should generate a response: ESC [ row ; col R
        let responses = state.drain_pty_write_queue();
        assert_eq!(responses.len(), 1, "Should have exactly one response");

        let response = &responses[0];
        // Response format: \x1b[row;colR where row and col are 1-based
        // Cursor starts at (0,0) internally, so response should be \x1b[1;1R
        assert!(
            response.starts_with("\x1b["),
            "Response should start with ESC["
        );
        assert!(response.ends_with("R"), "Response should end with R");
        eprintln!("DSR response: {:?}", response);

        // Draining again should return empty
        assert!(
            state.drain_pty_write_queue().is_empty(),
            "Write queue should be empty after draining"
        );
    }

    #[test]
    fn test_dsr_response_after_cursor_move() {
        // Test DSR response reflects actual cursor position
        let mut state = TerminalState::new(80, 24);

        // Move cursor to row 5, column 10 using CUP (Cursor Position)
        // ESC [ 5 ; 10 H
        state.process_output(b"\x1b[5;10H");

        // Request cursor position
        state.process_output(b"\x1b[6n");

        let responses = state.drain_pty_write_queue();
        assert_eq!(responses.len(), 1);

        let response = &responses[0];
        // Should report position as row 5, col 10
        assert_eq!(response, "\x1b[5;10R", "Response should be \\x1b[5;10R");
    }

    /// OSC 2 ("set window title") drives the stored terminal title so the
    /// buffer's tab can auto-adjust to whatever the program requested.
    #[test]
    fn test_osc_set_window_title() {
        let mut state = TerminalState::new(80, 24);
        assert_eq!(state.title(), "");
        // ESC ] 2 ; <title> BEL
        state.process_output(b"\x1b]2;my-shell: ~/project\x07");
        assert_eq!(state.title(), "my-shell: ~/project");
    }

    /// OSC 0 sets both the icon name and the window title; we treat it the
    /// same as OSC 2 for the buffer title.
    #[test]
    fn test_osc_set_icon_and_window_title() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]0;vim README.md\x07");
        assert_eq!(state.title(), "vim README.md");
    }

    /// A later OSC title overrides an earlier one, and the title can arrive
    /// in the same chunk as other output.
    #[test]
    fn test_osc_title_updates_and_mixes_with_output() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]2;first\x07hello");
        assert_eq!(state.title(), "first");
        state.process_output(b"world\x1b]2;second\x07");
        assert_eq!(state.title(), "second");
        // The printable bytes still landed on the grid.
        assert!(state.content_string().contains("helloworld"));
    }

    /// An OSC 52 write from the program is queued for the host clipboard;
    /// an OSC 52 read is not answered.
    #[test]
    fn test_osc52_clipboard_store_is_queued() {
        let mut state = TerminalState::new(80, 24);
        // "aGVsbG8=" is base64 for "hello".
        state.process_output(b"\x1b]52;c;aGVsbG8=\x07");
        assert_eq!(state.drain_clipboard_queue(), vec!["hello".to_string()]);
        assert!(state.drain_clipboard_queue().is_empty());

        state.process_output(b"\x1b]52;c;?\x07");
        assert!(state.drain_clipboard_queue().is_empty());
        assert!(state.drain_pty_write_queue().is_empty());
    }

    /// OSC 7 with a `file://host/path` payload, BEL-terminated, updates the
    /// tracked cwd. The emulator still drops the sequence (no stray output).
    #[test]
    fn test_osc7_sets_cwd_bel_terminated() {
        let mut state = TerminalState::new(80, 24);
        assert_eq!(state.cwd(), None);
        state.process_output(b"\x1b]7;file://myhost/home/user/project\x07ok");
        assert_eq!(
            state.cwd(),
            Some(std::path::Path::new("/home/user/project"))
        );
        // The sequence itself must not leak onto the grid; only "ok" prints.
        let content = state.content_string();
        assert!(content.contains("ok"));
        assert!(!content.contains("file://"));
    }

    /// OSC 7 terminated by ST (`ESC \`) is recognized too.
    #[test]
    fn test_osc7_st_terminated() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;file://host/var/log\x1b\\");
        assert_eq!(state.cwd(), Some(std::path::Path::new("/var/log")));
    }

    /// Percent-escapes in the OSC 7 path are decoded (spaces, etc.).
    #[test]
    fn test_osc7_percent_decoded() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;file://host/home/user/my%20dir\x07");
        assert_eq!(state.cwd(), Some(std::path::Path::new("/home/user/my dir")));
    }

    /// An OSC 7 sequence split across two PTY reads is still captured — the
    /// scanner state persists between `process_output` calls.
    #[test]
    fn test_osc7_split_across_reads() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;file://host/home/u");
        assert_eq!(state.cwd(), None);
        state.process_output(b"ser/split\x07");
        assert_eq!(state.cwd(), Some(std::path::Path::new("/home/user/split")));
    }

    /// A later OSC 7 overrides an earlier one (tracks `cd`).
    #[test]
    fn test_osc7_updates_on_cd() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;file://host/first\x07");
        assert_eq!(state.cwd(), Some(std::path::Path::new("/first")));
        state.process_output(b"\x1b]7;file://host/second/dir\x07");
        assert_eq!(state.cwd(), Some(std::path::Path::new("/second/dir")));
    }

    /// A Windows `file:///C:/dir` URI is parsed to a drive-absolute path. The
    /// leading-slash strip and drive acceptance are host-OS-independent (a
    /// remote Windows shell can report this while Fresh runs on Linux), so this
    /// is asserted on every platform.
    #[test]
    fn test_osc7_windows_drive_path() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;file:///C:/Users/me/proj\x07");
        assert_eq!(state.cwd(), Some(std::path::Path::new("C:/Users/me/proj")));
    }

    /// A bare (non-`file://`) absolute path payload is accepted as a fallback.
    #[test]
    fn test_osc7_bare_path_fallback() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;/opt/work\x07");
        assert_eq!(state.cwd(), Some(std::path::Path::new("/opt/work")));
    }

    /// A relative or empty payload is rejected (cwd stays unchanged).
    #[test]
    fn test_osc7_rejects_relative() {
        let mut state = TerminalState::new(80, 24);
        state.process_output(b"\x1b]7;file://host/good\x07");
        state.process_output(b"\x1b]7;relative/path\x07");
        // The relative payload is ignored; the previous valid cwd is kept.
        assert_eq!(state.cwd(), Some(std::path::Path::new("/good")));
    }

    #[test]
    fn test_screen_lines_join_wrapped_rows_and_drop_spacers() {
        let mut state = TerminalState::new(10, 4);
        state.process_output("日本 ok\r\n".as_bytes());
        state.process_output(b"0123456789ABCDE\r\n");
        let lines = state.screen_lines();
        assert_eq!(lines[0], "日本 ok");
        assert_eq!(lines[1], "0123456789ABCDE");
        assert!(lines[2..].iter().all(String::is_empty), "{lines:?}");
    }

    /// The backing file under every interleaving of its writers, modelled
    /// on a byte vector: what it holds is what the terminal printed, every
    /// line once and in order — the scrollback, then (when a tail is there)
    /// the screen.
    mod backing_file_model {
        use super::*;
        use proptest::prelude::*;

        #[derive(Debug, Clone)]
        enum Op {
            /// The program prints this many lines; the read loop streams
            /// what scrolled off (`manager.rs`, the PTY read loop).
            Output(usize),
            /// A checkpoint or scroll-back entry writes the screen as the tail
            /// (`Window::sync_terminal_backing_files`,
            /// `sync_terminal_to_buffer`).
            Sync,
            /// Scroll-back mode is left: the tail is cut back out
            /// (`enter_terminal_mode`).
            EndVisit,
        }

        /// What the PTY read loop does with output (`manager.rs`).
        fn read_loop(state: &mut TerminalState, file: &mut Vec<u8>) {
            if state.flush_new_scrollback(file).unwrap() > 0 {
                state.scrollback_streamed(file.len() as u64);
            }
        }

        /// The printed lines the file holds, in order.
        fn printed_lines(file: &[u8]) -> Vec<String> {
            String::from_utf8_lossy(file)
                .lines()
                .map(|l| l.trim_end().to_string())
                .filter(|l| l.starts_with('L'))
                .collect()
        }

        fn op() -> impl Strategy<Value = Op> {
            prop_oneof![
                (1usize..12).prop_map(Op::Output),
                Just(Op::Sync),
                Just(Op::EndVisit),
            ]
        }

        proptest! {
            #[test]
            fn backing_file_holds_each_printed_line_once(
                ops in prop::collection::vec(op(), 0..40)
            ) {
                let mut state = TerminalState::new(80, 5);
                let mut file = Vec::new();
                let mut printed = Vec::new();
                for op in &ops {
                    // The history so far: no writer changes it, only adds to
                    // it, so what a view reads of it stays put
                    let history = file[..state.backing_file_history_end as usize].to_vec();
                    match op {
                        Op::Output(n) => {
                            for _ in 0..*n {
                                let line = format!("L{:04}", printed.len());
                                state.process_output(format!("{line}\r\n").as_bytes());
                                printed.push(line);
                            }
                            read_loop(&mut state, &mut file);
                        }
                        Op::Sync => {
                            state.write_backing_file_tail(&mut file).unwrap();
                        }
                        Op::EndVisit => state.cut_backing_file_tail(&mut file).unwrap(),
                    }
                    prop_assert_eq!(&file[..history.len()], &history[..]);
                    // The history is lines printed, in order, none twice
                    let lines = printed_lines(&file[..state.backing_file_history_end as usize]);
                    prop_assert_eq!(&lines[..], &printed[..lines.len()]);
                }
                // Read as a restored session reads it: with the screen as it
                // is now on the end
                state.write_backing_file_tail(&mut file).unwrap();
                prop_assert_eq!(printed_lines(&file), printed);
            }
        }
    }
}

#[cfg(test)]
mod color_query_tests {
    use super::*;

    #[test]
    fn a_program_can_hide_the_cursor() {
        let mut t = TerminalState::new(20, 5);
        assert!(t.cursor_visible());
        t.process_output(b"\x1b[?25l");
        assert!(!t.cursor_visible());
        t.process_output(b"\x1b[?25h");
        assert!(t.cursor_visible());
    }
    use crate::services::terminal::PaneColors;

    #[test]
    fn color_queries_get_the_pane_colors_in_order() {
        let mut t = TerminalState::new(20, 5);
        let colors = TerminalColors::new();
        colors.set(PaneColors {
            foreground: (0x11, 0x22, 0x33),
            background: (0xfe, 0xfd, 0xfc),
        });
        t.set_colors(colors.clone());
        t.process_output(b"\x1b]11;?\x1b\\\x1b]10;?\x07\x1b]4;1;?\x07\x1b[c");
        assert_eq!(
            t.drain_pty_write_queue(),
            vec![
                "\x1b]11;rgb:fefe/fdfd/fcfc\x1b\\".to_string(),
                "\x1b]10;rgb:1111/2222/3333\x07".to_string(),
                "\x1b]4;1;rgb:cdcd/3131/3131\x07".to_string(),
                "\x1b[?62;22c".to_string(),
            ]
        );
        // A theme change is seen by the next question.
        colors.set(PaneColors::default());
        t.process_output(b"\x1b]11;?\x07");
        assert_eq!(
            t.drain_pty_write_queue(),
            vec!["\x1b]11;rgb:0000/0000/0000\x07".to_string()]
        );
    }

    /// A program that follows the terminal's light or dark look asks it
    /// (`CSI ? 996 n`) and asks to be told of changes (mode 2031, among
    /// others in one list); the requests may come split anywhere, and a
    /// reset stops the telling.
    #[test]
    fn color_scheme_requests_are_answered() {
        let mut t = TerminalState::new(20, 5);
        let colors = TerminalColors::new();
        t.set_colors(colors.clone());
        // Dark (the default background).
        t.process_output(b"\x1b[?99");
        t.process_output(b"6n");
        assert_eq!(t.drain_pty_write_queue(), vec!["\x1b[?997;1n".to_string()]);

        // Not asked to be told yet: a change says nothing.
        let light = PaneColors {
            foreground: (0, 0, 0),
            background: (255, 255, 250),
        };
        colors.set(light);
        t.colors_changed();
        assert!(t.drain_pty_write_queue().is_empty());

        t.process_output(b"\x1b[?1049;20");
        t.process_output(b"31h");
        colors.set(PaneColors::default());
        t.colors_changed();
        assert_eq!(t.drain_pty_write_queue(), vec!["\x1b[?997;1n".to_string()]);

        // Stopped by the program, then by a reset.
        t.process_output(b"\x1b[?2031l");
        t.colors_changed();
        assert!(t.drain_pty_write_queue().is_empty());
        t.process_output(b"\x1b[?2031h\x1bc");
        colors.set(light);
        t.colors_changed();
        assert!(t.drain_pty_write_queue().is_empty());

        // Other private modes and reports are none of these.
        t.process_output(b"\x1b[?2032h\x1b[?9960n\x1b[?20311h");
        t.colors_changed();
        assert!(t.drain_pty_write_queue().is_empty());
    }

    /// A palette color is handed to the host terminal as a palette number,
    /// for the user's own palette to draw (sinelaw/fresh#3210) — but a
    /// program that redefined the entry itself (OSC 4) asked for a specific
    /// color, and the host is never told, so that cell carries the RGB.
    #[test]
    fn a_redefined_palette_entry_is_drawn_as_the_color_the_program_set() {
        let mut t = TerminalState::new(20, 5);
        t.process_output(b"\x1b[31mA\x1b[0m");
        assert_eq!(
            t.get_line(0)[0].fg,
            Some(Color::Indexed(1)),
            "an untouched entry stays a palette number"
        );

        t.process_output(b"\x1b]4;1;rgb:0000/ffff/0000\x1b\\");
        assert_eq!(
            t.get_line(0)[0].fg,
            Some(Color::Rgb(0, 255, 0)),
            "the program redefined color 1"
        );
        assert_eq!(
            t.palette()[1],
            (0, 255, 0),
            "and is told the same when it asks"
        );

        t.process_output(b"\x1b]104;1\x1b\\");
        assert_eq!(
            t.get_line(0)[0].fg,
            Some(Color::Indexed(1)),
            "reset: the host's palette decides again"
        );
    }
}
