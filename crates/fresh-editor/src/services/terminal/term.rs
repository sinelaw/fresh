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

use super::kitty_graphics::{
    self, GraphicsHost, GridView, ImageDraw, InterceptScanner, KittyGraphics, Piece,
    PlaceholderCell, PLACEHOLDER,
};
use crate::model::filesystem::FileSystem;
use alacritty_terminal::event::{Event, EventListener};
use alacritty_terminal::grid::Scroll;
use alacritty_terminal::index::{Column, Line};
use alacritty_terminal::term::test::TermSize;
use alacritty_terminal::term::{Config as TermConfig, Term, TermMode};
use alacritty_terminal::vte::ansi::Processor;
use fresh_editor_core::model::host_path::AsHostPath;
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

/// Placements made between scans for ones that left the grid, at least.
const GC_MIN_PLACEMENTS: usize = 64;

/// Event listener that captures PtyWrite events for sending back to the PTY.
///
/// When the terminal emulator needs to respond to queries (like DSR cursor position
/// requests `\x1b[6n`), it generates `Event::PtyWrite` events. These must be captured
/// and sent back to the PTY for the shell to receive the response.
#[derive(Clone)]
struct PtyWriteListener {
    /// Queue of data to write back to the PTY
    write_queue: Arc<Mutex<Vec<String>>>,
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
}

impl PtyWriteListener {
    fn new() -> Self {
        Self {
            write_queue: Arc::new(Mutex::new(Vec::new())),
            pending_title: Arc::new(Mutex::new(None)),
            pending_clipboard: Arc::new(Mutex::new(Vec::new())),
        }
    }
}

impl EventListener for PtyWriteListener {
    fn send_event(&self, event: Event) {
        match event {
            Event::PtyWrite(text) => {
                if let Ok(mut queue) = self.write_queue.lock() {
                    queue.push(text);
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
            // Other events (ClipboardLoad, etc.) are ignored for now.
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
    /// Queue of data to write back to the PTY (for DSR responses, etc.)
    pty_write_queue: Arc<Mutex<Vec<String>>>,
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
    /// Splits kitty graphics commands and pixel-size queries out of the raw
    /// stream — the emulator drops the first and doesn't know the second.
    intercept: InterceptScanner,
    /// This terminal's kitty graphics: its images and their placements.
    kitty: KittyGraphics,
    /// Placements made since the last [`Self::collect_placements`], and how
    /// many may be made before the next.
    placements_since_gc: usize,
    gc_threshold: usize,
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
        let size = TermSize::new(cols as usize, rows as usize);
        let config = TermConfig {
            // Staging space above the retained window: the flush trims history
            // down to `scrollback_lines` itself so the emulator never evicts a
            // row out from under the sync pointer. See SCROLLBACK_DRAIN_MARGIN.
            scrolling_history: scrollback_lines.saturating_add(SCROLLBACK_DRAIN_MARGIN),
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
            pty_write_queue,
            pending_title,
            pending_clipboard,
            cwd: None,
            osc7: Osc7Scanner::default(),
            osc_activity: OscActivityScanner::default(),
            intercept: InterceptScanner::default(),
            kitty: KittyGraphics::default(),
            placements_since_gc: 0,
            gc_threshold: GC_MIN_PLACEMENTS,
        }
    }

    /// Connect this terminal to the outer terminal's graphics, so programs
    /// in it can show kitty graphics there (see [`super::kitty_graphics`]).
    pub fn set_graphics_host(&mut self, host: GraphicsHost) {
        self.kitty.set_host(host);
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
        if let Ok(mut queue) = self.pty_write_queue.lock() {
            std::mem::take(&mut *queue)
        } else {
            Vec::new()
        }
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

        for piece in self.intercept.feed(data) {
            match piece {
                Piece::Pass(range) => self.parser.advance(&mut self.term, &data[range]),
                Piece::Held(bytes) => self.parser.advance(&mut self.term, &bytes),
                Piece::Graphics(command) => self.handle_graphics(&command),
                Piece::WindowOp(op) => self.answer_window_op(op),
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
        if alt_before && !alt_after {
            // What a program placed on the alternate screen left with it.
            self.kitty.forget_alt_screen();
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
                if self.kitty.has_placements() {
                    self.collect_placements();
                }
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

    /// Queue a reply to the program, after any the emulator queued before it.
    fn queue_reply(&self, reply: String) {
        if let Ok(mut queue) = self.pty_write_queue.lock() {
            queue.push(reply);
        }
    }

    /// Run one kitty graphics command: reply, and anchor a new placement in
    /// the grid — mark the cells it covers and move the cursor past it.
    fn handle_graphics(&mut self, command: &[u8]) {
        use alacritty_terminal::grid::Dimensions;
        let outcome = self.kitty.handle(command, &GridAt(&self.term));
        if let Some(reply) = outcome.reply {
            self.queue_reply(reply);
        }
        let Some(place) = outcome.place else {
            return;
        };
        let start = self.term.grid().cursor.point;
        let x0 = start.column.0;
        let rows = i32::from(place.rows);
        let screen_cols = self.term.columns();
        let top = if place.move_cursor {
            // Down by the image's rows (scrolling as needed) and right by its
            // columns, which leaves the cursor on its last row just past it.
            if rows > 1 {
                let down = "\x1bD".repeat(rows as usize - 1);
                self.parser.advance(&mut self.term, down.as_bytes());
            }
            let cursor = &mut self.term.grid_mut().cursor;
            let col = x0 + usize::from(place.cols);
            if col >= screen_cols {
                cursor.point.column = Column(screen_cols - 1);
                cursor.input_needs_wrap = true;
            } else {
                cursor.point.column = Column(col);
                cursor.input_needs_wrap = false;
            }
            cursor.point.line.0 - (rows - 1)
        } else {
            start.line.0
        };

        let history = self.term.grid().history_size() as i32;
        let screen_lines = self.term.screen_lines() as i32;
        let grid = self.term.grid_mut();
        for dy in 0..rows {
            let line = top + dy;
            if line < -history || line >= screen_lines {
                continue;
            }
            for dx in 0..usize::from(place.cols) {
                let col = x0 + dx;
                if col >= screen_cols {
                    break;
                }
                mark_cell(
                    &mut grid[Line(line)][Column(col)],
                    place.placement,
                    dx as u16,
                    dy as u16,
                );
            }
        }
        self.placements_since_gc += 1;
        if self.placements_since_gc > self.gc_threshold {
            self.collect_placements();
        }
    }

    /// Drop the placements whose markers are nowhere in the grid any more
    /// (scrolled out of the scrollback, cleared, overwritten). A scan of the
    /// whole grid, so run only now and then: when enough placements were made
    /// since the last one, and when the scrollback is cleared.
    fn collect_placements(&mut self) {
        use alacritty_terminal::grid::Dimensions;
        let grid = self.term.grid();
        let history = grid.history_size() as i32;
        let lines = self.term.screen_lines() as i32;
        let cols = self.term.columns();
        let mut alive = std::collections::HashSet::new();
        for line in -history..lines {
            let row = &grid[Line(line)];
            for col in 0..cols {
                if let Some((pid, _, _)) = row[Column(col)]
                    .zerowidth()
                    .and_then(kitty_graphics::parse_marker)
                {
                    alive.insert(pid);
                }
            }
        }
        let alt = self.term.mode().contains(TermMode::ALT_SCREEN);
        self.kitty.retain_anchored(&alive, alt);
        self.placements_since_gc = 0;
        self.gc_threshold = (alive.len() * 2).max(GC_MIN_PLACEMENTS);
    }

    /// The images to draw over the screen as it is shown now (scrolled back
    /// or not): each placement where its markers are, and the program's own
    /// placeholder cells. Positions are screen cells and may lie partly off
    /// screen.
    pub fn image_draws(&self) -> Vec<ImageDraw> {
        if !self.kitty.has_placements() {
            return Vec::new();
        }
        let grid = self.term.grid();
        let offset = grid.display_offset() as i32;
        let mut origins = std::collections::HashMap::new();
        let mut placeholders = Vec::new();
        for row in 0..self.rows {
            let cells = &grid[Line(i32::from(row) - offset)];
            for col in 0..self.cols {
                let cell = &cells[Column(usize::from(col))];
                if let Some((pid, dx, dy)) = cell.zerowidth().and_then(kitty_graphics::parse_marker)
                {
                    origins.entry(pid).or_insert((
                        i32::from(col) - i32::from(dx),
                        i32::from(row) - i32::from(dy),
                    ));
                }
                if let Some(p) = placeholder_cell(cell, col, row) {
                    placeholders.push(p);
                }
            }
        }
        self.kitty.draws(&origins, &placeholders)
    }

    /// The outer terminal's graphics, as this terminal was told of them.
    pub fn graphics_host(&self) -> &GraphicsHost {
        self.kitty.host()
    }

    /// Answer `CSI 14 t` (text area in pixels) or `CSI 16 t` (cell size in
    /// pixels) from the outer terminal's cell size. Unanswered while that is
    /// unknown, as before.
    fn answer_window_op(&self, op: u8) {
        let Some((cw, ch)) = self.kitty.host().cell_size() else {
            return;
        };
        let reply = if op == 14 {
            format!(
                "\x1b[4;{};{}t",
                u32::from(self.rows) * u32::from(ch),
                u32::from(self.cols) * u32::from(cw)
            )
        } else {
            format!("\x1b[6;{ch};{cw}t")
        };
        self.queue_reply(reply);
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
        // alacritty_terminal doesn't expose cursor visibility directly
        // We'll assume it's always visible for now
        true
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
    /// Returns cells as (char, foreground_color, background_color, flags) tuples.
    /// Colors are ANSI color indices (0-255) or None for default.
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

            if c == PLACEHOLDER {
                // A piece of an image, drawn over the cell by the frame.
                cells.push(TerminalCell {
                    bg: color_to_rgb(&cell.bg),
                    ..TerminalCell::default()
                });
                continue;
            }

            // Convert colors
            let fg = color_to_rgb(&cell.fg);
            let bg = color_to_rgb(&cell.bg);

            // Check flags
            let flags = cell.flags;
            let bold = flags.contains(Flags::BOLD);
            let dim = flags.contains(Flags::DIM);
            let italic = flags.contains(Flags::ITALIC);
            let underline = flags.contains(Flags::UNDERLINE);
            let inverse = flags.contains(Flags::INVERSE);

            cells.push(TerminalCell {
                c,
                fg,
                bg,
                bold,
                dim,
                italic,
                underline,
                inverse,
                zerowidth: cell
                    .zerowidth()
                    .map(|z| kitty_graphics::without_marker(z).to_vec())
                    .unwrap_or_default(),
                underline_color: cell.underline_color().as_ref().and_then(color_to_rgb),
            });
        }

        cells
    }

    /// The screen as it is now (not scrolled back) as plain text, for
    /// searching it: one entry per logical line, the rows a wrap continues
    /// joined, wide characters' spacer cells and right-edge padding left out.
    pub fn screen_lines(&self) -> Vec<String> {
        use alacritty_terminal::term::cell::Flags;
        let grid = self.term.grid();
        let rows = self.rows as i32;
        let mut lines = Vec::new();
        let mut line = String::new();
        for row in 0..rows {
            let cells = &grid[Line(row)];
            for col in 0..self.cols as usize {
                let cell = &cells[Column(col)];
                if !cell
                    .flags
                    .intersects(Flags::WIDE_CHAR_SPACER | Flags::LEADING_WIDE_CHAR_SPACER)
                {
                    line.push(plain_char(cell.c));
                }
            }
            if !self.row_wraps(Line(row)) || row + 1 == rows {
                lines.push(line.trim_end().to_string());
                line.clear();
            }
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
            self.write_logical_line(writer, line_start, k, history)?;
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
        while row < rows {
            if self.row_wraps(Line(row)) && row + 1 < rows {
                row += 1;
                continue;
            }
            if first_logical && prefix_rows > 0 {
                // The first visible logical line continues a line whose head
                // rows are in history; prepend them so the full line is stored.
                prefix_bytes =
                    self.write_prefixed_visible_logical_line(writer, prefix_rows, start, row)?;
            } else {
                // `write_logical_line` indexes via the history convention, so
                // pass visible rows through directly (offset 0 == oldest here
                // is just row).
                self.write_visible_logical_line(writer, start, row)?;
            }
            first_logical = false;
            row += 1;
            start = row;
        }
        Ok(PrependedHead {
            rows: prefix_rows,
            bytes: prefix_bytes,
        })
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

    /// Write history rows `line_start..=line_end` (oldest-relative `k` indices,
    /// with `history` the current history size) as one joined logical line.
    fn write_logical_line<W: Write>(
        &self,
        writer: &mut W,
        line_start: usize,
        line_end: usize,
        history: usize,
    ) -> io::Result<()> {
        let mut sgr = SgrState::default();
        let mut out = String::with_capacity((line_end - line_start + 1) * self.cols as usize * 2);
        for k in line_start..=line_end {
            let line_idx = -((history - k) as i32);
            self.append_row_cells(Line(line_idx), &mut sgr, &mut out);
        }
        Self::finish_logical_line(&mut out, &sgr);
        writeln!(writer, "{}", out)
    }

    /// Write visible rows `line_start..=line_end` (0-based screen rows) as one
    /// joined logical line.
    fn write_visible_logical_line<W: Write>(
        &self,
        writer: &mut W,
        line_start: i32,
        line_end: i32,
    ) -> io::Result<()> {
        let mut sgr = SgrState::default();
        let mut out = String::with_capacity(self.cols as usize * 2);
        for row in line_start..=line_end {
            self.append_row_cells(Line(row), &mut sgr, &mut out);
        }
        Self::finish_logical_line(&mut out, &sgr);
        writeln!(writer, "{}", out)
    }

    /// Write one logical line made of `prefix_rows` history rows (the head of
    /// an in-progress wrapped line, oldest first: `Line(-prefix_rows)` ..=
    /// `Line(-1)`) joined with visible rows `vis_start..=vis_end`. Used by
    /// `append_visible_screen` to capture a line taller than the pane in full.
    fn write_prefixed_visible_logical_line<W: Write>(
        &self,
        writer: &mut W,
        prefix_rows: usize,
        vis_start: i32,
        vis_end: i32,
    ) -> io::Result<usize> {
        let mut sgr = SgrState::default();
        let mut out = String::with_capacity(
            (prefix_rows + (vis_end - vis_start) as usize + 1) * self.cols as usize * 2,
        );
        // History rows from oldest (`-prefix_rows`) to newest (`-1`).
        for j in (1..=prefix_rows).rev() {
            self.append_row_cells(Line(-(j as i32)), &mut sgr, &mut out);
        }
        // Everything before this offset is prepended in-history content;
        // the byte at `prefix_bytes` (relative to the line start in the
        // backing file) is the first cell of the live grid's row 0.
        let prefix_bytes = out.len();
        for row in vis_start..=vis_end {
            self.append_row_cells(Line(row), &mut sgr, &mut out);
        }
        Self::finish_logical_line(&mut out, &sgr);
        writeln!(writer, "{}", out)?;
        Ok(prefix_bytes)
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
    /// only resets once at the end. Color codes are emitted as truecolor; the
    /// buffer renderer interprets these (see `src/primitives/ansi.rs`).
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
            let fg = color_to_rgb(&cell.fg);
            let bg = color_to_rgb(&cell.bg);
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
                    if let Some((r, g, b)) = fg {
                        codes.push(format!("38;2;{};{};{}", r, g, b));
                    }
                    if let Some((r, g, b)) = bg {
                        codes.push(format!("48;2;{};{};{}", r, g, b));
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
                        if let Some((r, g, b)) = fg {
                            codes.push(format!("38;2;{};{};{}", r, g, b));
                        } else {
                            codes.push("39".to_string());
                        }
                    }
                    if bg_changed {
                        if let Some((r, g, b)) = bg {
                            codes.push(format!("48;2;{};{};{}", r, g, b));
                        } else {
                            codes.push("49".to_string());
                        }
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

            out.push(plain_char(cell.c));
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
    }

    /// The read loop streamed scrollback to the backing file, which is now
    /// `file_len` long. With no tail there, that is where history ends;
    /// with one, the lines wait after it until it is cut out.
    pub fn scrollback_streamed(&mut self, file_len: u64) {
        if self.backing_file_tail_end.is_none() {
            self.backing_file_history_end = file_len;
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
        let mut scrollback = Vec::new();
        self.flush_new_scrollback(&mut scrollback)?;
        file.append(&scrollback)?;
        self.backing_file_history_end = file.size()?;
        let mut screen = Vec::new();
        let head = self.append_visible_screen(&mut screen)?;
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
    }
}

/// A single cell in the terminal grid
#[derive(Debug, Clone)]
pub struct TerminalCell {
    /// The character
    pub c: char,
    /// Foreground color as RGB
    pub fg: Option<(u8, u8, u8)>,
    /// Background color as RGB
    pub bg: Option<(u8, u8, u8)>,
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
    /// Combining characters drawn on top of `c`.
    pub zerowidth: Vec<char>,
    /// Underline color (SGR 58) as RGB.
    pub underline_color: Option<(u8, u8, u8)>,
}

impl Default for TerminalCell {
    fn default() -> Self {
        Self {
            c: ' ',
            fg: None,
            bg: None,
            bold: false,
            dim: false,
            italic: false,
            underline: false,
            inverse: false,
            zerowidth: Vec::new(),
            underline_color: None,
        }
    }
}

/// A cell's character as plain text: a kitty graphics placeholder is a
/// picture, not text, so the scrollback file and searches see a blank.
fn plain_char(c: char) -> char {
    if c == PLACEHOLDER {
        ' '
    } else {
        c
    }
}

/// Write the marker of column `dx`, row `dy` of placement `placement` into
/// a cell's zero-width characters, replacing any marker it had.
fn mark_cell(cell: &mut alacritty_terminal::term::cell::Cell, placement: u32, dx: u16, dy: u16) {
    let text: Vec<char> = cell
        .zerowidth()
        .map(|z| kitty_graphics::without_marker(z).to_vec())
        .unwrap_or_default();
    let underline = cell.underline_color();
    let link = cell.hyperlink();
    cell.extra = None;
    for c in text
        .into_iter()
        .chain(kitty_graphics::marker_chars(placement, dx, dy))
    {
        cell.push_zerowidth(c);
    }
    cell.set_underline_color(underline);
    cell.set_hyperlink(link);
}

/// A program-written kitty graphics placeholder cell (`U+10EEEE`): its image
/// id from its foreground color (true color, or a 256-color index), its
/// placement id from its underline color, and its diacritics.
fn placeholder_cell(
    cell: &alacritty_terminal::term::cell::Cell,
    col: u16,
    row: u16,
) -> Option<PlaceholderCell> {
    use alacritty_terminal::vte::ansi::Color;
    fn id(color: &Color) -> Option<u32> {
        match color {
            Color::Spec(rgb) => {
                Some((u32::from(rgb.r) << 16) | (u32::from(rgb.g) << 8) | u32::from(rgb.b))
            }
            Color::Indexed(i) => Some(u32::from(*i)),
            Color::Named(_) => None,
        }
    }
    if cell.c != PLACEHOLDER {
        return None;
    }
    let image = id(&cell.fg)?;
    let placement = cell.underline_color().as_ref().and_then(id).unwrap_or(0);
    let marks_in = cell
        .zerowidth()
        .map(kitty_graphics::without_marker)
        .unwrap_or(&[]);
    let mut marks = [None; 3];
    for (slot, &m) in marks.iter_mut().zip(marks_in) {
        *slot = kitty_graphics::diacritic_index(m).map(|i| i as u16);
    }
    Some(PlaceholderCell {
        col,
        row,
        image,
        placement,
        marks,
    })
}

/// The emulator's screen as [`KittyGraphics`] needs to see it.
struct GridAt<'a>(&'a Term<PtyWriteListener>);

impl GridView for GridAt<'_> {
    fn cursor(&self) -> (u16, u16) {
        let point = self.0.grid().cursor.point;
        (point.column.0 as u16, point.line.0.max(0) as u16)
    }

    fn alt_screen(&self) -> bool {
        self.0.mode().contains(TermMode::ALT_SCREEN)
    }

    fn placements_where(&self, at: &dyn Fn(u16, u16) -> bool) -> std::collections::HashSet<u32> {
        use alacritty_terminal::grid::Dimensions;
        let grid = self.0.grid();
        let mut found = std::collections::HashSet::new();
        for row in 0..self.0.screen_lines() {
            let cells = &grid[Line(row as i32)];
            for col in 0..self.0.columns() {
                if at(col as u16, row as u16) {
                    if let Some((pid, _, _)) = cells[Column(col)]
                        .zerowidth()
                        .and_then(kitty_graphics::parse_marker)
                    {
                        found.insert(pid);
                    }
                }
            }
        }
        found
    }
}

/// Running SGR (color/attribute) state while serializing a logical line, so a
/// joined line carries continuous styling across wrapped rows and resets once.
#[derive(Default)]
struct SgrState {
    fg: Option<(u8, u8, u8)>,
    bg: Option<(u8, u8, u8)>,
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

/// Convert alacritty color to RGB
fn color_to_rgb(color: &alacritty_terminal::vte::ansi::Color) -> Option<(u8, u8, u8)> {
    use alacritty_terminal::vte::ansi::Color;

    match color {
        Color::Spec(rgb) => Some((rgb.r, rgb.g, rgb.b)),
        Color::Named(named) => {
            // Convert named colors to RGB
            // Using standard ANSI color palette
            let rgb = match named {
                alacritty_terminal::vte::ansi::NamedColor::Black => (0, 0, 0),
                alacritty_terminal::vte::ansi::NamedColor::Red => (205, 49, 49),
                alacritty_terminal::vte::ansi::NamedColor::Green => (13, 188, 121),
                alacritty_terminal::vte::ansi::NamedColor::Yellow => (229, 229, 16),
                alacritty_terminal::vte::ansi::NamedColor::Blue => (36, 114, 200),
                alacritty_terminal::vte::ansi::NamedColor::Magenta => (188, 63, 188),
                alacritty_terminal::vte::ansi::NamedColor::Cyan => (17, 168, 205),
                alacritty_terminal::vte::ansi::NamedColor::White => (229, 229, 229),
                alacritty_terminal::vte::ansi::NamedColor::BrightBlack => (102, 102, 102),
                alacritty_terminal::vte::ansi::NamedColor::BrightRed => (241, 76, 76),
                alacritty_terminal::vte::ansi::NamedColor::BrightGreen => (35, 209, 139),
                alacritty_terminal::vte::ansi::NamedColor::BrightYellow => (245, 245, 67),
                alacritty_terminal::vte::ansi::NamedColor::BrightBlue => (59, 142, 234),
                alacritty_terminal::vte::ansi::NamedColor::BrightMagenta => (214, 112, 214),
                alacritty_terminal::vte::ansi::NamedColor::BrightCyan => (41, 184, 219),
                alacritty_terminal::vte::ansi::NamedColor::BrightWhite => (255, 255, 255),
                alacritty_terminal::vte::ansi::NamedColor::Foreground => return None,
                alacritty_terminal::vte::ansi::NamedColor::Background => return None,
                alacritty_terminal::vte::ansi::NamedColor::Cursor => return None,
                _ => return None,
            };
            Some(rgb)
        }
        Color::Indexed(idx) => {
            // Convert 256-color index to RGB
            // Standard 256-color palette
            let idx = *idx as usize;
            if idx < 16 {
                // Standard colors (same as named)
                let colors = [
                    (0, 0, 0),       // Black
                    (205, 49, 49),   // Red
                    (13, 188, 121),  // Green
                    (229, 229, 16),  // Yellow
                    (36, 114, 200),  // Blue
                    (188, 63, 188),  // Magenta
                    (17, 168, 205),  // Cyan
                    (229, 229, 229), // White
                    (102, 102, 102), // Bright Black
                    (241, 76, 76),   // Bright Red
                    (35, 209, 139),  // Bright Green
                    (245, 245, 67),  // Bright Yellow
                    (59, 142, 234),  // Bright Blue
                    (214, 112, 214), // Bright Magenta
                    (41, 184, 219),  // Bright Cyan
                    (255, 255, 255), // Bright White
                ];
                Some(colors[idx])
            } else if idx < 232 {
                // 216 color cube (6x6x6)
                let idx = idx - 16;
                let r = (idx / 36) * 51;
                let g = ((idx / 6) % 6) * 51;
                let b = (idx % 6) * 51;
                Some((r as u8, g as u8, b as u8))
            } else {
                // 24 grayscale colors
                let gray = (idx - 232) * 10 + 8;
                Some((gray as u8, gray as u8, gray as u8))
            }
        }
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
mod graphics_tests {
    use super::*;
    use crate::services::terminal::kitty_graphics::GraphicsBackend;
    use base64::Engine as _;

    /// A 20×10 terminal whose outer terminal draws kitty graphics with
    /// 10×20 px cells.
    fn terminal() -> TerminalState {
        let mut t = TerminalState::new(20, 10);
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Kitty);
        host.set_cell_size(10, 20);
        t.set_graphics_host(host);
        t
    }

    fn png(width: u32, height: u32) -> String {
        let mut v = b"\x89PNG\r\n\x1a\n\0\0\0\x0dIHDR".to_vec();
        v.extend_from_slice(&width.to_be_bytes());
        v.extend_from_slice(&height.to_be_bytes());
        v.extend_from_slice(b"\x08\x06\0\0\0");
        base64::engine::general_purpose::STANDARD.encode(v)
    }

    /// Show a 25×50 px image (3×3 cells) at the cursor.
    fn show(t: &mut TerminalState, extra: &str) {
        t.process_output(format!("\x1b_Ga=T,f=100,q=2{extra};{}\x1b\\", png(25, 50)).as_bytes());
    }

    fn positions(t: &TerminalState) -> Vec<((i32, i32), [u16; 4])> {
        t.image_draws().iter().map(|d| (d.at, d.part)).collect()
    }

    #[test]
    fn a_placement_moves_the_cursor_past_it() {
        let mut t = terminal();
        t.process_output(b"ab");
        show(&mut t, "");
        assert_eq!(positions(&t), vec![((2, 0), [0, 0, 3, 3])]);
        assert_eq!(t.cursor_position(), (5, 2));
        // C=1 leaves it where it was.
        t.process_output(b"\x1b[6;1H");
        show(&mut t, ",C=1");
        assert_eq!(t.cursor_position(), (0, 5));
    }

    #[test]
    fn an_image_scrolls_with_the_text() {
        let mut t = terminal();
        t.process_output(b"ab");
        show(&mut t, "");
        // Cursor on row 2; eight more lines scroll the screen by one.
        t.process_output(b"\r\n\r\n\r\n\r\n\r\n\r\n\r\n\r\n");
        assert_eq!(positions(&t), vec![((2, -1), [0, 0, 3, 3])]);
        // Scrolled off entirely: nothing to draw.
        t.process_output(b"\r\n\r\n\r\n");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn inserted_lines_push_an_image_down() {
        let mut t = terminal();
        t.process_output(b"\x1b[4;1H");
        show(&mut t, ",C=1");
        t.process_output(b"\x1b[1;1H\x1b[2L");
        assert_eq!(positions(&t), vec![((0, 5), [0, 0, 3, 3])]);
    }

    #[test]
    fn text_over_part_of_an_image_leaves_it_but_clearing_removes_it() {
        let mut t = terminal();
        show(&mut t, "");
        t.process_output(b"\x1b[1;1HXYZ");
        assert_eq!(positions(&t), vec![((0, 0), [0, 0, 3, 3])]);
        t.process_output(b"\x1b[2J");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn leaving_the_alternate_screen_takes_its_images() {
        let mut t = terminal();
        t.process_output(b"\x1b[?1049h");
        show(&mut t, "");
        assert_eq!(positions(&t).len(), 1);
        t.process_output(b"\x1b[?1049l");
        assert!(positions(&t).is_empty());
        assert!(!t.kitty.has_placements());
    }

    #[test]
    fn the_support_query_is_answered_before_device_attributes() {
        let mut t = terminal();
        t.process_output(b"\x1b_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\x1b\\\x1b[c");
        assert_eq!(
            t.drain_pty_write_queue(),
            vec!["\x1b_Gi=31;OK\x1b\\".to_string(), "\x1b[?6c".to_string()]
        );
    }

    #[test]
    fn pixel_size_queries_are_answered_from_the_cell_size() {
        let mut t = terminal();
        t.process_output(b"\x1b[16t\x1b[14t");
        assert_eq!(
            t.drain_pty_write_queue(),
            vec!["\x1b[6;20;10t".to_string(), "\x1b[4;200;200t".to_string()]
        );
    }

    #[test]
    fn markers_stay_out_of_the_text() {
        let mut t = terminal();
        show(&mut t, "");
        assert!(t.get_line(0).iter().all(|c| c.zerowidth.is_empty()));
        assert!(!t
            .screen_lines()
            .concat()
            .chars()
            .any(|c| c as u32 >= 0xF0000));
        let mut out = Vec::new();
        t.append_visible_screen(&mut out).unwrap();
        assert!(!String::from_utf8_lossy(&out)
            .chars()
            .any(|c| c as u32 >= 0xF0000));
    }

    #[test]
    fn graphics_are_ignored_when_off() {
        let mut t = TerminalState::new(20, 10);
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Off);
        t.set_graphics_host(host);
        t.process_output(b"\x1b_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\x1b\\x");
        assert!(t.drain_pty_write_queue().is_empty());
        assert_eq!(t.get_line(0)[0].c, 'x');
    }
}
