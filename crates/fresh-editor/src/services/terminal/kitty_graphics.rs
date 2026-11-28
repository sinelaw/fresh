//! Kitty graphics protocol for the embedded terminal.
//!
//! The emulator we embed (`alacritty_terminal` / `vte`) parses APC strings
//! (`ESC _ … ESC \`) and throws them away, so a program running in a Fresh
//! terminal that draws pictures with the kitty graphics protocol
//! (`ESC _ G <control> ; <payload> ESC \`) gets nothing: no image and no
//! reply to its support query, so it rightly concludes there is no support.
//!
//! # How images get to the screen
//!
//! Passing the escape codes straight to the outer terminal does not work: an
//! image there is anchored to the *outer* terminal's cursor and cells, while
//! the terminal pane is just a rectangle of cells Fresh repaints. The image
//! would not scroll with the pane's text, would not be clipped to the pane,
//! would cover popups and other splits, and the program's cursor would not
//! move past it.
//!
//! Instead every placement becomes **Unicode placeholders** — the protocol's
//! own answer for multiplexers (it is how tmux supports it):
//!
//! 1. The image data is sent on to the outer terminal under an id Fresh
//!    allocates ([`GraphicsHost`]), with a *virtual* placement (`U=1`) of the
//!    size the program asked for.
//! 2. Fresh writes the placement into the pane's grid as `U+10EEEE` cells,
//!    each carrying its row and column as combining diacritics, the image in
//!    its foreground color and the placement in its underline color, then
//!    moves the cursor past it as the protocol says.
//! 3. When the pane is drawn, each placeholder cell's ids are translated to
//!    the outer terminal's ([`KittyGraphics::resolve`]) and the outer terminal
//!    draws that piece of the image in that cell.
//!
//! Because the image now lives in text cells, everything the grid does —
//! scrolling, clipping to the pane, being covered by a popup, being
//! overwritten, the alternate screen — applies to it with no further work.
//!
//! The outer terminal must support Unicode placeholders (kitty ≥ 0.28,
//! Ghostty); see [`host_supports_kitty_graphics`].
//!
//! # Related queries
//!
//! Image programs size their output in pixels, so the PTY reports the pixel
//! size of its text area (`TIOCGWINSZ`), and `CSI 14 t` / `CSI 16 t` (text
//! area and cell size in pixels) are answered here — alacritty leaves the
//! first to its embedder and does not know the second.

use base64::Engine as _;
use std::collections::{BTreeMap, HashMap};
use std::sync::atomic::{AtomicBool, AtomicU32, Ordering};
use std::sync::{Arc, Mutex};

/// The Unicode placeholder character for kitty graphics.
pub const PLACEHOLDER: char = '\u{10EEEE}';

/// Row/column diacritics, from kitty's `rowcolumn-diacritics.txt`: the
/// diacritic at index `n` on a placeholder cell means row (or column) `n`.
const DIACRITICS: [u32; 297] = [
    0x0305, 0x030D, 0x030E, 0x0310, 0x0312, 0x033D, 0x033E, 0x033F, 0x0346, 0x034A, 0x034B,
    0x034C, 0x0350, 0x0351, 0x0352, 0x0357, 0x035B, 0x0363, 0x0364, 0x0365, 0x0366, 0x0367,
    0x0368, 0x0369, 0x036A, 0x036B, 0x036C, 0x036D, 0x036E, 0x036F, 0x0483, 0x0484, 0x0485,
    0x0486, 0x0487, 0x0592, 0x0593, 0x0594, 0x0595, 0x0597, 0x0598, 0x0599, 0x059C, 0x059D,
    0x059E, 0x059F, 0x05A0, 0x05A1, 0x05A8, 0x05A9, 0x05AB, 0x05AC, 0x05AF, 0x05C4, 0x0610,
    0x0611, 0x0612, 0x0613, 0x0614, 0x0615, 0x0616, 0x0617, 0x0657, 0x0658, 0x0659, 0x065A,
    0x065B, 0x065D, 0x065E, 0x06D6, 0x06D7, 0x06D8, 0x06D9, 0x06DA, 0x06DB, 0x06DC, 0x06DF,
    0x06E0, 0x06E1, 0x06E2, 0x06E4, 0x06E7, 0x06E8, 0x06EB, 0x06EC, 0x0730, 0x0732, 0x0733,
    0x0735, 0x0736, 0x073A, 0x073D, 0x073F, 0x0740, 0x0741, 0x0743, 0x0745, 0x0747, 0x0749,
    0x074A, 0x07EB, 0x07EC, 0x07ED, 0x07EE, 0x07EF, 0x07F0, 0x07F1, 0x07F3, 0x0816, 0x0817,
    0x0818, 0x0819, 0x081B, 0x081C, 0x081D, 0x081E, 0x081F, 0x0820, 0x0821, 0x0822, 0x0823,
    0x0825, 0x0826, 0x0827, 0x0829, 0x082A, 0x082B, 0x082C, 0x082D, 0x0951, 0x0953, 0x0954,
    0x0F82, 0x0F83, 0x0F86, 0x0F87, 0x135D, 0x135E, 0x135F, 0x17DD, 0x193A, 0x1A17, 0x1A75,
    0x1A76, 0x1A77, 0x1A78, 0x1A79, 0x1A7A, 0x1A7B, 0x1A7C, 0x1B6B, 0x1B6D, 0x1B6E, 0x1B6F,
    0x1B70, 0x1B71, 0x1B72, 0x1B73, 0x1CD0, 0x1CD1, 0x1CD2, 0x1CDA, 0x1CDB, 0x1CE0, 0x1DC0,
    0x1DC1, 0x1DC3, 0x1DC4, 0x1DC5, 0x1DC6, 0x1DC7, 0x1DC8, 0x1DC9, 0x1DCB, 0x1DCC, 0x1DD1,
    0x1DD2, 0x1DD3, 0x1DD4, 0x1DD5, 0x1DD6, 0x1DD7, 0x1DD8, 0x1DD9, 0x1DDA, 0x1DDB, 0x1DDC,
    0x1DDD, 0x1DDE, 0x1DDF, 0x1DE0, 0x1DE1, 0x1DE2, 0x1DE3, 0x1DE4, 0x1DE5, 0x1DE6, 0x1DFE,
    0x20D0, 0x20D1, 0x20D4, 0x20D5, 0x20D6, 0x20D7, 0x20DB, 0x20DC, 0x20E1, 0x20E7, 0x20E9,
    0x20F0, 0x2CEF, 0x2CF0, 0x2CF1, 0x2DE0, 0x2DE1, 0x2DE2, 0x2DE3, 0x2DE4, 0x2DE5, 0x2DE6,
    0x2DE7, 0x2DE8, 0x2DE9, 0x2DEA, 0x2DEB, 0x2DEC, 0x2DED, 0x2DEE, 0x2DEF, 0x2DF0, 0x2DF1,
    0x2DF2, 0x2DF3, 0x2DF4, 0x2DF5, 0x2DF6, 0x2DF7, 0x2DF8, 0x2DF9, 0x2DFA, 0x2DFB, 0x2DFC,
    0x2DFD, 0x2DFE, 0x2DFF, 0xA66F, 0xA67C, 0xA67D, 0xA6F0, 0xA6F1, 0xA8E0, 0xA8E1, 0xA8E2,
    0xA8E3, 0xA8E4, 0xA8E5, 0xA8E6, 0xA8E7, 0xA8E8, 0xA8E9, 0xA8EA, 0xA8EB, 0xA8EC, 0xA8ED,
    0xA8EE, 0xA8EF, 0xA8F0, 0xA8F1, 0xAAB0, 0xAAB2, 0xAAB3, 0xAAB7, 0xAAB8, 0xAABE, 0xAABF,
    0xAAC1, 0xFE20, 0xFE21, 0xFE22, 0xFE23, 0xFE24, 0xFE25, 0xFE26, 0x10A0F, 0x10A38,
    0x1D185, 0x1D186, 0x1D187, 0x1D188, 0x1D189, 0x1D1AA, 0x1D1AB, 0x1D1AC, 0x1D1AD, 0x1D242,
    0x1D243, 0x1D244,
];

/// The diacritic that encodes `index` (a row, a column, or an id's top byte).
pub fn diacritic(index: usize) -> Option<char> {
    DIACRITICS.get(index).and_then(|&cp| char::from_u32(cp))
}

/// The index a diacritic encodes, if it is one of the placeholder diacritics.
pub fn diacritic_index(c: char) -> Option<usize> {
    DIACRITICS.binary_search(&(c as u32)).ok()
}

/// A 24-bit id as the RGB color that encodes it on a placeholder cell.
pub fn id_to_rgb(id: u32) -> (u8, u8, u8) {
    ((id >> 16) as u8, (id >> 8) as u8, id as u8)
}

/// Largest base64 payload one transmission may accumulate (chunks included).
/// Generous enough for a raw 4K RGBA frame (~44 MiB encoded).
const MAX_TRANSMISSION_BYTES: usize = 128 << 20;
/// Largest single APC string the scanner keeps. A conforming client sends
/// direct data in chunks of at most 4096 bytes; anything far larger is junk.
const MAX_APC_BYTES: usize = 1 << 20;
/// Largest file a `t=f` / `t=t` transmission may name.
const MAX_FILE_BYTES: u64 = 256 << 20;
/// Image data kept for re-sending to a newly attached client (session mode).
const MAX_RETAINED_BYTES: usize = 256 << 20;
/// The tallest placement written into the grid, in rows.
const MAX_PLACEMENT_ROWS: u32 = 1000;
/// Cell size assumed when the outer terminal did not report one.
const FALLBACK_CELL_PX: (u16, u16) = (8, 16);

// ---------------------------------------------------------------------------
// Outer terminal capability
// ---------------------------------------------------------------------------

/// Whether the terminal Fresh itself runs in draws kitty graphics with
/// Unicode placeholders, judged from its environment (`get` reads a variable).
///
/// `FRESH_KITTY_GRAPHICS=1` / `0` overrides the guess. Otherwise: kitty
/// (`TERM=xterm-kitty` or `KITTY_WINDOW_ID`) and Ghostty (`TERM_PROGRAM=ghostty`
/// or `TERM=xterm-ghostty`), and not inside tmux or screen — those sit between
/// Fresh and the terminal that would draw, and need setting up first (see
/// [`host_wants_tmux_passthrough`]).
pub fn host_supports_kitty_graphics(get: impl Fn(&str) -> Option<String>) -> bool {
    if let Some(v) = get("FRESH_KITTY_GRAPHICS") {
        match v.trim() {
            "1" | "true" | "yes" | "on" => return true,
            "0" | "false" | "no" | "off" => return false,
            _ => {}
        }
    }
    if get("TMUX").is_some_and(|v| !v.is_empty()) || get("STY").is_some_and(|v| !v.is_empty()) {
        return false;
    }
    let term = get("TERM").unwrap_or_default();
    let term_program = get("TERM_PROGRAM").unwrap_or_default();
    term == "xterm-kitty"
        || get("KITTY_WINDOW_ID").is_some_and(|v| !v.is_empty())
        || term == "xterm-ghostty"
        || term_program.eq_ignore_ascii_case("ghostty")
}

/// Whether graphics sent to the outer terminal must be wrapped for tmux's
/// passthrough (`ESC P tmux; … ESC \`): Fresh runs inside tmux and graphics
/// were turned on explicitly. tmux needs `set -g allow-passthrough on`.
pub fn host_wants_tmux_passthrough(get: impl Fn(&str) -> Option<String>) -> bool {
    get("TMUX").is_some_and(|v| !v.is_empty())
}

/// The environment variables [`host_supports_kitty_graphics`] and
/// [`host_wants_tmux_passthrough`] read, for a session client to forward.
pub const HOST_ENV_VARS: &[&str] = &[
    "FRESH_KITTY_GRAPHICS",
    "TMUX",
    "STY",
    "TERM_PROGRAM",
    "KITTY_WINDOW_ID",
];

// ---------------------------------------------------------------------------
// GraphicsHost: the outer terminal, shared by every embedded terminal
// ---------------------------------------------------------------------------

/// The outer terminal as the embedded terminals see it: whether it can draw
/// kitty graphics, its cell size in pixels, the image ids allocated on it,
/// and the graphics commands waiting to be written to it.
///
/// One per editor, cloned (it is an `Arc`) into every terminal. The PTY
/// reader threads queue commands; the frame loop drains them with
/// [`Self::take_pending`] and writes them *before* the frame, so an image
/// reaches the outer terminal no later than the placeholders that show it.
#[derive(Clone, Default)]
pub struct GraphicsHost {
    inner: Arc<HostInner>,
}

#[derive(Default)]
struct HostInner {
    enabled: AtomicBool,
    tmux: AtomicBool,
    retain: AtomicBool,
    /// Cell size in pixels, `width << 16 | height`; 0 when unknown.
    cell_px: AtomicU32,
    next_id: AtomicU32,
    queue: Mutex<HostQueue>,
}

#[derive(Default)]
struct HostQueue {
    pending: Vec<u8>,
    /// Images alive on the outer terminal, by host id, with the commands
    /// that recreate them (when retained for replay).
    live: BTreeMap<u32, LiveImage>,
    retained_bytes: usize,
}

#[derive(Default)]
struct LiveImage {
    transmit: Vec<u8>,
    placements: BTreeMap<u32, Vec<u8>>,
}

impl LiveImage {
    fn bytes(&self) -> usize {
        self.transmit.len() + self.placements.values().map(Vec::len).sum::<usize>()
    }
}

impl std::fmt::Debug for GraphicsHost {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GraphicsHost")
            .field("enabled", &self.is_enabled())
            .field("cell_size", &self.cell_size())
            .finish()
    }
}

impl GraphicsHost {
    /// A host that cannot draw graphics until [`Self::set_enabled`].
    pub fn new() -> Self {
        Self::default()
    }

    /// Whether the outer terminal draws kitty graphics. While it does not,
    /// graphics commands are ignored (unanswered), as before this support.
    pub fn is_enabled(&self) -> bool {
        self.inner.enabled.load(Ordering::Relaxed)
    }

    pub fn set_enabled(&self, enabled: bool) {
        self.inner.enabled.store(enabled, Ordering::Relaxed);
    }

    /// Wrap commands for tmux passthrough ([`host_wants_tmux_passthrough`]).
    pub fn set_tmux_passthrough(&self, tmux: bool) {
        self.inner.tmux.store(tmux, Ordering::Relaxed);
    }

    /// Keep image data so [`Self::replay`] can re-send it to a terminal that
    /// attaches later (session mode). Off by default: an in-process editor
    /// has one terminal for its whole life.
    pub fn set_retain_for_replay(&self, retain: bool) {
        self.inner.retain.store(retain, Ordering::Relaxed);
    }

    /// The outer terminal's cell size in pixels, if known.
    pub fn cell_size(&self) -> Option<(u16, u16)> {
        let v = self.inner.cell_px.load(Ordering::Relaxed);
        let (w, h) = ((v >> 16) as u16, v as u16);
        (w > 0 && h > 0).then_some((w, h))
    }

    /// Record the outer terminal's cell size in pixels (0 = unknown).
    pub fn set_cell_size(&self, width: u16, height: u16) {
        let v = if width == 0 || height == 0 {
            0
        } else {
            (u32::from(width) << 16) | u32::from(height)
        };
        self.inner.cell_px.store(v, Ordering::Relaxed);
    }

    /// Record the cell size from a whole window's size in cells and pixels.
    pub fn set_cell_size_from_window(&self, cols: u16, rows: u16, px_w: u16, px_h: u16) {
        if cols == 0 || rows == 0 || px_w == 0 || px_h == 0 {
            return;
        }
        self.set_cell_size(px_w / cols, px_h / rows);
    }

    /// A fresh image id on the outer terminal. Ids stay within 24 bits so
    /// they fit a placeholder's true-color foreground.
    fn alloc_image_id(&self) -> u32 {
        loop {
            let id = self.inner.next_id.fetch_add(1, Ordering::Relaxed) & 0x00FF_FFFF;
            if id != 0 {
                return id;
            }
        }
    }

    fn wrap(&self, cmd: &[u8]) -> Vec<u8> {
        if !self.inner.tmux.load(Ordering::Relaxed) {
            return cmd.to_vec();
        }
        let mut out = Vec::with_capacity(cmd.len() + 16);
        out.extend_from_slice(b"\x1bPtmux;");
        for &b in cmd {
            if b == 0x1b {
                out.push(0x1b);
            }
            out.push(b);
        }
        out.extend_from_slice(b"\x1b\\");
        out
    }

    fn with_queue<R>(&self, f: impl FnOnce(&mut HostQueue) -> R) -> R {
        let mut q = self.inner.queue.lock().unwrap_or_else(|e| e.into_inner());
        f(&mut q)
    }

    fn transmit(&self, host_id: u32, cmd: Vec<u8>) {
        let wrapped = self.wrap(&cmd);
        let retain = self.inner.retain.load(Ordering::Relaxed);
        self.with_queue(|q| {
            q.pending.extend_from_slice(&wrapped);
            let image = LiveImage {
                transmit: if retain { cmd } else { Vec::new() },
                placements: BTreeMap::new(),
            };
            q.retained_bytes += image.bytes();
            if let Some(old) = q.live.insert(host_id, image) {
                q.retained_bytes -= old.bytes();
            }
            // Over budget: forget the oldest images' data. They stay listed
            // so they are still deleted; a later client just won't get them.
            if q.retained_bytes > MAX_RETAINED_BYTES {
                let mut excess = q.retained_bytes - MAX_RETAINED_BYTES;
                for image in q.live.values_mut() {
                    if excess == 0 {
                        break;
                    }
                    let freed = image.transmit.len().min(excess);
                    if !image.transmit.is_empty() {
                        excess -= freed;
                        q.retained_bytes -= image.transmit.len();
                        image.transmit = Vec::new();
                    }
                }
            }
        });
    }

    fn place(&self, host_id: u32, host_p: u32, cmd: Vec<u8>) {
        let wrapped = self.wrap(&cmd);
        let retain = self.inner.retain.load(Ordering::Relaxed);
        self.with_queue(|q| {
            q.pending.extend_from_slice(&wrapped);
            if let Some(image) = q.live.get_mut(&host_id) {
                let cmd = if retain { cmd } else { Vec::new() };
                q.retained_bytes += cmd.len();
                if let Some(old) = image.placements.insert(host_p, cmd) {
                    q.retained_bytes -= old.len();
                }
            }
        });
    }

    fn delete_placement(&self, host_id: u32, host_p: u32) {
        let cmd = self.wrap(format!("\x1b_Ga=d,d=i,i={host_id},p={host_p},q=2\x1b\\").as_bytes());
        self.with_queue(|q| {
            q.pending.extend_from_slice(&cmd);
            if let Some(image) = q.live.get_mut(&host_id) {
                if let Some(old) = image.placements.remove(&host_p) {
                    q.retained_bytes -= old.len();
                }
            }
        });
    }

    fn delete_image(&self, host_id: u32) {
        let cmd = self.wrap(format!("\x1b_Ga=d,d=I,i={host_id},q=2\x1b\\").as_bytes());
        self.with_queue(|q| {
            q.pending.extend_from_slice(&cmd);
            if let Some(old) = q.live.remove(&host_id) {
                q.retained_bytes -= old.bytes();
            }
        });
    }

    /// Take the graphics commands queued for the outer terminal. Write them
    /// before drawing the frame.
    pub fn take_pending(&self) -> Vec<u8> {
        self.with_queue(|q| std::mem::take(&mut q.pending))
    }

    /// Every live image and placement, for an outer terminal that has none of
    /// them yet (a client attaching to a session). Only what was retained
    /// ([`Self::set_retain_for_replay`]).
    pub fn replay(&self) -> Vec<u8> {
        self.with_queue(|q| {
            let mut out = Vec::new();
            for image in q.live.values() {
                if image.transmit.is_empty() {
                    continue;
                }
                out.extend(self.wrap(&image.transmit));
                for placement in image.placements.values() {
                    out.extend(self.wrap(placement));
                }
            }
            out
        })
    }

    /// Commands deleting every image this editor put on the outer terminal,
    /// for when it exits. Clears the bookkeeping.
    pub fn delete_all(&self) -> Vec<u8> {
        let ids: Vec<u32> = self.with_queue(|q| {
            q.pending.clear();
            q.retained_bytes = 0;
            std::mem::take(&mut q.live).into_keys().collect()
        });
        let mut out = Vec::new();
        for id in ids {
            out.extend(self.wrap(format!("\x1b_Ga=d,d=I,i={id},q=2\x1b\\").as_bytes()));
        }
        out
    }
}

/// One graphics command addressed to the outer terminal: control data plus a
/// base64 payload, split into chunks of at most 4096 bytes.
fn host_command(control: &str, payload: &[u8]) -> Vec<u8> {
    const CHUNK: usize = 4096;
    let mut out = Vec::with_capacity(payload.len() + 64);
    if payload.len() <= CHUNK {
        out.extend_from_slice(b"\x1b_G");
        out.extend_from_slice(control.as_bytes());
        if !payload.is_empty() {
            out.push(b';');
            out.extend_from_slice(payload);
        }
        out.extend_from_slice(b"\x1b\\");
        return out;
    }
    let mut chunks = payload.chunks(CHUNK).peekable();
    let mut first = true;
    while let Some(chunk) = chunks.next() {
        let more = u8::from(chunks.peek().is_some());
        out.extend_from_slice(b"\x1b_G");
        if first {
            out.extend_from_slice(control.as_bytes());
            out.extend_from_slice(format!(",m={more}").as_bytes());
            first = false;
        } else {
            out.extend_from_slice(format!("m={more},q=2").as_bytes());
        }
        out.push(b';');
        out.extend_from_slice(chunk);
        out.extend_from_slice(b"\x1b\\");
    }
    out
}

// ---------------------------------------------------------------------------
// Scanner: pull graphics commands and pixel-size queries out of PTY output
// ---------------------------------------------------------------------------

/// A step of PTY output, in order, as [`InterceptScanner::feed`] splits it.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Piece {
    /// Bytes of the input chunk to hand to the emulator.
    Pass(std::ops::Range<usize>),
    /// Bytes held back from an earlier chunk (a possible sequence start that
    /// turned out not to be one), to hand to the emulator.
    Held(Vec<u8>),
    /// A complete kitty graphics command: what follows `ESC _ G`.
    Graphics(Vec<u8>),
    /// `CSI 14 t` (text area size in pixels) or `CSI 16 t` (cell size).
    WindowOp(u8),
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
enum ScanState {
    #[default]
    Ground,
    /// After `ESC`.
    Esc,
    /// After `ESC _`.
    ApcStart,
    /// Inside `ESC _ G …`.
    Apc,
    /// After an `ESC` inside the APC: `\` ends it.
    ApcEsc,
    /// After `ESC [` and digits.
    Csi,
}

/// Resumable splitter of the PTY byte stream. Graphics commands and the
/// pixel-size queries are taken out (the emulator would drop them) and
/// everything else passes through untouched and in order, so replies keep
/// their order too — a client detects support by whether the graphics reply
/// arrives before the reply to the `DA1` it sends right after.
///
/// Sequences may straddle reads, so a possible start at the end of a chunk is
/// held back until the next one decides it.
#[derive(Debug, Default)]
pub(crate) struct InterceptScanner {
    state: ScanState,
    held: Vec<u8>,
    payload: Vec<u8>,
    overflow: bool,
}

impl InterceptScanner {
    pub(crate) fn feed(&mut self, data: &[u8]) -> Vec<Piece> {
        let mut out = Vec::new();
        let mut start = 0;
        let mut i = 0;
        while i < data.len() {
            let b = data[i];
            match self.state {
                ScanState::Ground => match data[i..].iter().position(|&b| b == 0x1b) {
                    None => i = data.len(),
                    Some(k) => {
                        i += k;
                        if start < i {
                            out.push(Piece::Pass(start..i));
                        }
                        self.held.clear();
                        self.held.push(0x1b);
                        self.state = ScanState::Esc;
                        i += 1;
                        start = i;
                    }
                },
                ScanState::Esc => match b {
                    b'_' => {
                        self.held.push(b);
                        self.state = ScanState::ApcStart;
                        i += 1;
                        start = i;
                    }
                    b'[' => {
                        self.held.push(b);
                        self.state = ScanState::Csi;
                        i += 1;
                        start = i;
                    }
                    _ => {
                        // Not ours: release the ESC and look at `b` afresh.
                        out.push(Piece::Held(std::mem::take(&mut self.held)));
                        self.state = ScanState::Ground;
                        start = i;
                    }
                },
                ScanState::ApcStart => {
                    if b == b'G' {
                        self.held.clear();
                        self.payload.clear();
                        self.overflow = false;
                        self.state = ScanState::Apc;
                        i += 1;
                        start = i;
                    } else {
                        // Some other APC: the emulator ignores it as before.
                        out.push(Piece::Held(std::mem::take(&mut self.held)));
                        self.state = ScanState::Ground;
                        start = i;
                    }
                }
                ScanState::Apc => {
                    let rest = &data[i..];
                    let end = rest.iter().position(|&b| b == 0x1b);
                    let body = &rest[..end.unwrap_or(rest.len())];
                    if self.payload.len() + body.len() > MAX_APC_BYTES {
                        self.overflow = true;
                        self.payload.clear();
                    } else if !self.overflow {
                        self.payload.extend_from_slice(body);
                    }
                    match end {
                        Some(k) => {
                            i += k + 1;
                            self.state = ScanState::ApcEsc;
                        }
                        None => i = data.len(),
                    }
                    start = i;
                }
                ScanState::ApcEsc => {
                    if b == b'\\' {
                        let payload = std::mem::take(&mut self.payload);
                        if !std::mem::take(&mut self.overflow) {
                            out.push(Piece::Graphics(payload));
                        }
                        self.state = ScanState::Ground;
                        i += 1;
                        start = i;
                    } else {
                        // An ESC that doesn't terminate the string cancels it
                        // and starts a new sequence.
                        self.payload.clear();
                        self.overflow = false;
                        self.held.clear();
                        self.held.push(0x1b);
                        self.state = ScanState::Esc;
                        start = i;
                    }
                }
                ScanState::Csi => {
                    if b.is_ascii_digit() && self.held.len() < 6 {
                        self.held.push(b);
                        i += 1;
                        start = i;
                    } else if b == b't' && (self.held[2..] == *b"14" || self.held[2..] == *b"16") {
                        let op = if self.held[2..] == *b"14" { 14 } else { 16 };
                        self.held.clear();
                        out.push(Piece::WindowOp(op));
                        self.state = ScanState::Ground;
                        i += 1;
                        start = i;
                    } else {
                        out.push(Piece::Held(std::mem::take(&mut self.held)));
                        self.state = ScanState::Ground;
                        start = i;
                    }
                }
            }
        }
        if self.state == ScanState::Ground && start < data.len() {
            out.push(Piece::Pass(start..data.len()));
        }
        out
    }
}

// ---------------------------------------------------------------------------
// Commands
// ---------------------------------------------------------------------------

/// A parsed graphics command's control data. Numbers default to 0 and
/// letters to their protocol defaults.
#[derive(Debug, Clone, Default)]
pub(crate) struct Command {
    /// `a`; `None` when absent (a continuation chunk).
    action: Option<u8>,
    medium: Option<u8>,
    format: Option<u32>,
    compression: Option<u8>,
    s: u32,
    v: u32,
    size: u32,
    offset: u32,
    i: u32,
    number: u32,
    p: u32,
    q: u32,
    more: bool,
    x: u32,
    y: u32,
    w: u32,
    h: u32,
    c: u32,
    r: u32,
    no_cursor_move: bool,
    unicode: bool,
    z: i32,
    delete: Option<u8>,
    feature: Option<u8>,
}

impl Command {
    /// Parse `<control>[;<payload>]`, returning the command and the payload.
    pub(crate) fn parse(raw: &[u8]) -> (Self, &[u8]) {
        let (control, payload) = match raw.iter().position(|&b| b == b';') {
            Some(k) => (&raw[..k], &raw[k + 1..]),
            None => (raw, &raw[raw.len()..]),
        };
        let mut cmd = Self::default();
        for pair in control.split(|&b| b == b',') {
            let Some(eq) = pair.iter().position(|&b| b == b'=') else {
                continue;
            };
            let (key, value) = (&pair[..eq], &pair[eq + 1..]);
            let [key] = key else { continue };
            let letter = value.first().copied().filter(|_| value.len() == 1);
            let num = std::str::from_utf8(value)
                .ok()
                .and_then(|s| s.parse::<i64>().ok());
            let unum = num.and_then(|n| u32::try_from(n).ok()).unwrap_or(0);
            match key {
                b'a' => cmd.action = letter,
                b't' => cmd.medium = letter,
                b'f' => cmd.format = num.and_then(|n| u32::try_from(n).ok()),
                b'o' => cmd.compression = letter,
                b's' => cmd.s = unum,
                b'v' => cmd.v = unum,
                b'S' => cmd.size = unum,
                b'O' => cmd.offset = unum,
                b'i' => cmd.i = unum,
                b'I' => cmd.number = unum,
                b'p' => cmd.p = unum,
                b'q' => cmd.q = unum,
                b'm' => cmd.more = unum == 1,
                b'x' => cmd.x = unum,
                b'y' => cmd.y = unum,
                b'w' => cmd.w = unum,
                b'h' => cmd.h = unum,
                b'c' => cmd.c = unum,
                b'r' => cmd.r = unum,
                b'C' => cmd.no_cursor_move = unum == 1,
                b'U' => cmd.unicode = unum == 1,
                b'z' => cmd.z = num.and_then(|n| i32::try_from(n).ok()).unwrap_or(0),
                b'd' => cmd.delete = letter,
                b'e' => cmd.feature = letter,
                _ => {}
            }
        }
        (cmd, payload)
    }

    fn format(&self) -> u32 {
        self.format.unwrap_or(32)
    }
}

// ---------------------------------------------------------------------------
// Per-terminal state
// ---------------------------------------------------------------------------

/// What [`KittyGraphics::handle`] needs to know about the terminal's grid.
pub(crate) trait GridView {
    /// Cursor (column, row) on screen.
    fn cursor(&self) -> (u16, u16);
    /// Screen size (columns, rows).
    fn size(&self) -> (u16, u16);
    /// The (image, placement) keys of the placeholder cells on screen for
    /// which `at(column, row)` holds.
    fn placeholder_keys(&self, at: &dyn Fn(u16, u16) -> bool) -> Vec<(u32, u32)>;
}

/// Placeholders to write into the grid at the cursor.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Draw {
    /// The image id the cells carry (foreground color, plus a third
    /// diacritic for the top byte).
    pub image: u32,
    /// The placement id the cells carry (underline color), never 0.
    pub placement: u32,
    pub cols: u16,
    pub rows: u16,
    pub move_cursor: bool,
}

/// What a handled command asks of the terminal.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Outcome {
    /// Reply to write back to the program.
    pub reply: Option<String>,
    pub draw: Option<Draw>,
}

#[derive(Debug)]
struct Image {
    host_id: u32,
    width: u32,
    height: u32,
}

/// Where a placeholder cell's (image, placement) key points on the outer
/// terminal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Target {
    image: u32,
    placement: u32,
    host_image: u32,
    host_placement: u32,
    z: i32,
    /// Created by the program with `U=1`: only deletions by id remove it.
    virtual_: bool,
}

#[derive(Debug)]
struct Pending {
    cmd: Command,
    data: Vec<u8>,
    too_big: bool,
}

/// One terminal's kitty graphics: the program's images, its placements, and
/// how the placeholder cells in the grid map to the outer terminal.
#[derive(Debug, Default)]
pub(crate) struct KittyGraphics {
    host: GraphicsHost,
    /// The program's images, by the id it knows them by.
    images: HashMap<u32, Image>,
    /// Image number (`I`) → the newest image id carrying it.
    numbers: HashMap<u32, u32>,
    /// Placeholder cell key (image, placement) → outer terminal.
    targets: HashMap<(u32, u32), Target>,
    /// A chunked transmission in progress.
    pending: Option<Pending>,
    /// Ids for images the program gave no id (or only a number).
    next_assigned_id: u32,
    /// Placement ids for the placeholders Fresh writes.
    next_placement: u32,
}

/// Placement ids Fresh writes into the grid count down from the top of the
/// 24 bits an underline color carries, away from the small ids programs use.
const SYNTHETIC_PLACEMENT_TOP: u32 = 0x00FF_FFFF;
const SYNTHETIC_PLACEMENT_FLOOR: u32 = 0x00F0_0000;
/// Ids for images transmitted without one start here.
const ASSIGNED_ID_BASE: u32 = 0x7F00_0000;

impl Drop for KittyGraphics {
    fn drop(&mut self) {
        for image in self.images.values() {
            self.host.delete_image(image.host_id);
        }
    }
}

type Result<T> = std::result::Result<T, String>;

impl KittyGraphics {
    pub(crate) fn set_host(&mut self, host: GraphicsHost) {
        self.host = host;
    }

    pub(crate) fn host(&self) -> &GraphicsHost {
        &self.host
    }

    /// The outer terminal's (image, placement) for a placeholder cell keyed
    /// (`image`, `placement`), if it shows anything. A cell without a
    /// placement id takes any placement of its image.
    pub(crate) fn resolve(&self, image: u32, placement: u32) -> Option<(u32, u32)> {
        let target = self.targets.get(&(image, placement)).or_else(|| {
            (placement == 0)
                .then(|| self.targets.values().find(|t| t.image == image))
                .flatten()
        })?;
        Some((target.host_image, target.host_placement))
    }

    /// Whether any placement is live (the grid may hold placeholders).
    pub(crate) fn has_placements(&self) -> bool {
        !self.targets.is_empty()
    }

    /// Handle one command (what followed `ESC _ G`).
    pub(crate) fn handle(&mut self, raw: &[u8], grid: &dyn GridView) -> Outcome {
        if !self.host.is_enabled() {
            // No graphics on the outer terminal: stay silent, so a program's
            // support query goes unanswered and it falls back to text.
            return Outcome::default();
        }
        let (cmd, payload) = Command::parse(raw);

        // A continuation chunk carries no action (or `a=f` for frames).
        if let Some(pending) = self.pending.as_mut() {
            if cmd.action.is_none() {
                if pending.data.len() + payload.len() > MAX_TRANSMISSION_BYTES {
                    pending.too_big = true;
                    pending.data = Vec::new();
                } else if !pending.too_big {
                    pending.data.extend_from_slice(payload);
                }
                if cmd.more {
                    return Outcome::default();
                }
                let Pending {
                    cmd: first,
                    data,
                    too_big,
                } = self.pending.take().expect("pending checked above");
                let mut first = first;
                // The last chunk's `q` decides the reply's suppression.
                if cmd.q != 0 {
                    first.q = cmd.q;
                }
                if too_big {
                    return reply(&first, Err("EFBIG:image data too large".into()));
                }
                return self.complete(first, data, grid);
            }
            // Anything else aborts the upload.
            self.pending = None;
        }

        if cmd.i != 0 && cmd.number != 0 {
            return reply(&cmd, Err("EINVAL:both i and I specified".into()));
        }
        match cmd.action.unwrap_or(b't') {
            b't' | b'T' | b'q' => {
                if cmd.more {
                    if cmd.action == Some(b'q') {
                        // Queries are answered at once; chunked ones are not
                        // worth supporting.
                        return reply(&cmd, Err("EINVAL:chunked query".into()));
                    }
                    self.pending = Some(Pending {
                        cmd,
                        data: payload.to_vec(),
                        too_big: payload.len() > MAX_TRANSMISSION_BYTES,
                    });
                    return Outcome::default();
                }
                let data = payload.to_vec();
                self.complete(cmd, data, grid)
            }
            b'p' => {
                let result = self.put(&cmd, grid);
                reply_with(&cmd, result)
            }
            b'd' => {
                self.delete(&cmd, grid);
                Outcome::default()
            }
            // Animation (`f`, `a`, `c`) is not supported.
            _ => reply(&cmd, Err("EINVAL:unsupported action".into())),
        }
    }

    /// A transmission (or query) whose data has fully arrived.
    fn complete(&mut self, mut cmd: Command, data: Vec<u8>, grid: &dyn GridView) -> Outcome {
        if cmd.action == Some(b'q') {
            if let Some(feature) = cmd.feature {
                return feature_reply(&cmd, feature);
            }
            let result = load(&cmd, &data).map(|_| ());
            return reply(&cmd, result);
        }
        let loaded = match load(&cmd, &data) {
            Ok(loaded) => loaded,
            Err(e) => return reply(&cmd, Err(e)),
        };

        // The id the program will know this image by.
        let id = if cmd.i != 0 {
            cmd.i
        } else {
            let id = self.assign_id();
            if cmd.number != 0 {
                self.numbers.insert(cmd.number, id);
                cmd.i = id; // reported back with the number
            }
            id
        };
        // Same id again replaces the image, and its placements go with it.
        if let Some(old) = self.images.remove(&id) {
            self.drop_targets(|t| t.image == id, false);
            self.host.delete_image(old.host_id);
        }

        let host_id = self.host.alloc_image_id();
        let mut control = format!("a=t,q=2,i={host_id},t=d,f={}", cmd.format());
        if cmd.s != 0 {
            control.push_str(&format!(",s={}", cmd.s));
        }
        if cmd.v != 0 {
            control.push_str(&format!(",v={}", cmd.v));
        }
        if cmd.compression == Some(b'z') {
            control.push_str(",o=z");
            if cmd.size != 0 && cmd.medium.unwrap_or(b'd') == b'd' {
                control.push_str(&format!(",S={}", cmd.size));
            }
        }
        self.host
            .transmit(host_id, host_command(&control, &loaded.base64));
        self.images.insert(
            id,
            Image {
                host_id,
                width: loaded.width,
                height: loaded.height,
            },
        );

        if cmd.action == Some(b'T') {
            cmd.i = if cmd.i == 0 { id } else { cmd.i };
            let result = self.put_image(id, &cmd, grid);
            return reply_with(&cmd, result);
        }
        reply(&cmd, Ok(()))
    }

    fn assign_id(&mut self) -> u32 {
        loop {
            let id = ASSIGNED_ID_BASE.wrapping_add(self.next_assigned_id);
            self.next_assigned_id = self.next_assigned_id.wrapping_add(1);
            if id != 0 && !self.images.contains_key(&id) {
                return id;
            }
        }
    }

    /// `a=p`: show an image transmitted earlier.
    fn put(&mut self, cmd: &Command, grid: &dyn GridView) -> Result<Option<Draw>> {
        let id = if cmd.i != 0 {
            cmd.i
        } else if cmd.number != 0 {
            *self
                .numbers
                .get(&cmd.number)
                .ok_or_else(|| "ENOENT:no image with this number".to_string())?
        } else {
            return Err("EINVAL:no image id".into());
        };
        self.put_image(id, cmd, grid)
    }

    fn put_image(&mut self, id: u32, cmd: &Command, grid: &dyn GridView) -> Result<Option<Draw>> {
        let image = self
            .images
            .get(&id)
            .ok_or_else(|| "ENOENT:no such image".to_string())?;
        let host_image = image.host_id;

        if cmd.unicode {
            // The program writes the placeholders itself; its cells carry its
            // own ids, which `resolve` maps.
            let host_placement = self.alloc_placement();
            let mut control = format!("a=p,U=1,q=2,i={host_image},p={host_placement}");
            push_nonzero(&mut control, &[('c', cmd.c), ('r', cmd.r)]);
            push_source_rect(&mut control, cmd, None);
            self.replace_target(Target {
                image: id,
                placement: cmd.p,
                host_image,
                host_placement,
                z: cmd.z,
                virtual_: true,
            });
            self.host
                .place(host_image, host_placement, host_command(&control, &[]));
            return Ok(None);
        }

        let (cols, rows, src_w) = self.footprint(image, cmd, grid);
        let placement = self.alloc_placement();
        let mut control = format!("a=p,U=1,q=2,i={host_image},p={placement},c={cols},r={rows}");
        push_source_rect(&mut control, cmd, src_w);
        if cmd.p != 0 {
            // A program placement id names one placement: showing it again
            // moves it, so the cells written for the old one go blank.
            self.drop_targets(|t| t.image == id && t.placement == cmd.p && !t.virtual_, false);
        }
        self.targets.insert(
            (id, placement),
            Target {
                image: id,
                placement: cmd.p,
                host_image,
                host_placement: placement,
                z: cmd.z,
                virtual_: false,
            },
        );
        self.host
            .place(host_image, placement, host_command(&control, &[]));
        Ok(Some(Draw {
            image: id,
            placement,
            cols,
            rows,
            move_cursor: !cmd.no_cursor_move,
        }))
    }

    /// The cells a placement covers, clipped to the screen: (columns, rows,
    /// source width when clipping cut the image's right side off).
    fn footprint(&self, image: &Image, cmd: &Command, grid: &dyn GridView) -> (u16, u16, Option<u32>) {
        let (cw, ch) = self.host.cell_size().unwrap_or(FALLBACK_CELL_PX);
        let (cw, ch) = (f64::from(cw), f64::from(ch));
        let src_w = if cmd.w != 0 {
            cmd.w
        } else {
            image.width.saturating_sub(cmd.x)
        };
        let src_h = if cmd.h != 0 {
            cmd.h
        } else {
            image.height.saturating_sub(cmd.y)
        };
        let (w, h) = (f64::from(src_w.max(1)), f64::from(src_h.max(1)));
        let (cols, rows) = match (cmd.c, cmd.r) {
            (0, 0) => ((w / cw).ceil(), (h / ch).ceil()),
            (c, 0) => {
                let c = f64::from(c);
                (c, (c * cw * h / w / ch).ceil())
            }
            (0, r) => {
                let r = f64::from(r);
                ((r * ch * w / h / cw).ceil(), r)
            }
            (c, r) => (f64::from(c), f64::from(r)),
        };
        let cols = (cols as u32).max(1);
        let mut rows = (rows as u32).clamp(1, MAX_PLACEMENT_ROWS);

        let (screen_cols, screen_rows) = grid.size();
        let (cur_col, cur_row) = grid.cursor();
        let room = u32::from(screen_cols.saturating_sub(cur_col)).max(1);
        if cmd.no_cursor_move {
            // The cursor stays put, so the placeholders must not scroll the
            // screen under it: clip at the bottom.
            rows = rows.min(u32::from(screen_rows.saturating_sub(cur_row)).max(1));
        }
        if cols > room {
            // Too wide for the rest of the row: show its left part, as kitty
            // does, by cutting the source rectangle down to what fits.
            let cut = (f64::from(src_w) * f64::from(room) / f64::from(cols)).round() as u32;
            return (room as u16, rows as u16, Some(cut.max(1)));
        }
        (cols as u16, rows as u16, None)
    }

    fn alloc_placement(&mut self) -> u32 {
        let span = SYNTHETIC_PLACEMENT_TOP - SYNTHETIC_PLACEMENT_FLOOR;
        loop {
            let p = SYNTHETIC_PLACEMENT_TOP - (self.next_placement % span);
            self.next_placement = self.next_placement.wrapping_add(1);
            if !self.targets.values().any(|t| t.host_placement == p) {
                return p;
            }
        }
    }

    fn replace_target(&mut self, target: Target) {
        if let Some(old) = self.targets.insert((target.image, target.placement), target) {
            self.host.delete_placement(old.host_image, old.host_placement);
        }
    }

    /// Remove the placements `which` selects, on the outer terminal too; with
    /// `free`, also the images left with no placement.
    fn drop_targets(&mut self, which: impl Fn(&Target) -> bool, free: bool) {
        let doomed: Vec<(u32, u32)> = self
            .targets
            .iter()
            .filter(|(_, t)| which(t))
            .map(|(k, _)| *k)
            .collect();
        let mut touched = Vec::new();
        for key in doomed {
            if let Some(t) = self.targets.remove(&key) {
                self.host.delete_placement(t.host_image, t.host_placement);
                touched.push(t.image);
            }
        }
        if free {
            for id in touched {
                self.free_if_unplaced(id);
            }
        }
    }

    fn free_if_unplaced(&mut self, id: u32) {
        if self.targets.values().any(|t| t.image == id) {
            return;
        }
        if let Some(image) = self.images.remove(&id) {
            self.host.delete_image(image.host_id);
            self.numbers.retain(|_, v| *v != id);
        }
    }

    fn delete_image_by_id(&mut self, id: u32, p: u32, free: bool) {
        if p != 0 {
            self.drop_targets(|t| t.image == id && t.placement == p, false);
            // A placement Fresh drew is keyed by its own id; the program's
            // id for it is `placement`.
            if free {
                self.free_if_unplaced(id);
            }
            return;
        }
        self.drop_targets(|t| t.image == id, false);
        if free {
            self.free_if_unplaced(id);
        }
    }

    /// `a=d`: lower case removes placements, upper case also frees images
    /// left unplaced. Positional deletions look at the placeholder cells on
    /// screen and never touch the program's own virtual placements.
    fn delete(&mut self, cmd: &Command, grid: &dyn GridView) {
        let which = cmd.delete.unwrap_or(b'a');
        let free = which.is_ascii_uppercase();
        let (x, y) = (
            cmd.x.saturating_sub(1).min(u32::from(u16::MAX)) as u16,
            cmd.y.saturating_sub(1).min(u32::from(u16::MAX)) as u16,
        );
        let on_screen = |at: &dyn Fn(u16, u16) -> bool| -> Vec<(u32, u32)> { grid.placeholder_keys(at) };
        let keys = match which.to_ascii_lowercase() {
            b'i' => {
                self.delete_image_by_id(cmd.i, cmd.p, free);
                return;
            }
            b'n' => {
                if let Some(&id) = self.numbers.get(&cmd.number) {
                    self.delete_image_by_id(id, cmd.p, free);
                }
                return;
            }
            b'r' => {
                let (lo, hi) = (cmd.x, cmd.y);
                let ids: Vec<u32> = self
                    .images
                    .keys()
                    .copied()
                    .filter(|id| (lo..=hi).contains(id))
                    .collect();
                for id in ids {
                    self.delete_image_by_id(id, 0, free);
                }
                return;
            }
            b'z' => {
                let z = cmd.z;
                let ids: Vec<u32> = self.targets.values().map(|t| t.image).collect();
                self.drop_targets(|t| !t.virtual_ && t.z == z, false);
                if free {
                    for id in ids {
                        self.free_if_unplaced(id);
                    }
                }
                return;
            }
            b'a' => on_screen(&|_, _| true),
            b'c' => {
                let (cx, cy) = grid.cursor();
                on_screen(&move |c, r| c == cx && r == cy)
            }
            b'p' => on_screen(&move |c, r| c == x && r == y),
            b'q' => {
                let z = cmd.z;
                let keys = on_screen(&move |c, r| c == x && r == y);
                keys.into_iter()
                    .filter(|k| self.targets.get(k).is_some_and(|t| t.z == z))
                    .collect()
            }
            b'x' => on_screen(&move |c, _| c == x),
            b'y' => on_screen(&move |_, r| r == y),
            // Animation frames (`f`) and anything unknown.
            _ => return,
        };
        let keys: std::collections::HashSet<(u32, u32)> = keys.into_iter().collect();
        self.drop_targets(
            |t| !t.virtual_ && keys.contains(&(t.image, t.host_placement)),
            free,
        );
    }
}

fn push_nonzero(control: &mut String, pairs: &[(char, u32)]) {
    for &(k, v) in pairs {
        if v != 0 {
            control.push_str(&format!(",{k}={v}"));
        }
    }
}

fn push_source_rect(control: &mut String, cmd: &Command, clipped_w: Option<u32>) {
    let w = clipped_w.unwrap_or(cmd.w);
    push_nonzero(control, &[('x', cmd.x), ('y', cmd.y), ('w', w), ('h', cmd.h)]);
}

/// The reply to a command, honoring `q` and sent only when it carried an id.
fn reply(cmd: &Command, result: Result<()>) -> Outcome {
    Outcome {
        reply: reply_text(cmd, &result),
        draw: None,
    }
}

fn reply_with(cmd: &Command, result: Result<Option<Draw>>) -> Outcome {
    match result {
        Ok(draw) => Outcome {
            reply: reply_text(cmd, &Ok(())),
            draw,
        },
        Err(e) => reply(cmd, Err(e)),
    }
}

fn reply_text(cmd: &Command, result: &Result<()>) -> Option<String> {
    if cmd.i == 0 && cmd.number == 0 {
        return None;
    }
    let message = match result {
        Ok(()) if cmd.q >= 1 => return None,
        Ok(()) => "OK",
        Err(_) if cmd.q >= 2 => return None,
        Err(e) => e.as_str(),
    };
    let mut keys = format!("i={}", cmd.i);
    if cmd.number != 0 {
        keys.push_str(&format!(",I={}", cmd.number));
    }
    if cmd.p != 0 {
        keys.push_str(&format!(",p={}", cmd.p));
    }
    Some(format!("\x1b_G{keys};{message}\x1b\\"))
}

/// The answer to a feature query (`a=q,e=<action>`): the keys asked about
/// that are supported, with their values.
fn feature_reply(cmd: &Command, feature: u8) -> Outcome {
    if !matches!(feature, b't' | b'T' | b'p' | b'q' | b'd') {
        return reply(cmd, Err("EINVAL:unsupported action".into()));
    }
    if cmd.i == 0 || cmd.q >= 1 {
        return Outcome::default();
    }
    let mut keys = format!("i={},e={}", cmd.i, feature as char);
    if cmd.unicode {
        keys.push_str(",U=1");
    }
    if cmd.no_cursor_move {
        keys.push_str(",C=1");
    }
    if let Some(t) = cmd.medium.filter(|t| matches!(t, b'd' | b'f' | b't')) {
        keys.push_str(&format!(",t={}", t as char));
    }
    if cmd.compression == Some(b'z') {
        keys.push_str(",o=z");
    }
    if let Some(f) = cmd.format.filter(|f| matches!(f, 24 | 32 | 100)) {
        keys.push_str(&format!(",f={f}"));
    }
    Outcome {
        reply: Some(format!("\x1b_G{keys};OK\x1b\\")),
        draw: None,
    }
}

/// An image's data, ready to send on: base64, plus its size in pixels when
/// known.
struct Loaded {
    base64: Vec<u8>,
    width: u32,
    height: u32,
}

/// Turn a transmission's payload into direct data for the outer terminal.
/// Files are read here (the outer terminal may be on another machine).
fn load(cmd: &Command, payload: &[u8]) -> Result<Loaded> {
    let format = cmd.format();
    if !matches!(format, 24 | 32 | 100) {
        return Err("EINVAL:unsupported format".into());
    }
    if cmd.compression.is_some_and(|o| o != b'z') {
        return Err("EINVAL:unsupported compression".into());
    }
    let base64 = match cmd.medium.unwrap_or(b'd') {
        b'd' => payload
            .iter()
            .copied()
            .filter(|b| !b.is_ascii_whitespace())
            .collect::<Vec<u8>>(),
        b'f' | b't' => {
            let bytes = read_image_file(cmd, payload).ok_or("EBADF:Failed to read image file")?;
            base64::engine::general_purpose::STANDARD
                .encode(bytes)
                .into_bytes()
        }
        _ => return Err("EBADF:Failed to read image file".into()),
    };
    if base64.is_empty() {
        return Err("ENODATA:no image data".into());
    }
    let (width, height) = if format == 100 {
        if cmd.compression.is_some() {
            (cmd.s, cmd.v)
        } else {
            png_size(&base64).ok_or("EINVAL:not a PNG image")?
        }
    } else {
        if cmd.s == 0 || cmd.v == 0 {
            return Err("EINVAL:missing image size".into());
        }
        (cmd.s, cmd.v)
    };
    Ok(Loaded {
        base64,
        width,
        height,
    })
}

/// The pixel size in a PNG's header, from the start of its base64.
fn png_size(base64: &[u8]) -> Option<(u32, u32)> {
    // 24 bytes of header = 32 base64 characters.
    let head = base64.get(..32)?;
    let bytes = base64::engine::general_purpose::STANDARD.decode(head).ok()?;
    if bytes.get(..8)? != b"\x89PNG\r\n\x1a\n" || bytes.get(12..16)? != b"IHDR" {
        return None;
    }
    let width = u32::from_be_bytes(bytes.get(16..20)?.try_into().ok()?);
    let height = u32::from_be_bytes(bytes.get(20..24)?.try_into().ok()?);
    Some((width, height))
}

/// Read the file a `t=f` / `t=t` transmission names, with the protocol's
/// safety rules: a regular file, not under `/proc`, `/sys` or `/dev`; a
/// temporary file is deleted afterwards only from a temp directory and when
/// its path contains `tty-graphics-protocol`.
fn read_image_file(cmd: &Command, payload: &[u8]) -> Option<Vec<u8>> {
    use std::io::{Read, Seek, SeekFrom};
    let decoded = base64::engine::general_purpose::STANDARD
        .decode(payload)
        .ok()?;
    let path = std::path::PathBuf::from(String::from_utf8(decoded).ok()?);
    let real = std::fs::canonicalize(&path).ok()?;
    if ["/proc", "/sys", "/dev"]
        .iter()
        .any(|p| real.starts_with(p))
    {
        return None;
    }
    let meta = std::fs::metadata(&real).ok()?;
    if !meta.is_file() || meta.len() > MAX_FILE_BYTES {
        return None;
    }
    let mut file = std::fs::File::open(&real).ok()?;
    if cmd.offset != 0 {
        file.seek(SeekFrom::Start(u64::from(cmd.offset))).ok()?;
    }
    let mut bytes = Vec::new();
    if cmd.size != 0 {
        file.take(u64::from(cmd.size)).read_to_end(&mut bytes).ok()?;
    } else {
        file.read_to_end(&mut bytes).ok()?;
    }
    if cmd.medium == Some(b't') && is_deletable_temp_file(&real) {
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&real);
    }
    Some(bytes)
}

fn is_deletable_temp_file(path: &std::path::Path) -> bool {
    if !path.to_string_lossy().contains("tty-graphics-protocol") {
        return false;
    }
    let mut dirs = vec![
        std::path::PathBuf::from("/tmp"),
        std::path::PathBuf::from("/dev/shm"),
        std::env::temp_dir(),
    ];
    if let Some(t) = std::env::var_os("TMPDIR") {
        dirs.push(t.into());
    }
    dirs.iter().any(|d| {
        std::fs::canonicalize(d)
            .map(|d| path.starts_with(d))
            .unwrap_or(false)
    })
}

/// The placeholder text for `draw`, starting at the cursor in column `x0`:
/// rows of `U+10EEEE` + row diacritic + column diacritic (+ the image id's
/// top byte), each row after the first starting back at `x0` one line down.
pub(crate) fn placeholder_text(draw: &Draw, x0: u16) -> String {
    let (r, g, b) = id_to_rgb(draw.image);
    let (ur, ug, ub) = id_to_rgb(draw.placement);
    let mut s = format!("\x1b[38;2;{r};{g};{b};58;2;{ur};{ug};{ub}m");
    let top = (draw.image >> 24) as usize;
    let top = (top != 0).then(|| diacritic(top)).flatten();
    for row in 0..draw.rows {
        if row > 0 {
            // CR clears a pending wrap; IND moves down, scrolling if needed.
            s.push_str("\r\x1bD");
            if x0 > 0 {
                s.push_str(&format!("\x1b[{}G", x0 + 1));
            }
        }
        let row_mark = diacritic(row as usize);
        for col in 0..draw.cols {
            s.push(PLACEHOLDER);
            if let (Some(rm), Some(cm)) = (row_mark, diacritic(col as usize)) {
                s.push(rm);
                s.push(cm);
                if let Some(t) = top {
                    s.push(t);
                }
            }
        }
    }
    s
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Screen {
        cursor: (u16, u16),
        size: (u16, u16),
        cells: Vec<(u16, u16, (u32, u32))>,
    }

    impl GridView for Screen {
        fn cursor(&self) -> (u16, u16) {
            self.cursor
        }
        fn size(&self) -> (u16, u16) {
            self.size
        }
        fn placeholder_keys(&self, at: &dyn Fn(u16, u16) -> bool) -> Vec<(u32, u32)> {
            self.cells
                .iter()
                .filter(|(c, r, _)| at(*c, *r))
                .map(|(_, _, k)| *k)
                .collect()
        }
    }

    fn screen() -> Screen {
        Screen {
            cursor: (0, 0),
            size: (80, 24),
            cells: Vec::new(),
        }
    }

    fn enabled() -> KittyGraphics {
        let host = GraphicsHost::new();
        host.set_enabled(true);
        host.set_cell_size(10, 20);
        let mut k = KittyGraphics::default();
        k.set_host(host);
        k
    }

    fn b64(bytes: &[u8]) -> String {
        base64::engine::general_purpose::STANDARD.encode(bytes)
    }

    fn png(width: u32, height: u32) -> Vec<u8> {
        let mut v = b"\x89PNG\r\n\x1a\n\0\0\0\x0dIHDR".to_vec();
        v.extend_from_slice(&width.to_be_bytes());
        v.extend_from_slice(&height.to_be_bytes());
        v.extend_from_slice(b"\x08\x06\0\0\0rest-of-png");
        v
    }

    #[test]
    fn diacritics_are_sorted_combining_marks() {
        assert!(DIACRITICS.windows(2).all(|w| w[0] < w[1]));
        assert_eq!(diacritic(0), Some('\u{0305}'));
        assert_eq!(diacritic_index('\u{030D}'), Some(1));
        // Each attaches to the placeholder as one grapheme of width 1, which
        // is what the emulator and the frame renderer both rely on.
        use unicode_segmentation::UnicodeSegmentation;
        use unicode_width::UnicodeWidthStr;
        for &cp in &DIACRITICS {
            let s: String = [PLACEHOLDER, char::from_u32(cp).unwrap()].iter().collect();
            assert_eq!(s.graphemes(true).count(), 1, "U+{cp:04X}");
            assert_eq!(s.width(), 1, "U+{cp:04X}");
        }
    }

    #[test]
    fn scanner_extracts_graphics_and_passes_the_rest_in_order() {
        let mut s = InterceptScanner::default();
        let data = b"ab\x1b_Ga=q,i=1;AAAA\x1b\\\x1b[c\x1b[16tz";
        let pieces = s.feed(data);
        assert_eq!(
            pieces,
            vec![
                Piece::Pass(0..2),
                Piece::Graphics(b"a=q,i=1;AAAA".to_vec()),
                Piece::Held(b"\x1b[".to_vec()),
                Piece::Pass(22..23),
                Piece::WindowOp(16),
                Piece::Pass(28..29),
            ]
        );
    }

    #[test]
    fn scanner_resumes_across_chunk_boundaries() {
        let data = b"x\x1b_Gi=7;QUJD\x1b\\y\x1b[14t";
        for split in 0..data.len() {
            let mut s = InterceptScanner::default();
            let mut passed = Vec::new();
            let mut events = Vec::new();
            for chunk in [&data[..split], &data[split..]] {
                for piece in s.feed(chunk) {
                    match piece {
                        Piece::Pass(r) => passed.extend_from_slice(&chunk[r]),
                        Piece::Held(b) => passed.extend_from_slice(&b),
                        other => events.push(other),
                    }
                }
            }
            assert_eq!(passed, b"xy", "split at {split}");
            assert_eq!(
                events,
                vec![Piece::Graphics(b"i=7;QUJD".to_vec()), Piece::WindowOp(14)],
                "split at {split}"
            );
        }
    }

    #[test]
    fn scanner_leaves_other_sequences_alone() {
        let data = b"\x1b]0;title\x07\x1b_Xother\x1b\\\x1b[1;31m\x1b[18t\x1bM";
        let mut s = InterceptScanner::default();
        let mut passed = Vec::new();
        for piece in s.feed(data) {
            match piece {
                Piece::Pass(r) => passed.extend_from_slice(&data[r]),
                Piece::Held(b) => passed.extend_from_slice(&b),
                other => panic!("unexpected {other:?}"),
            }
        }
        assert_eq!(passed, data);
    }

    #[test]
    fn query_is_answered_only_when_the_host_draws_graphics() {
        let mut k = KittyGraphics::default();
        let q = b"i=31,s=1,v=1,a=q,t=d,f=24;AAAA";
        assert_eq!(k.handle(q, &screen()), Outcome::default());
        let mut k = enabled();
        assert_eq!(
            k.handle(q, &screen()).reply.as_deref(),
            Some("\x1b_Gi=31;OK\x1b\\")
        );
        // Nothing is stored or sent for a query.
        assert!(k.images.is_empty());
        assert!(k.host().take_pending().is_empty());
    }

    #[test]
    fn transmit_and_display_writes_placeholders_and_sends_the_image() {
        let mut k = enabled();
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(25, 50)));
        let out = k.handle(cmd.as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=5;OK\x1b\\"));
        let draw = out.draw.expect("a placement to draw");
        // 25x50 px over 10x20 px cells → 3 columns, 3 rows.
        assert_eq!((draw.cols, draw.rows, draw.image), (3, 3, 5));
        assert!(draw.move_cursor);
        let host = String::from_utf8(k.host().take_pending()).unwrap();
        assert!(host.starts_with("\x1b_Ga=t,q=2,i=1,t=d,f=100;"), "{host}");
        assert!(host.contains(&format!(
            "\x1b_Ga=p,U=1,q=2,i=1,p={},c=3,r=3\x1b\\",
            draw.placement
        )));
        assert_eq!(k.resolve(5, draw.placement), Some((1, draw.placement)));
    }

    #[test]
    fn chunked_transmission_completes_on_the_last_chunk() {
        let mut k = enabled();
        let data = b64(&png(10, 20));
        let (a, b) = data.split_at(8);
        assert_eq!(
            k.handle(format!("a=t,f=100,i=9,m=1;{a}").as_bytes(), &screen()),
            Outcome::default()
        );
        let out = k.handle(format!("m=0;{b}").as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=9;OK\x1b\\"));
        assert_eq!(k.images[&9].width, 10);
        // Then shown with a put, at a size of the program's choosing.
        let out = k.handle(b"a=p,i=9,c=4,r=2,C=1", &screen());
        let draw = out.draw.unwrap();
        assert_eq!((draw.cols, draw.rows, draw.move_cursor), (4, 2, false));
    }

    #[test]
    fn one_given_dimension_keeps_the_aspect_ratio() {
        let mut k = enabled();
        // 100x100 px, 10x20 px cells: 10 columns tall is 5 rows.
        let cmd = format!("a=T,f=100,i=1,c=10;{}", b64(&png(100, 100)));
        let draw = k.handle(cmd.as_bytes(), &screen()).draw.unwrap();
        assert_eq!((draw.cols, draw.rows), (10, 5));
    }

    #[test]
    fn a_wide_image_is_cut_at_the_right_edge() {
        let mut k = enabled();
        let mut grid = screen();
        grid.cursor = (70, 0);
        let cmd = format!("a=T,f=100,i=1,q=2;{}", b64(&png(200, 20)));
        let draw = k.handle(cmd.as_bytes(), &grid).draw.unwrap();
        assert_eq!((draw.cols, draw.rows), (10, 1));
        let host = String::from_utf8(k.host().take_pending()).unwrap();
        assert!(host.contains(",c=10,r=1,w=100\x1b\\"), "{host}");
    }

    #[test]
    fn replies_follow_q_and_need_an_id() {
        let mut k = enabled();
        let img = b64(&png(1, 1));
        assert_eq!(k.handle(format!("a=t,f=100,q=1,i=3;{img}").as_bytes(), &screen()).reply, None);
        assert_eq!(k.handle(format!("a=t,f=100;{img}").as_bytes(), &screen()).reply, None);
        assert_eq!(
            k.handle(b"a=p,i=404", &screen()).reply.as_deref(),
            Some("\x1b_Gi=404;ENOENT:no such image\x1b\\")
        );
        assert_eq!(k.handle(b"a=p,i=404,q=2", &screen()).reply, None);
        // An image number gets an id assigned and reported with it.
        let reply = k
            .handle(format!("a=t,f=100,I=13;{img}").as_bytes(), &screen())
            .reply
            .unwrap();
        assert!(reply.starts_with("\x1b_Gi=") && reply.ends_with(",I=13;OK\x1b\\"), "{reply}");
    }

    #[test]
    fn deleting_blanks_the_cells_and_frees_the_host_image() {
        let mut k = enabled();
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(10, 20)));
        let draw = k.handle(cmd.as_bytes(), &screen()).draw.unwrap();
        k.host().take_pending();
        k.handle(b"a=d,d=I,i=5", &screen());
        assert_eq!(k.resolve(5, draw.placement), None);
        assert!(k.images.is_empty());
        let host = String::from_utf8(k.host().take_pending()).unwrap();
        assert!(host.contains("a=d,d=i,i=1,p="), "{host}");
        assert!(host.contains("a=d,d=I,i=1,q=2"), "{host}");
    }

    #[test]
    fn positional_delete_uses_the_cells_on_screen() {
        let mut k = enabled();
        let img = b64(&png(10, 20));
        let a = k.handle(format!("a=T,f=100,i=1;{img}").as_bytes(), &screen()).draw.unwrap();
        let b = k.handle(format!("a=T,f=100,i=2;{img}").as_bytes(), &screen()).draw.unwrap();
        let mut grid = screen();
        grid.cells = vec![(0, 0, (1, a.placement)), (5, 3, (2, b.placement))];
        k.handle(b"a=d,d=p,x=6,y=4", &grid);
        assert!(k.resolve(1, a.placement).is_some());
        assert_eq!(k.resolve(2, b.placement), None);
        // Lower case keeps the data for another put.
        assert!(k.images.contains_key(&2));
        k.handle(b"a=d", &grid);
        assert_eq!(k.resolve(1, a.placement), None);
    }

    #[test]
    fn program_written_placeholders_resolve_through_virtual_placements() {
        let mut k = enabled();
        let img = b64(&png(10, 20));
        k.handle(format!("a=t,f=100,i=42;{img}").as_bytes(), &screen());
        assert_eq!(k.handle(b"a=p,U=1,i=42,c=2,r=1", &screen()).draw, None);
        let (host_image, _) = k.resolve(42, 0).expect("virtual placement");
        assert_eq!(host_image, k.images[&42].host_id);
        // `a=d` (visible placements) leaves virtual placements alone.
        k.handle(b"a=d", &screen());
        assert!(k.resolve(42, 0).is_some());
    }

    #[test]
    fn retransmitting_an_id_replaces_the_image() {
        let mut k = enabled();
        let img = b64(&png(10, 20));
        let first = k.handle(format!("a=T,f=100,i=1;{img}").as_bytes(), &screen()).draw.unwrap();
        k.handle(format!("a=t,f=100,i=1;{img}").as_bytes(), &screen());
        assert_eq!(k.resolve(1, first.placement), None);
    }

    #[test]
    fn dropping_a_terminal_deletes_its_images_on_the_host() {
        let host = {
            let mut k = enabled();
            k.handle(format!("a=t,f=100,i=1;{}", b64(&png(1, 1))).as_bytes(), &screen());
            k.host().take_pending();
            k.host().clone()
        };
        assert_eq!(
            String::from_utf8(host.take_pending()).unwrap(),
            "\x1b_Ga=d,d=I,i=1,q=2\x1b\\"
        );
    }

    #[test]
    fn host_command_chunks_large_payloads() {
        let payload = vec![b'A'; 9000];
        let out = String::from_utf8(host_command("a=t,i=1", &payload)).unwrap();
        let chunks: Vec<&str> = out.split("\x1b\\").filter(|c| !c.is_empty()).collect();
        assert_eq!(chunks.len(), 3);
        assert!(chunks[0].starts_with("\x1b_Ga=t,i=1,m=1;"));
        assert!(chunks[1].starts_with("\x1b_Gm=1,q=2;"));
        assert!(chunks[2].starts_with("\x1b_Gm=0,q=2;"));
    }

    #[test]
    fn tmux_passthrough_doubles_escapes() {
        let host = GraphicsHost::new();
        host.set_tmux_passthrough(true);
        assert_eq!(host.wrap(b"\x1b_Gx\x1b\\"), b"\x1bPtmux;\x1b\x1b_Gx\x1b\x1b\\\x1b\\");
    }

    #[test]
    fn replay_resends_retained_images() {
        let mut k = enabled();
        k.host().set_retain_for_replay(true);
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(10, 20)));
        k.handle(cmd.as_bytes(), &screen());
        let sent = k.host().take_pending();
        assert_eq!(k.host().replay(), sent);
    }

    #[test]
    fn host_detection() {
        let env = |pairs: &'static [(&'static str, &'static str)]| {
            move |k: &str| pairs.iter().find(|(n, _)| *n == k).map(|(_, v)| v.to_string())
        };
        assert!(host_supports_kitty_graphics(env(&[("TERM", "xterm-kitty")])));
        assert!(host_supports_kitty_graphics(env(&[("TERM_PROGRAM", "ghostty")])));
        assert!(!host_supports_kitty_graphics(env(&[("TERM", "xterm-256color")])));
        assert!(!host_supports_kitty_graphics(env(&[
            ("TERM", "xterm-kitty"),
            ("TMUX", "/tmp/tmux-0/default,1,0")
        ])));
        assert!(host_supports_kitty_graphics(env(&[
            ("TMUX", "/tmp/tmux-0/default,1,0"),
            ("FRESH_KITTY_GRAPHICS", "1")
        ])));
        assert!(!host_supports_kitty_graphics(env(&[
            ("TERM", "xterm-kitty"),
            ("FRESH_KITTY_GRAPHICS", "0")
        ])));
    }

    #[test]
    fn placeholder_text_encodes_rows_columns_and_ids() {
        let draw = Draw {
            image: 0x0100_0002,
            placement: 7,
            cols: 2,
            rows: 2,
            move_cursor: true,
        };
        let s = placeholder_text(&draw, 3);
        let d = |i| diacritic(i).unwrap();
        let cell = |r, c| [PLACEHOLDER, d(r), d(c), d(1)].iter().collect::<String>();
        assert_eq!(
            s,
            format!(
                "\x1b[38;2;0;0;2;58;2;0;0;7m{}{}\r\x1bD\x1b[4G{}{}",
                cell(0, 0),
                cell(0, 1),
                cell(1, 0),
                cell(1, 1)
            )
        );
    }
}
