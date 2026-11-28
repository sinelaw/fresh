//! Splitting kitty graphics commands and pixel-size queries out of the PTY
//! byte stream, in order with everything else.

/// Largest single APC string kept. A conforming client sends direct data in
/// chunks of at most 4096 bytes; anything far larger is junk.
const MAX_APC_BYTES: usize = 1 << 20;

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
    /// `CSI c` / `CSI 0 c`: primary device attributes.
    DeviceAttributes,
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
                    } else if b == b'c' && (self.held[2..].is_empty() || self.held[2..] == *b"0") {
                        self.held.clear();
                        out.push(Piece::DeviceAttributes);
                        self.state = ScanState::Ground;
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scanner_extracts_graphics_and_passes_the_rest_in_order() {
        let mut s = InterceptScanner::default();
        let data = b"ab\x1b_Ga=q,i=1;AAAA\x1b\\\x1b[c\x1b[16tz";
        assert_eq!(
            s.feed(data),
            vec![
                Piece::Pass(0..2),
                Piece::Graphics(b"a=q,i=1;AAAA".to_vec()),
                Piece::DeviceAttributes,
                Piece::WindowOp(16),
                Piece::Pass(27..28),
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
}
