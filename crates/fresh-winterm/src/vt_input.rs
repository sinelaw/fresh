//! Windows VT input reader with corrupt sequence detection.
//!
//! Sets `ENABLE_VIRTUAL_TERMINAL_INPUT` on the console input handle and reads
//! `INPUT_RECORD` events via `ReadConsoleInputW`. Mouse events arrive as VT
//! SGR sequences in KEY_EVENT records (mode 1003 all-motion + 1006 SGR).
//!
//! Under heavy mouse movement, the Windows console sporadically drops the
//! ESC (0x1b) KEY_EVENT record from VT mouse sequences. The reader detects
//! these corrupted batches — a single ReadConsoleInputW call returning bytes
//! matching `[<digits;digits;digits[Mm]` without a leading ESC — and discards
//! them instead of forwarding as literal text.

use std::ffi::c_void;
use std::io;
use std::mem::MaybeUninit;
use std::ptr;
use std::time::Duration;

use crate::corrupt_input::CorruptInputFilter;

use windows_sys::Win32::Foundation::{INVALID_HANDLE_VALUE, WAIT_OBJECT_0, WAIT_TIMEOUT};
use windows_sys::Win32::System::Console::{
    GetConsoleMode, GetStdHandle, ReadConsoleInputW, SetConsoleMode, ENABLE_VIRTUAL_TERMINAL_INPUT,
    ENABLE_WINDOW_INPUT, FOCUS_EVENT, INPUT_RECORD, KEY_EVENT, STD_INPUT_HANDLE,
    WINDOW_BUFFER_SIZE_EVENT,
};
use windows_sys::Win32::System::Threading::WaitForSingleObject;

/// Enable VT input mode on the console input handle.
///
/// Sets `ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT`.
/// `ENABLE_MOUSE_INPUT` is NOT set — mouse events arrive as VT sequences
/// in KEY_EVENT records once VT mouse tracking is enabled via stdout.
///
/// Returns the previous console mode so it can be restored later.
pub fn enable_vt_input() -> io::Result<u32> {
    unsafe {
        let handle = GetStdHandle(STD_INPUT_HANDLE);
        if handle.is_null() || ptr::eq(handle, INVALID_HANDLE_VALUE) {
            return Err(io::Error::new(
                io::ErrorKind::Other,
                "Failed to get stdin handle",
            ));
        }

        let mut old_mode: u32 = 0;
        if GetConsoleMode(handle, &mut old_mode) == 0 {
            return Err(io::Error::last_os_error());
        }

        // Don't set ENABLE_EXTENDED_FLAGS — it disables Quick Edit mode,
        // which then stays disabled after exit if cleanup doesn't restore
        // it properly. Quick Edit doesn't interfere with VT mouse tracking.
        let new_mode = ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT;
        if SetConsoleMode(handle, new_mode) == 0 {
            return Err(io::Error::last_os_error());
        }

        tracing::debug!(
            "Enabled VT input mode (old=0x{:x}, new=0x{:x})",
            old_mode,
            new_mode,
        );

        Ok(old_mode)
    }
}

/// Enable mouse tracking and bracketed paste via VT escape sequences.
///
/// When `mode` is `AllMotion`, enables mode 1003 (all-motion) + 1006 (SGR) +
/// 2004 (bracketed paste). When `mode` is `CellMotion`, enables mode 1002
/// (cell-motion) + 1006 (SGR) + 2004 (bracketed paste) — lower event volume,
/// no hover/mousemove tracking.
pub fn enable_mouse_tracking(mode: MouseMode) -> io::Result<()> {
    use std::io::Write;
    let mut stdout = io::stdout();
    match mode {
        MouseMode::CellMotion => stdout.write_all(b"\x1b[?1002;1006h\x1b[?2004h")?,
        MouseMode::AllMotion => stdout.write_all(b"\x1b[?1003;1006h\x1b[?2004h")?,
    }
    stdout.flush()?;
    Ok(())
}

/// Ask the terminal to report keys in win32-input-mode (`CSI ? 9001 h`).
///
/// In VT input mode the console delivers ConPTY's VT encoding of each key,
/// which has no spelling for many modifier combinations: Ctrl+Tab arrives as a
/// plain Tab, and Windows Terminal sends Ctrl+Shift+E as Ctrl+E. With this mode
/// on, the terminal reports every key as `CSI Vk ; Sc ; Uc ; Kd ; Cs ; Rc _` —
/// the console's own KEY_EVENT record — which the input parser decodes with
/// the modifiers intact. Mouse reports and bracketed paste are unaffected.
/// A terminal that does not know the mode ignores the request.
pub fn enable_win32_input_mode() -> io::Result<()> {
    use std::io::Write;
    let mut stdout = io::stdout();
    stdout.write_all(b"\x1b[?9001h")?;
    stdout.flush()?;
    Ok(())
}

/// Turn win32-input-mode off again, so the shell fresh returns to gets its
/// keys in the encoding it expects.
pub fn disable_win32_input_mode() -> io::Result<()> {
    use std::io::Write;
    let mut stdout = io::stdout();
    stdout.write_all(b"\x1b[?9001l")?;
    stdout.flush()?;
    Ok(())
}

/// Mouse tracking mode.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MouseMode {
    /// Mode 1002: Cell Motion — reports button press, release, and drag.
    CellMotion,
    /// Mode 1003: All Motion — reports every mouse movement.
    AllMotion,
}

/// Switch mouse tracking mode at runtime.
pub fn set_mouse_mode(mode: MouseMode) -> io::Result<()> {
    use std::io::Write;
    let mut stdout = io::stdout();
    stdout.write_all(b"\x1b[?1002;1003l")?;
    match mode {
        MouseMode::CellMotion => stdout.write_all(b"\x1b[?1002;1006h")?,
        MouseMode::AllMotion => stdout.write_all(b"\x1b[?1003;1006h")?,
    }
    stdout.flush()?;
    tracing::debug!("Switched mouse tracking to {:?}", mode);
    Ok(())
}

/// Disable mouse tracking and bracketed paste.
pub fn disable_mouse_tracking() -> io::Result<()> {
    use std::io::Write;
    let mut stdout = io::stdout();
    stdout.write_all(b"\x1b[?1002;1003;1006l\x1b[?2004l")?;
    stdout.flush()?;
    Ok(())
}

/// Save the current console input mode.
///
/// Call this BEFORE any terminal setup (crossterm raw mode, enable_vt_input,
/// etc.) to capture the original state. Restore with `restore_console_mode`.
pub fn save_console_mode() -> u32 {
    unsafe {
        let handle = GetStdHandle(STD_INPUT_HANDLE);
        let mut mode: u32 = 0;
        GetConsoleMode(handle, &mut mode);
        mode
    }
}

/// Restore the console input mode to a previously saved value.
///
/// Call this AFTER all other terminal cleanup (crossterm disable_raw_mode,
/// DisableMouseCapture, etc.) to ensure Quick Edit mode and other flags
/// are properly restored.
pub fn restore_console_mode(mode: u32) -> io::Result<()> {
    unsafe {
        let handle = GetStdHandle(STD_INPUT_HANDLE);
        if SetConsoleMode(handle, mode) == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }
}

/// Result from reading console input events.
pub enum VtInputEvent {
    /// Raw VT bytes from key events (may contain escape sequences, bracketed paste, etc.)
    VtBytes(Vec<u8>),
    /// Window resize event
    Resize,
    /// Focus gained
    FocusGained,
    /// Focus lost
    FocusLost,
    /// Synthetic wake from a background thread to unblock [`VtInputReader::poll`].
    Wake,
}

/// Coalesced handle for waking a blocked [`VtInputReader::poll`] from any thread.
///
/// Multiple calls to [`Self::wake`] before the reader acknowledges the wake via
/// [`Self::ack`] enqueue at most one [`VtInputEvent::Wake`] so bursts from
/// background threads cannot grow the unbounded channel.
#[derive(Clone)]
pub struct VtInputWaker {
    tx: std::sync::mpsc::Sender<VtInputEvent>,
    pending: std::sync::Arc<std::sync::atomic::AtomicBool>,
}

impl VtInputWaker {
    /// Signal the reader thread's channel if a wake is not already pending.
    pub fn wake(&self) {
        if !self.pending.swap(true, std::sync::atomic::Ordering::AcqRel)
            && self.tx.send(VtInputEvent::Wake).is_err()
        {
            self.pending
                .store(false, std::sync::atomic::Ordering::Release);
        }
    }

    /// Clear the pending flag after consuming a [`VtInputEvent::Wake`].
    pub fn ack(&self) {
        self.pending
            .swap(false, std::sync::atomic::Ordering::AcqRel);
    }
}

/// Threaded VT input reader with corrupt mouse sequence detection.
///
/// Under heavy mouse movement with mode 1003, the Windows console
/// sporadically drops the ESC KEY_EVENT record from VT mouse sequences.
/// The reader detects these corrupted batches and discards them.
pub struct VtInputReader {
    rx: std::sync::mpsc::Receiver<VtInputEvent>,
    waker: VtInputWaker,
    /// Windows Event handle, signaled by the reader thread when data is queued.
    pub event_handle: *mut c_void,
    _thread: std::thread::JoinHandle<()>,
}

unsafe impl Send for VtInputReader {}
unsafe impl Sync for VtInputReader {}

impl VtInputReader {
    /// Spawn the background reader thread.
    pub fn spawn() -> Self {
        use windows_sys::Win32::System::Threading::CreateEventW;

        let (tx, rx) = std::sync::mpsc::channel();
        let waker = VtInputWaker {
            tx: tx.clone(),
            pending: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)),
        };

        let event_handle = unsafe { CreateEventW(ptr::null(), 0, 0, ptr::null()) };
        assert!(!event_handle.is_null(), "CreateEventW failed");

        let thread_event = event_handle as usize;
        let thread = std::thread::Builder::new()
            .name("win-vt-input".into())
            .spawn(move || {
                Self::reader_loop(tx, thread_event as *mut c_void);
            })
            .expect("failed to spawn VT input reader thread");

        Self {
            rx,
            waker,
            event_handle,
            _thread: thread,
        }
    }

    /// Return a cloneable handle that wakes [`Self::poll`] from any thread.
    pub fn waker(&self) -> VtInputWaker {
        self.waker.clone()
    }

    /// Try to receive an event with a timeout.
    pub fn poll(&self, timeout: Duration) -> Option<VtInputEvent> {
        self.rx.recv_timeout(timeout).ok()
    }

    /// Try to receive an event without blocking.
    pub fn try_recv(&self) -> Option<VtInputEvent> {
        self.rx.try_recv().ok()
    }

    /// Background reader loop — runs on dedicated thread.
    fn reader_loop(tx: std::sync::mpsc::Sender<VtInputEvent>, event_handle: *mut c_void) {
        let handle = unsafe { GetStdHandle(STD_INPUT_HANDLE) };
        let mut records: [MaybeUninit<INPUT_RECORD>; 16384] =
            [const { MaybeUninit::uninit() }; 16384];
        let mut surrogate_high: Option<u16> = None;
        let mut corrupt_input = CorruptInputFilter::default();
        let mut last_heartbeat = std::time::Instant::now();

        loop {
            // Periodic console mode heartbeat
            if last_heartbeat.elapsed() >= Duration::from_secs(30) {
                last_heartbeat = std::time::Instant::now();
                let desired_mode = ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT;
                unsafe {
                    let mut current_mode: u32 = 0;
                    if GetConsoleMode(handle, &mut current_mode) != 0
                        && current_mode != desired_mode
                    {
                        tracing::warn!(
                            "Console mode drifted (current=0x{:x}, expected=0x{:x}), re-asserting",
                            current_mode,
                            desired_mode,
                        );
                        SetConsoleMode(handle, desired_mode);
                    }
                }
            }

            let wait = unsafe { WaitForSingleObject(handle as _, 5000) };
            if wait == WAIT_TIMEOUT {
                continue;
            }
            if wait != WAIT_OBJECT_0 {
                break;
            }

            let mut count: u32 = 0;
            let ok = unsafe {
                ReadConsoleInputW(
                    handle,
                    records[0].as_mut_ptr(),
                    records.len() as u32,
                    &mut count,
                )
            };

            if ok == 0 || count == 0 {
                continue;
            }
            // Opt in with `RUST_LOG=fresh_winterm=trace`: what the console
            // handed over, record by record, before any of it is interpreted.
            // Terminals differ in how they deliver keys, mouse reports and
            // win32-input-mode reports, and this is what tells them apart.
            if tracing::enabled!(tracing::Level::TRACE) {
                trace_key_records(&records[..count as usize]);
            }

            let mut vt_bytes = Vec::new();
            let mut events: Vec<VtInputEvent> = Vec::new();

            for i in 0..count as usize {
                let rec = unsafe { records[i].assume_init_ref() };
                match rec.EventType as u32 {
                    KEY_EVENT => {
                        let key_event = unsafe { rec.Event.KeyEvent };
                        let ch = unsafe { key_event.uChar.UnicodeChar };
                        if key_event.bKeyDown != 0 && ch != 0 {
                            let repeat = (key_event.wRepeatCount as usize).max(1);
                            if (0xD800..=0xDBFF).contains(&ch) {
                                surrogate_high = Some(ch);
                            } else if (0xDC00..=0xDFFF).contains(&ch) {
                                if let Some(high) = surrogate_high.take() {
                                    if let Some(c) =
                                        char::decode_utf16([high, ch]).next().and_then(|r| r.ok())
                                    {
                                        let mut buf = [0u8; 4];
                                        let s = c.encode_utf8(&mut buf);
                                        for _ in 0..repeat {
                                            vt_bytes.extend_from_slice(s.as_bytes());
                                        }
                                    }
                                }
                            } else {
                                surrogate_high = None;
                                if let Some(c) = char::from_u32(ch as u32) {
                                    let mut buf = [0u8; 4];
                                    let s = c.encode_utf8(&mut buf);
                                    for _ in 0..repeat {
                                        vt_bytes.extend_from_slice(s.as_bytes());
                                    }
                                }
                            }
                        }
                    }
                    WINDOW_BUFFER_SIZE_EVENT => {
                        push_bytes(
                            &mut events,
                            &mut corrupt_input,
                            std::mem::take(&mut vt_bytes),
                        );
                        events.push(VtInputEvent::Resize);
                    }
                    FOCUS_EVENT => {
                        push_bytes(
                            &mut events,
                            &mut corrupt_input,
                            std::mem::take(&mut vt_bytes),
                        );
                        let focus_event = unsafe { rec.Event.FocusEvent };
                        if focus_event.bSetFocus != 0 {
                            events.push(VtInputEvent::FocusGained);
                        } else {
                            events.push(VtInputEvent::FocusLost);
                        }
                    }
                    _ => {}
                }
            }

            push_bytes(&mut events, &mut corrupt_input, vt_bytes);

            // In the order the console gave them: bytes typed before a resize
            // or focus change come before it.
            for event in events {
                if tx.send(event).is_err() {
                    return;
                }
            }

            unsafe { windows_sys::Win32::System::Threading::SetEvent(event_handle) };
        }
    }
}

/// Queue the bytes the key records of one stretch of a console read typed,
/// with corrupt mouse sequences stripped. Opt in with
/// `RUST_LOG=fresh_winterm=trace` to log them as the console gave them.
fn push_bytes(events: &mut Vec<VtInputEvent>, filter: &mut CorruptInputFilter, bytes: Vec<u8>) {
    if bytes.is_empty() {
        return;
    }
    tracing::trace!("console input bytes: {:?}", String::from_utf8_lossy(&bytes));
    let bytes = filter.strip(bytes);
    if !bytes.is_empty() {
        events.push(VtInputEvent::VtBytes(bytes));
    }
}

/// Log one console read's key records: down/up, virtual key, scan code,
/// character and control-key state, in the order the console gave them.
fn trace_key_records(records: &[MaybeUninit<INPUT_RECORD>]) {
    use std::fmt::Write;
    let mut line = String::new();
    for rec in records {
        let rec = unsafe { rec.assume_init_ref() };
        if rec.EventType as u32 != KEY_EVENT {
            let _ = write!(line, " [event {}]", rec.EventType);
            continue;
        }
        let key = unsafe { rec.Event.KeyEvent };
        let ch = unsafe { key.uChar.UnicodeChar };
        let _ = write!(
            line,
            " [{} vk={:#04x} sc={:#04x} ch={:#06x} st={:#x} n={}]",
            if key.bKeyDown != 0 { "down" } else { "up" },
            key.wVirtualKeyCode,
            key.wVirtualScanCode,
            ch,
            key.dwControlKeyState,
            key.wRepeatCount,
        );
    }
    tracing::trace!("console read: {} records:{}", records.len(), line);
}

impl Drop for VtInputReader {
    fn drop(&mut self) {
        unsafe { windows_sys::Win32::Foundation::CloseHandle(self.event_handle) };
    }
}

#[cfg(test)]
mod waker_tests {
    use super::*;

    #[test]
    fn vt_input_waker_coalesces_bursts_until_acked() {
        let (tx, rx) = std::sync::mpsc::channel();
        let waker = VtInputWaker {
            tx,
            pending: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)),
        };

        // Burst of 10 wakes enqueues only a single Wake event.
        for _ in 0..10 {
            waker.wake();
        }
        assert!(matches!(rx.try_recv(), Ok(VtInputEvent::Wake)));
        assert!(rx.try_recv().is_err());

        // After ack(), a subsequent wake enqueues again.
        waker.ack();
        waker.wake();
        assert!(matches!(rx.try_recv(), Ok(VtInputEvent::Wake)));
        assert!(rx.try_recv().is_err());
    }
}
