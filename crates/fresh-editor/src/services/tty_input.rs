//! Unix TTY input reader.
//!
//! Reads raw bytes from stdin and turns them into crossterm events via fresh's
//! own [`InputParser`] state machine, instead of relying on crossterm's
//! built-in event parser.
//!
//! # Why
//!
//! crossterm's parser desyncs on mouse-tracking reports that are split across
//! `read()` boundaries or are out-of-spec, dumping the sequence remainder as
//! literal key events — which fresh then forwards verbatim to a focused
//! embedded terminal's child pty (sinelaw/fresh#2745). Routing host input
//! through `InputParser` — the same parser the session server and the Windows
//! VT-input path already use — makes that leak structurally impossible:
//! control-sequence bytes are never emitted as text.
//!
//! # What this owns vs. crossterm
//!
//! crossterm still drives *output* (raw mode, the ratatui backend, mouse-
//! capture / bracketed-paste / keyboard-enhancement DECSET writes). Only the
//! *input* side moves here. Focus (`ESC[I`/`O`) and bracketed paste
//! (`ESC[200~`…`201~`) arrive in the byte stream and are decoded by
//! `InputParser`; terminal resizes do not, so we install our own `SIGWINCH`
//! handler and synthesize [`InputEvent::Resize`].

use std::collections::VecDeque;
use std::os::unix::io::{AsRawFd, RawFd};
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

use crossterm::event::MouseEventKind;
use fresh_input_parser::{Event as InputEvent, InputParser, MouseReportScanner, MouseScan};

/// How long a buffered lone `ESC` waits for a continuation before it is
/// resolved as the Escape key. This bounds two waits: the in-`drain_stdin`
/// window that lets a sequence split across a read boundary complete as one
/// event, and the idle wait in [`TtyReader::poll`] before a genuinely lone
/// `ESC` is emitted as the Escape key. It must stay well below human
/// key-repeat latency so Escape still registers promptly.
///
/// Crucially the grace is only ever a *wait*, never — as it once was — a
/// deadline that flushes the `ESC` mid-stream: a continuation arriving after
/// the window elapses (a mouse report split across a slow pty/socket boundary)
/// must still be parsed as the control sequence it is, not torn into an Escape
/// key plus literal keystrokes that fresh forwards into a focused embedded
/// terminal (sinelaw/fresh#2793, a residue of #2745).
const ESC_GRACE: Duration = Duration::from_millis(15);

/// How long after a press teardown will still wait for its release — the
/// release of a click the editor quit on. Only ever paid when a button is
/// actually still down (see [`mouse_button_down`]), and returned from the
/// moment the release lands, so in practice this is the slack between the user
/// clicking Quit and letting go — not a delay added to every exit.
///
/// It needs to outlast a whole click, including a deliberate one: people hold
/// a button for roughly 50-150ms and a slow click runs past 300ms.
///
/// It is measured from the press, not from the start of teardown. A press
/// whose release never reaches us — dragged off the pane and let go over
/// tmux's status line, or outside the window — leaves the button "down" for
/// good, and a grace counted from teardown charged every later exit for it,
/// keyboard quits included. Counted from the press, a release that is owed has
/// either arrived by the time the grace is up, where the sweep still takes it,
/// or is not coming at all.
const MOUSE_RELEASE_GRACE: Duration = Duration::from_millis(400);

/// Set to true by the `SIGWINCH` handler; consumed by [`TtyReader::take_resize`].
static SIGWINCH_PENDING: AtomicBool = AtomicBool::new(false);

/// True while a [`TtyReader`] owns stdin. Lets `coalesce_mouse_moves` know it
/// must not also poke crossterm's global reader (which would race us on fd 0).
static RAW_INPUT_ACTIVE: AtomicBool = AtomicBool::new(false);

/// Tracks whether a mouse button is held, from the raw bytes both input paths
/// already handle. Teardown reads it to decide whether a release is still owed
/// (sinelaw/fresh#3474).
///
/// The grammar lives in `fresh-input-parser` rather than here: recognising a
/// mouse report is parser work, and keeping a second copy next to the I/O is
/// how the two come to disagree.
static MOUSE_SCAN: std::sync::Mutex<MouseTracker> = std::sync::Mutex::new(MouseTracker {
    scan: MouseReportScanner::new(),
    pressed_at: None,
});

/// The scanner, plus when the button it reports down went down — which is what
/// [`MOUSE_RELEASE_GRACE`] counts from.
struct MouseTracker {
    scan: MouseReportScanner,
    pressed_at: Option<Instant>,
}

impl MouseTracker {
    /// Until when teardown should wait for a release, as of `now`.
    ///
    /// A release is owed only while a button is still down, and only within
    /// the grace of its press. Otherwise there is nothing to wait for, and the
    /// deadline is `now` — which still sweeps whatever is already queued.
    fn release_deadline(&self, now: Instant) -> Instant {
        match self.pressed_at {
            Some(pressed_at) if self.scan.button_down() => {
                (pressed_at + MOUSE_RELEASE_GRACE).max(now)
            }
            _ => now,
        }
    }
}

/// Track button state from raw host input.
///
/// Both input paths feed this: direct mode as it reads stdin, and the daemon
/// client as it relays stdin to the server. The client never parses the bytes
/// itself — the server does — so it has no event stream to learn this from.
pub fn note_mouse_bytes(bytes: &[u8]) {
    if let Ok(mut tracker) = MOUSE_SCAN.lock() {
        for &b in bytes {
            if let MouseScan::Complete {
                kind: Some(MouseEventKind::Down(_)),
            } = tracker.scan.step(b)
            {
                tracker.pressed_at = Some(Instant::now());
            }
        }
    }
}

/// Whether a mouse button is currently held — a press was reported and no
/// release has followed it.
pub fn mouse_button_down() -> bool {
    MOUSE_SCAN
        .lock()
        .is_ok_and(|tracker| tracker.scan.button_down())
}

/// Whether host input is being read by a [`TtyReader`] (rather than crossterm).
pub fn raw_input_active() -> bool {
    RAW_INPUT_ACTIVE.load(Ordering::Relaxed)
}

extern "C" fn handle_sigwinch(_: libc::c_int) {
    SIGWINCH_PENDING.store(true, Ordering::Relaxed);
}

/// Install a `SIGWINCH` handler that flags a pending resize. Deliberately does
/// NOT set `SA_RESTART`, so a `SIGWINCH` interrupts an in-progress `poll()`
/// (returning `EINTR`) and the resize is surfaced promptly rather than after
/// the next unrelated input or timeout.
fn install_sigwinch_handler() {
    // SAFETY: the handler only stores into an `AtomicBool`, which is
    // async-signal-safe. `sigaction` with a zeroed `sa_mask` and no flags is a
    // standard handler installation.
    unsafe {
        let mut sa: libc::sigaction = std::mem::zeroed();
        sa.sa_sigaction = handle_sigwinch as *const () as usize;
        sa.sa_flags = 0;
        libc::sigemptyset(&mut sa.sa_mask);
        libc::sigaction(libc::SIGWINCH, &sa, std::ptr::null_mut());
    }
}

/// Poll a single fd for readability. Returns `true` if readable, `false` on
/// timeout or `EINTR` (e.g. a `SIGWINCH`, whose pending resize the caller then
/// picks up via [`TtyReader::take_resize`]).
///
/// Waits through [`crate::services::fd_wait`], not poll(2) directly: on macOS
/// a stdin reopened from `/dev/tty` makes poll(2) return `POLLNVAL` at once,
/// which this used to read as a timeout and spin on (#3683).
fn poll_readable(fd: RawFd, timeout: Duration) -> bool {
    crate::services::fd_wait::wait_readable(&[fd], timeout).is_ok_and(|r| r.readable(0))
}

/// Read exactly one byte from `fd`, or `None` if the read did not yield one.
fn read_one_byte(fd: RawFd) -> Option<u8> {
    let mut b = 0u8;
    // SAFETY: a one-byte read into a local we own, from a borrowed stdin fd.
    let n = unsafe { libc::read(fd, std::ptr::addr_of_mut!(b).cast::<libc::c_void>(), 1) };
    (n == 1).then_some(b)
}

/// Consume mouse reports left in the terminal's input queue at teardown.
///
/// Two different things end up there, and either reaches the shell as text if
/// it is left behind:
///
/// * The **release** of the click the editor quit on. Quitting from the menu
///   bar acts on the press, so the terminal is torn down while the release is
///   still unsent; over a link with any latency the disable is in flight when
///   the user lets go, so the release is sent anyway and arrives once raw mode
///   is already off. bash binds `ESC <` to `beginning-of-history`, which
///   swallows the report's `ESC[<` prefix and leaves the rest on the command
///   line as e.g. `0;37;17m` (sinelaw/fresh#3474). This one has to be *waited*
///   for: at teardown it has not been sent yet.
/// * **Motion reports** the pointer produced during the shutdown window. Those
///   are already queued, so they need no wait at all, only taking.
///
/// So the two differ only in their deadline, and one loop serves both.
///
/// Call this at teardown *before* mouse reporting and raw mode are turned off:
/// the bytes are only identifiable as reports while both are still on.
pub fn drain_pending_mouse_report() {
    let fd = std::io::stdin().as_raw_fd();
    let Ok(mut tracker) = MOUSE_SCAN.lock() else {
        return;
    };
    let deadline = tracker.release_deadline(Instant::now());
    consume_mouse_reports(fd, deadline, &mut tracker.scan);
}

/// Take whole mouse reports off `fd` until the release lands, the queue runs
/// dry, or `deadline` passes.
///
/// Deliberately narrow rather than a blanket flush of pending input (the shape
/// of both the reporter's shell-wrapper workaround and of `tcflush`): the
/// scanner is offered one byte at a time and the loop stops at the first byte
/// that cannot belong to a report, instead of eating ahead into something the
/// user typed for their shell. A `deadline` of now makes it a non-blocking
/// sweep of what is already queued, since the poll below still runs once.
fn consume_mouse_reports(fd: RawFd, mut deadline: Instant, scan: &mut MouseReportScanner) {
    // Backstop only — `deadline` is what really bounds this. It has to be far
    // more than one report's worth: motion tracking is still on, so a pointer
    // that drifts while the button is held puts a run of drag reports in front
    // of the release.
    const MAX_BYTES: usize = 4096;

    for _ in 0..MAX_BYTES {
        // A zero remainder leaves this a non-blocking probe rather than a skip,
        // which is what lets one deadline express both "wait for the release"
        // and "take what is already here".
        let remaining = deadline.saturating_duration_since(Instant::now());
        if !poll_readable(fd, remaining) {
            return;
        }
        let Some(b) = read_one_byte(fd) else {
            return;
        };
        match scan.step(b) {
            // The byte is gone, but stopping here is what keeps the sweep off
            // the user's own input.
            MouseScan::NotAReport => return,
            MouseScan::Partial => {}
            MouseScan::Complete { kind } => {
                // The release is the report the wait exists for. Stop waiting,
                // but keep sweeping whatever is already queued behind it. A
                // press, drag or motion report is not it: returning on one
                // would leave the release behind, which is the leak itself.
                if matches!(kind, Some(MouseEventKind::Up(_))) {
                    deadline = Instant::now();
                }
            }
        }
    }
}

/// Streaming reader that converts raw stdin bytes into crossterm events.
pub struct TtyReader {
    parser: InputParser,
    queue: VecDeque<InputEvent>,
    stdin_fd: RawFd,
    /// Also ends a wait: see [`Self::wake_on`].
    wake_fd: Option<RawFd>,
    /// Since when a lone `ESC` has been buffered with nothing after it.
    escape_since: Option<Instant>,
    /// How long that `ESC` waits before even a poll that doesn't wait
    /// resolves it: [`ESC_GRACE`]. A test sets it to check a pending `ESC`
    /// without racing the clock.
    overdue_after: Duration,
}

impl TtyReader {
    /// Install the `SIGWINCH` handler and take ownership of stdin input.
    ///
    /// Not `Default`: constructing one has process-wide side effects.
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        install_sigwinch_handler();
        RAW_INPUT_ACTIVE.store(true, Ordering::Relaxed);
        Self {
            parser: InputParser::new(),
            queue: VecDeque::new(),
            stdin_fd: std::io::stdin().as_raw_fd(),
            wake_fd: None,
            escape_since: None,
            overdue_after: ESC_GRACE,
        }
    }

    /// The descriptor [`Self::poll_or_wake`] also waits on: an
    /// [`AsyncBridge::wake_fd`](crate::services::async_bridge::AsyncBridge::wake_fd),
    /// which a terminal's output makes readable.
    pub fn wake_on(&mut self, fd: Option<RawFd>) {
        self.wake_fd = fd;
    }

    /// The wake descriptor, for a caller that waits on more descriptors
    /// itself (GPM's) and must include it.
    pub fn wake_fd(&self) -> Option<RawFd> {
        self.wake_fd
    }

    /// Return a pending resize event if a `SIGWINCH` fired since last checked.
    pub fn take_resize(&self) -> Option<InputEvent> {
        if SIGWINCH_PENDING.swap(false, Ordering::Relaxed) {
            crossterm::terminal::size()
                .ok()
                .map(|(cols, rows)| InputEvent::Resize(cols, rows))
        } else {
            None
        }
    }

    /// Pop the next already-decoded event, if any.
    pub fn next_buffered(&mut self) -> Option<InputEvent> {
        self.queue.pop_front()
    }

    /// Read whatever bytes are pending on stdin and feed them through the
    /// parser. The caller must have observed the fd readable; because stdin is
    /// in raw mode with at least one byte available, the `read` returns
    /// promptly without blocking.
    ///
    /// A lone trailing `ESC` is ambiguous — the Escape key, or the head of a
    /// sequence split across reads. If a continuation arrives within
    /// [`ESC_GRACE`] it is pulled in so the sequence completes as one event;
    /// otherwise the `ESC` is left *buffered* (not emitted) and only resolved
    /// as the Escape key by [`flush_pending_escape`](Self::flush_pending_escape)
    /// once stdin actually goes idle. Flushing it here — as a previous version
    /// did on grace expiry — tore a slowly-split control sequence into an
    /// Escape key followed by its remainder as literal keystrokes, which fresh
    /// then forwarded verbatim into a focused embedded terminal
    /// (sinelaw/fresh#2793).
    pub fn drain_stdin(&mut self) {
        while self.read_once() {
            if !self.parser.escape_pending() || !poll_readable(self.stdin_fd, ESC_GRACE) {
                break;
            }
        }
        self.escape_since = if self.parser.escape_pending() {
            self.escape_since.or_else(|| Some(Instant::now()))
        } else {
            None
        };
    }

    /// A buffered lone `ESC` has waited a further [`ESC_GRACE`] for the rest
    /// of a sequence: even a poll that doesn't wait may now resolve it.
    pub fn escape_overdue(&self) -> bool {
        self.escape_since
            .is_some_and(|since| since.elapsed() >= self.overdue_after)
    }

    /// Resolve a buffered lone `ESC` as the Escape key press, queueing the
    /// event. A no-op when no `ESC` is pending.
    ///
    /// The caller invokes this only when stdin has gone idle — a blocking
    /// [`poll`](Self::poll) that timed out with no further bytes. At that point
    /// a pending `ESC` has no continuation in flight, so it is unambiguously the
    /// Escape key. Keeping the decision here (rather than at the end of every
    /// [`drain_stdin`](Self::drain_stdin)) is what makes the leak in
    /// sinelaw/fresh#2793 structurally impossible: while bytes are still
    /// arriving the `ESC` stays buffered and combines with its continuation.
    pub fn flush_pending_escape(&mut self) {
        self.escape_since = None;
        for ev in self.parser.flush() {
            self.push_coalesced(ev);
        }
    }

    /// One `read()` + parse pass. Returns whether any bytes were read.
    fn read_once(&mut self) -> bool {
        let mut buf = [0u8; 4096];
        // SAFETY: reading into a stack buffer we own, length-bounded.
        let n = unsafe {
            libc::read(
                self.stdin_fd,
                buf.as_mut_ptr() as *mut libc::c_void,
                buf.len(),
            )
        };
        if n <= 0 {
            return false;
        }
        note_mouse_bytes(&buf[..n as usize]);
        let events = self.parser.parse(&buf[..n as usize]);
        for ev in events {
            self.push_coalesced(ev);
        }
        true
    }

    /// Queue an event, collapsing a run of mouse *motion* events down to the
    /// latest one (a motion flood produces one event per read batch), matching
    /// the coalescing the crossterm path did in `coalesce_mouse_moves`.
    ///
    /// **A held button is motion too.** This used to collapse only `Moved`,
    /// which is the report a terminal sends with no button down — so a *drag*
    /// (`Drag(button)`, the report it sends with one held) was exempt, and
    /// every cell the pointer crossed while dragging arrived as its own event.
    /// Each of those costs a full relayout and a full repaint, and a repaint
    /// costs more than the 16ms frame budget, so the loop rendered once per
    /// intermediate cell instead of once per frame: a 60-column pull on a
    /// split divider, the file explorer's edge or the dock's spent ~30 frames
    /// catching up and the divider crawled a second behind the pointer.
    /// Collapsing them here is what makes the backlog impossible — a burst
    /// that lands while the editor is busy painting comes back out as the one
    /// report that is still true.
    ///
    /// Only a run of the *same* kind collapses: `Drag(Left)` never swallows a
    /// `Drag(Right)`, and a modifier change (Shift starting a block selection
    /// mid-drag) ends the run, because those are different intents rather
    /// than the same one restated at a new cell. Nothing else is touched —
    /// presses, releases and wheel notches each mean something at the moment
    /// they happened, so they always queue.
    fn push_coalesced(&mut self, ev: InputEvent) {
        if let Some(ev) = fresh_input_parser::coalesce_motion_into(self.queue.back_mut(), ev) {
            self.queue.push_back(ev);
        }
    }

    /// Queue an event that did not come from stdin, through the same motion
    /// coalescing [`push_coalesced`](Self::push_coalesced) applies to parsed
    /// input.
    ///
    /// The Linux console mouse arrives over GPM's own fd rather than stdin, so
    /// its reports never reach `parse` — `poll_with_gpm` used to convert one
    /// and return it directly, which put console motion outside the one rule
    /// every other pointer report obeys. Handing it here instead is what makes
    /// a divider drag on a VT collapse the way it does under a terminal.
    pub fn queue_external(&mut self, ev: InputEvent) {
        self.push_coalesced(ev);
    }

    /// Blocking (up to `timeout`) read of the next event, or `None` on timeout.
    pub fn poll(&mut self, timeout: Duration) -> anyhow::Result<Option<InputEvent>> {
        self.poll_inner(timeout, false)
    }

    /// [`Self::poll`], but a wake (see [`Self::wake_on`]) also ends the wait:
    /// it returns no event, having emptied the wake descriptor, and the
    /// caller's loop reads its channels next. For a loop with no frame owed:
    /// a terminal's output is then drawn at once rather than at the next key
    /// or the timeout. A loop that already owes a frame waits out its frame
    /// budget with [`Self::poll`] instead: waking on every chunk of a
    /// streaming program's output would only spin it.
    pub fn poll_or_wake(&mut self, timeout: Duration) -> anyhow::Result<Option<InputEvent>> {
        self.poll_inner(timeout, true)
    }

    fn poll_inner(&mut self, timeout: Duration, wake: bool) -> anyhow::Result<Option<InputEvent>> {
        if let Some(ev) = self.next_buffered() {
            return Ok(Some(ev));
        }
        if let Some(ev) = self.take_resize() {
            return Ok(Some(ev));
        }
        // While a lone `ESC` is buffered, cap the wait to `ESC_GRACE`: if a
        // continuation arrives it completes the sequence, and if the stream
        // stays idle we resolve the `ESC` as the Escape key promptly instead of
        // blocking for the caller's full timeout. When nothing is pending the
        // caller's timeout is honoured as before.
        let wait = if self.parser.escape_pending() {
            timeout.min(ESC_GRACE)
        } else {
            timeout
        };
        let (stdin, woken) = match self.wake_fd.filter(|_| wake) {
            Some(wake) => {
                let ready = crate::services::fd_wait::wait_readable(&[self.stdin_fd, wake], wait)
                    .unwrap_or_default();
                (ready.readable(0), ready.readable(1))
            }
            None => (poll_readable(self.stdin_fd, wait), false),
        };
        if let (true, Some(fd)) = (woken, self.wake_fd) {
            crate::services::async_bridge::drain_wake_fd(fd);
        }
        if stdin {
            self.drain_stdin();
        } else if !woken && (!wait.is_zero() || self.escape_overdue()) {
            // stdin idle for the whole wait: a buffered lone `ESC` is now
            // unambiguously the Escape key (no-op when nothing is pending).
            // A zero wait only asked what had arrived, so it resolves one
            // only once it is overdue.
            self.flush_pending_escape();
        }
        Ok(self.next_buffered().or_else(|| self.take_resize()))
    }
}

impl Drop for TtyReader {
    fn drop(&mut self) {
        RAW_INPUT_ACTIVE.store(false, Ordering::Relaxed);
    }
}

#[cfg(test)]
impl TtyReader {
    /// Construct a reader over an arbitrary (pipe) fd for tests, without
    /// installing the `SIGWINCH` handler or touching the global raw-input flag,
    /// so cases can be driven deterministically by writing bytes to the pipe.
    fn for_test(fd: RawFd) -> Self {
        Self {
            parser: InputParser::new(),
            queue: VecDeque::new(),
            stdin_fd: fd,
            wake_fd: None,
            escape_since: None,
            overdue_after: ESC_GRACE,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crossterm::event::KeyCode;

    /// A blocking pipe; `.0` is the read end fed to the reader, `.1` the write
    /// end the test injects bytes on.
    struct Pipe(RawFd, RawFd);
    impl Pipe {
        fn new() -> Self {
            let mut fds = [0 as RawFd; 2];
            // SAFETY: `fds` is a valid 2-element array for `pipe(2)` to fill.
            assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0, "pipe() failed");
            Pipe(fds[0], fds[1])
        }
        fn write(&self, bytes: &[u8]) {
            // SAFETY: writing `bytes.len()` bytes from a valid slice to the
            // write end of our own pipe.
            let n =
                unsafe { libc::write(self.1, bytes.as_ptr() as *const libc::c_void, bytes.len()) };
            assert_eq!(n, bytes.len() as isize, "short pipe write");
        }
    }
    impl Drop for Pipe {
        fn drop(&mut self) {
            // SAFETY: closing our own pipe fds exactly once.
            unsafe {
                libc::close(self.0);
                libc::close(self.1);
            }
        }
    }

    /// A wake (a terminal's output) ends the wait at once with no event, and
    /// is used up by it; keys still come through after it.
    #[test]
    fn a_wake_ends_the_wait_without_an_event() {
        let input = Pipe::new();
        let wake = Pipe::new();
        let mut reader = TtyReader::for_test(input.0);
        reader.wake_on(Some(wake.0));
        // SAFETY: the read end is ours; non-blocking so the drain stops.
        unsafe {
            let flags = libc::fcntl(wake.0, libc::F_GETFL);
            libc::fcntl(wake.0, libc::F_SETFL, flags | libc::O_NONBLOCK);
        }

        wake.write(b"\x01\x01");
        // A plain poll does not look at it.
        let start = Instant::now();
        assert!(reader.poll(Duration::from_millis(50)).unwrap().is_none());
        assert!(start.elapsed() >= Duration::from_millis(40));
        let start = Instant::now();
        assert!(reader
            .poll_or_wake(Duration::from_secs(5))
            .unwrap()
            .is_none());
        assert!(
            start.elapsed() < Duration::from_secs(1),
            "the wake ended the wait"
        );
        // Used up: the next wait runs its course.
        let start = Instant::now();
        assert!(reader
            .poll_or_wake(Duration::from_millis(50))
            .unwrap()
            .is_none());
        assert!(start.elapsed() >= Duration::from_millis(40));

        input.write(b"a");
        let ev = reader.poll_or_wake(Duration::from_secs(5)).unwrap();
        assert!(matches!(ev, Some(InputEvent::Key(k)) if k.code == KeyCode::Char('a')));
    }

    /// A press whose release never reached us — dragged off the pane and let
    /// go over tmux's status line — must not charge a later quit the whole
    /// grace. Only a press still inside its grace is owed a wait, and only
    /// for what is left of it.
    #[test]
    fn release_wait_is_counted_from_the_press() {
        let mut tracker = MouseTracker {
            scan: MouseReportScanner::new(),
            pressed_at: None,
        };
        tracker.scan.feed(b"\x1b[<0;60;5M");
        assert!(tracker.scan.button_down());
        let now = Instant::now();

        tracker.pressed_at = Some(now - Duration::from_secs(2));
        assert_eq!(tracker.release_deadline(now), now, "stale press waits");

        tracker.pressed_at = Some(now - Duration::from_millis(100));
        assert_eq!(
            tracker.release_deadline(now),
            now + MOUSE_RELEASE_GRACE - Duration::from_millis(100)
        );

        tracker.scan.feed(b"\x1b[<0;60;5m");
        assert_eq!(tracker.release_deadline(now), now, "released, yet waits");
    }

    fn drain_events(r: &mut TtyReader) -> Vec<InputEvent> {
        let mut out = Vec::new();
        while let Some(ev) = r.next_buffered() {
            out.push(ev);
        }
        out
    }

    /// #2793: an X10 mouse report split so the first read ends on the lone `ESC`
    /// must arrive as a single `Mouse` event, never the Escape key followed by
    /// its remainder (`[ M C H 4`) as literal keystrokes. Before the fix
    /// `drain_stdin` flushed the `ESC` as soon as no continuation arrived within
    /// `ESC_GRACE`, so this split leaked six key events and zero mouse events.
    #[test]
    fn split_x10_mouse_across_reads_is_one_mouse_event_not_leaked_keys() {
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);

        // Read boundary lands right after the introducing ESC.
        pipe.write(b"\x1b");
        reader.drain_stdin();
        assert!(
            drain_events(&mut reader).is_empty(),
            "lone ESC surfaced before its continuation arrived",
        );

        // The rest of the report (`[ M C H 4` = X10 button 35 @ 40,20) follows
        // on a later read; the buffered ESC must complete it as a mouse event.
        pipe.write(b"[MCH4");
        reader.drain_stdin();
        let events = drain_events(&mut reader);
        assert_eq!(
            events.len(),
            1,
            "expected exactly one event, got {events:?}",
        );
        assert!(
            matches!(events[0], InputEvent::Mouse(_)),
            "expected a single Mouse event, got {:?}",
            events[0],
        );
    }

    /// A genuinely lone `ESC` (nothing follows) still resolves to the Escape
    /// key — but only once stdin goes idle, which the caller signals by calling
    /// `flush_pending_escape` after a poll times out with no more bytes.
    #[test]
    fn lone_escape_resolves_to_escape_key_on_idle() {
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);

        pipe.write(b"\x1b");
        reader.drain_stdin();
        assert!(
            drain_events(&mut reader).is_empty(),
            "ESC must stay buffered while a continuation could still arrive",
        );

        reader.flush_pending_escape();
        let events = drain_events(&mut reader);
        assert_eq!(events.len(), 1, "expected the Escape key, got {events:?}");
        assert!(
            matches!(
                events[0],
                InputEvent::Key(k) if k.code == KeyCode::Esc,
            ),
            "expected Esc key, got {:?}",
            events[0],
        );
    }

    /// A zero-timeout poll only asks what has arrived: a lone `ESC` stays
    /// pending through it, so the rest of its sequence still joins it, until it
    /// is overdue. A poll that waits and sees nothing resolves it as before.
    ///
    /// The `ESC` is kept from going overdue (`overdue_after`) where the test
    /// needs it pending: with the real 15 ms grace a loaded runner can pass it
    /// between reading the `ESC` and polling, and then the poll rightly
    /// resolves it and the check fails.
    #[test]
    fn a_zero_wait_does_not_resolve_a_lone_escape() {
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);
        let never = Duration::from_secs(3600);

        reader.overdue_after = never;
        pipe.write(b"\x1b");
        reader.drain_stdin();
        assert!(reader.poll(Duration::ZERO).unwrap().is_none());
        pipe.write(b"[A");
        let event = reader.poll(Duration::from_millis(50)).unwrap();
        assert!(
            matches!(event, Some(InputEvent::Key(k)) if k.code == KeyCode::Up),
            "expected Up, got {event:?}",
        );

        pipe.write(b"\x1b");
        reader.drain_stdin();
        let event = reader.poll(Duration::from_millis(20)).unwrap();
        assert!(
            matches!(event, Some(InputEvent::Key(k)) if k.code == KeyCode::Esc),
            "expected Esc, got {event:?}",
        );

        // Overdue, even a zero wait resolves it: a loop polling only that way
        // (frames back to back) doesn't hold Escape back.
        pipe.write(b"\x1b");
        reader.drain_stdin();
        assert!(reader.poll(Duration::ZERO).unwrap().is_none());
        reader.overdue_after = ESC_GRACE;
        std::thread::sleep(ESC_GRACE);
        let event = reader.poll(Duration::ZERO).unwrap();
        assert!(
            matches!(event, Some(InputEvent::Key(k)) if k.code == KeyCode::Esc),
            "expected Esc, got {event:?}",
        );
    }

    /// #2930: a legacy terminal transmits Alt+] as `ESC ]` and Alt+[ as
    /// `ESC [` — byte-identical to the OSC/CSI introducers. With nothing
    /// following, the idle flush must resolve them to the Alt chords instead
    /// of swallowing all further input (OSC) or misreading the next key as a
    /// CSI final byte.
    #[test]
    fn lone_osc_and_csi_introducers_resolve_to_alt_brackets_on_idle() {
        use crossterm::event::KeyModifiers;
        for (bytes, chr) in [(&b"\x1b]"[..], ']'), (&b"\x1b["[..], '[')] {
            let pipe = Pipe::new();
            let mut reader = TtyReader::for_test(pipe.0);

            pipe.write(bytes);
            reader.drain_stdin();
            assert!(
                drain_events(&mut reader).is_empty(),
                "introducer must stay buffered while a payload could follow",
            );

            // Stream went idle: the introducer is a legacy Alt chord.
            reader.flush_pending_escape();
            let events = drain_events(&mut reader);
            assert!(
                matches!(
                    events.as_slice(),
                    [InputEvent::Key(k)]
                        if k.code == KeyCode::Char(chr) && k.modifiers == KeyModifiers::ALT,
                ),
                "expected Alt+{chr}, got {events:?}",
            );

            // Typing afterwards works normally (nothing is swallowed).
            pipe.write(b"x");
            reader.drain_stdin();
            let events = drain_events(&mut reader);
            assert!(
                matches!(
                    events.as_slice(),
                    [InputEvent::Key(k)] if k.code == KeyCode::Char('x'),
                ),
                "expected literal 'x', got {events:?}",
            );
        }
    }

    /// A drag is motion, and a motion flood collapses to the report that is
    /// still true. Before this, only `Moved` (no button down) collapsed, so
    /// every cell crossed while dragging a divider arrived as its own event
    /// and cost a full relayout plus a full repaint — a repaint being dearer
    /// than the frame budget, the editor rendered once per intermediate cell
    /// and the divider crawled a second behind the pointer.
    #[test]
    fn a_drag_flood_collapses_to_its_latest_report() {
        use crossterm::event::{MouseButton, MouseEventKind};
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);

        // Sixty SGR left-drag reports walking one column at a time, as a
        // pull on a split divider produces.
        let mut burst = Vec::new();
        for col in 60..120 {
            burst.extend_from_slice(format!("\x1b[<32;{col};5M").as_bytes());
        }
        pipe.write(&burst);
        reader.drain_stdin();

        let events = drain_events(&mut reader);
        assert!(
            matches!(
                events.as_slice(),
                [InputEvent::Mouse(m)]
                    if m.kind == MouseEventKind::Drag(MouseButton::Left) && m.column == 118,
            ),
            "expected one drag at the last column, got {events:?}",
        );
    }

    /// Coalescing collapses a *run*, never two different intents. A press and
    /// a release each mean something at the moment they happened, and a drag
    /// with a different button or a different modifier is a different run —
    /// so none of them may swallow, or be swallowed by, its neighbour.
    #[test]
    fn coalescing_keeps_presses_releases_and_distinct_drag_runs() {
        use crossterm::event::{MouseButton, MouseEventKind};
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);

        // press, two left drags, a Shift+left drag, two right drags, release
        for report in [
            "\x1b[<0;10;5M",
            "\x1b[<32;11;5M",
            "\x1b[<32;12;5M",
            "\x1b[<36;13;5M",
            "\x1b[<34;14;5M",
            "\x1b[<34;15;5M",
            "\x1b[<0;15;5m",
        ] {
            pipe.write(report.as_bytes());
        }
        reader.drain_stdin();

        let kinds: Vec<_> = drain_events(&mut reader)
            .into_iter()
            .map(|e| match e {
                InputEvent::Mouse(m) => (m.kind, m.column),
                other => panic!("expected a mouse event, got {other:?}"),
            })
            .collect();
        assert_eq!(
            kinds,
            vec![
                (MouseEventKind::Down(MouseButton::Left), 9),
                // the two bare left drags collapsed to the later one
                (MouseEventKind::Drag(MouseButton::Left), 11),
                // Shift is a different run, so it did not join them
                (MouseEventKind::Drag(MouseButton::Left), 12),
                // and neither did the right-button drags, which collapsed
                // among themselves
                (MouseEventKind::Drag(MouseButton::Right), 14),
                (MouseEventKind::Up(MouseButton::Left), 14),
            ],
        );
    }

    /// An event handed in from off-stdin — the Linux console mouse, which
    /// arrives over GPM's own fd — collapses on the same rule as a parsed one,
    /// and interleaves with parsed input in the order it was queued.
    #[test]
    fn an_externally_queued_motion_flood_collapses_too() {
        use crossterm::event::{KeyModifiers, MouseButton, MouseEvent, MouseEventKind};
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);

        let drag = |col| {
            InputEvent::Mouse(MouseEvent {
                kind: MouseEventKind::Drag(MouseButton::Left),
                column: col,
                row: 5,
                modifiers: KeyModifiers::empty(),
            })
        };
        // A console drag sweeping ten columns between two stdin keystrokes.
        pipe.write(b"a");
        reader.drain_stdin();
        for col in 20..30 {
            reader.queue_external(drag(col));
        }
        pipe.write(b"b");
        reader.drain_stdin();

        let events = drain_events(&mut reader);
        assert_eq!(
            events.len(),
            3,
            "expected key, one collapsed drag, key — got {events:?}",
        );
        assert!(matches!(events[0], InputEvent::Key(k) if k.code == KeyCode::Char('a')));
        assert!(
            matches!(&events[1], InputEvent::Mouse(m) if m.column == 29),
            "the ten console drags should collapse to the last, got {:?}",
            events[1],
        );
        assert!(matches!(events[2], InputEvent::Key(k) if k.code == KeyCode::Char('b')));
    }

    /// The counterpart guard: an OSC reply whose payload arrives on a later
    /// read (no idle in between) is still swallowed whole, never emitted.
    #[test]
    fn osc_reply_split_across_reads_is_still_swallowed() {
        let pipe = Pipe::new();
        let mut reader = TtyReader::for_test(pipe.0);

        pipe.write(b"\x1b]");
        // The payload is already in the pipe when drain_stdin polls, so the
        // grace-window read pulls it in and the reply is consumed whole.
        pipe.write(b"11;rgb:2e2e/3434/3636\x07");
        reader.drain_stdin();
        // Read whole, as the color it reports: none of it as keys.
        assert_eq!(
            drain_events(&mut reader),
            vec![InputEvent::Color(
                fresh_input_parser::ColorReport::Background((0x2e, 0x34, 0x36))
            )],
        );
    }
}
