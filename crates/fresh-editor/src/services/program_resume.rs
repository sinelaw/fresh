//! Program Resume (OSC 7577): both sides of the protocol.
//!
//! The protocol (draft revision 0.5,
//! <https://www.superlogical.com/rex/docs/build/program-resume>) lets a program
//! running in a terminal tell that terminal how to start it again — `nvim -S
//! session.vim`, `fresh --restore` — so that after the terminal restarts it
//! can bring each pane back running what it ran, not as a bare shell.
//!
//! ```text
//! ESC ] 7577 ; pid=<pid>:time=<unix secs>:argv=<b64>,<b64>…[:cwd=<b64>]:mac=<hex> ST
//! ESC ] 7577 ; pid=<pid>:time=<unix secs>:clear=1:mac=<hex> ST
//! ```
//!
//! A terminal that implements it puts a random per-pane secret in
//! `OSC7577_TOKEN`; a report is only believed when its `mac` is
//! `sha256(<body up to ":mac="> ":" <token>)`, so output that merely *prints*
//! the sequence (a `cat` of a log, a remote host) cannot plant a command.
//!
//! Fresh plays both parts:
//!
//!   * **Program** ([`ProgramReporter`]): fresh itself, run in a terminal that
//!     sets the token, reports the command that reopens its workspace and
//!     clears it when the user quits.
//!   * **Terminal** ([`ResumeTracker`]): fresh's embedded terminals hand each
//!     local shell its own token, verify the reports its programs send, and
//!     the workspace persists the current one so a restored terminal re-runs
//!     it (see `Window::restore_terminal`).
//!
//! Everything protocol-shaped — encoding, the strict parse, the MAC — lives
//! here so both parts agree on it by construction.

use base64::engine::general_purpose::{GeneralPurpose, GeneralPurposeConfig, STANDARD};
use base64::engine::DecodePaddingMode;
use base64::Engine as _;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::HashMap;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

/// The environment variable a terminal sets to advertise support and carry the
/// per-pane secret.
pub const TOKEN_ENV: &str = "OSC7577_TOKEN";

/// Reports whose `time` is further than this from the receiver's clock are
/// ignored (the spec's recommended window).
pub const TIME_WINDOW_SECS: u64 = 60;

/// The longest sequence a program may send and expect every terminal to take
/// (the spec's minimum), counted over the whole escape sequence. The program
/// side never sends more.
pub const MIN_ACCEPTED_SEQUENCE_BYTES: usize = 2048;

/// The longest report *payload* the terminal side buffers. Larger than the
/// spec's minimum, which is all a terminal owes; anything past it is abandoned
/// so a stray introducer without a terminator can't grow without bound.
const MAX_PAYLOAD_BYTES: usize = 8192;

/// The most argv elements the terminal side takes (the spec's minimum is 64).
const MAX_ARGV: usize = 256;

/// The keys this implementation understands, which a report may list in
/// `need`.
const IMPLEMENTED_KEYS: &[&str] = &["pid", "time", "mac", "argv", "cwd", "clear", "need"];

/// Standard alphabet, padding optional on decode, as the spec allows.
const B64_DECODE: GeneralPurpose = GeneralPurpose::new(
    &base64::alphabet::STANDARD,
    GeneralPurposeConfig::new().with_decode_padding_mode(DecodePaddingMode::Indifferent),
);

/// Seconds since the Unix epoch, now.
pub fn unix_now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

/// Whether `token` has the shape the spec gives a token: 22–64 characters of
/// `[A-Za-z0-9_-]`.
pub fn is_valid_token(token: &str) -> bool {
    (22..=64).contains(&token.len())
        && token
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
}

/// A new random token for one terminal pane: 64 hex characters (two v4 UUIDs,
/// 244 random bits from the OS CSPRNG).
pub fn new_token() -> String {
    format!(
        "{}{}",
        uuid::Uuid::new_v4().simple(),
        uuid::Uuid::new_v4().simple()
    )
}

/// The report MAC: lowercase hex SHA-256 of `body ":" token`.
pub fn compute_mac(body: &str, token: &str) -> String {
    let mut hasher = Sha256::new();
    hasher.update(body.as_bytes());
    hasher.update(b":");
    hasher.update(token.as_bytes());
    let digest = hasher.finalize();
    let mut out = String::with_capacity(64);
    for byte in digest {
        out.push_str(&format!("{byte:02x}"));
    }
    out
}

/// Equality that takes the same time wherever the inputs differ, so the MAC
/// check does not leak how much of a forged MAC was right.
fn constant_time_eq(a: &[u8], b: &[u8]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    a.iter().zip(b).fold(0u8, |acc, (x, y)| acc | (x ^ y)) == 0
}

/// A command to resume a program with: what a terminal records from a report,
/// and what a workspace persists for a terminal pane.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ResumeCommand {
    /// Program first (a bare name, resolved on `PATH` when it runs, or an
    /// absolute path), then its arguments, each passed unchanged as one
    /// argument — never joined into shell source.
    pub argv: Vec<String>,
    /// The directory to run it in, when the report named one (or, on the
    /// terminal side, the owner's own working directory at save time).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cwd: Option<PathBuf>,
}

impl ResumeCommand {
    /// Whether `argv[0]` is a program the spec allows: a bare name that does
    /// not look like an option, or an absolute path. A relative path would
    /// depend on a directory nobody can promise at resume time.
    fn program_is_valid(argv: &[String]) -> bool {
        let Some(program) = argv.first() else {
            return false;
        };
        if program.is_empty() || program.starts_with('-') {
            return false;
        }
        !program.contains('/') || Path::new(program).is_absolute()
    }
}

/// What a terminal keeps for a pane: the reported command, plus — when the
/// report named no `cwd` — the owner's own working directory, read from the
/// OS when the report was accepted (the spec's second source). The two are
/// kept apart because they fail differently: a reported `cwd` that no longer
/// exists means "don't resume", an owner's one only "start in the default
/// directory instead".
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ResumeRecord {
    #[serde(flatten)]
    pub command: ResumeCommand,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub owner_cwd: Option<PathBuf>,
}

// ============================================================================
// Program side
// ============================================================================

/// What a program asks of its terminal.
#[derive(Debug, Clone, Copy)]
pub enum Report<'a> {
    /// Run this to resume me.
    Resume(&'a ResumeCommand),
    /// Forget me: I was quit on purpose.
    Clear,
}

/// The body of a report (everything before `:mac=`), or `None` when the
/// command can't be expressed in the protocol: an element that isn't valid
/// text for it, a relative program path, a relative `cwd`.
pub fn encode_body(pid: u32, time: u64, report: Report<'_>) -> Option<String> {
    let mut body = format!("pid={pid}:time={time}");
    match report {
        Report::Clear => body.push_str(":clear=1"),
        Report::Resume(cmd) => {
            if !ResumeCommand::program_is_valid(&cmd.argv)
                || cmd.argv.len() > 64
                || cmd.argv.iter().any(|a| a.chars().any(char::is_control))
            {
                return None;
            }
            let encoded: Vec<String> = cmd.argv.iter().map(|a| STANDARD.encode(a)).collect();
            body.push_str(":argv=");
            body.push_str(&encoded.join(","));
            if let Some(cwd) = &cmd.cwd {
                let cwd = cwd.to_str()?;
                if !Path::new(cwd).is_absolute() || cwd.chars().any(char::is_control) {
                    return None;
                }
                body.push_str(":cwd=");
                body.push_str(&STANDARD.encode(cwd));
            }
        }
    }
    Some(body)
}

/// The whole escape sequence for `report`, signed with `token`, or `None` when
/// it can't be expressed or would be longer than every terminal must accept.
pub fn encode_sequence(pid: u32, time: u64, report: Report<'_>, token: &str) -> Option<String> {
    let body = encode_body(pid, time, report)?;
    let mac = compute_mac(&body, token);
    let seq = format!("\x1b]7577;{body}:mac={mac}\x1b\\");
    (seq.len() <= MIN_ACCEPTED_SEQUENCE_BYTES).then_some(seq)
}

/// Fresh's own reporting, as a program running in a terminal that implements
/// OSC 7577.
///
/// Holds the token (taken out of the environment at startup so nothing fresh
/// starts — the daemon, LSP servers, embedded shells — inherits it), the
/// command last reported, and the last `time` used, since a terminal ignores
/// a report that is not newer than the previous one from the same pid.
#[derive(Debug)]
pub struct ProgramReporter {
    token: String,
    pid: u32,
    last_time: u64,
    current: Option<ResumeCommand>,
    /// Seconds since the epoch: the system clock unless a test gives another.
    clock: fn() -> u64,
}

impl ProgramReporter {
    /// Take `OSC7577_TOKEN` out of this process's environment, and return a
    /// reporter when it held a well-formed token.
    ///
    /// The variable is removed whatever it held: the spec has a program that
    /// reports unset it for the children it starts, and fresh starts many.
    /// Call this before any thread is spawned — environment writes race with
    /// concurrent reads on some platforms.
    pub fn take_from_env() -> Option<Self> {
        let token = std::env::var(TOKEN_ENV).ok();
        if std::env::var_os(TOKEN_ENV).is_some() {
            std::env::remove_var(TOKEN_ENV);
        }
        let token = token.filter(|t| is_valid_token(t))?;
        Some(Self::new(token, std::process::id()))
    }

    /// A reporter for `pid`, signing with `token` (which
    /// [`Self::take_from_env`] reads from the terminal).
    pub fn new(token: String, pid: u32) -> Self {
        Self::with_clock(token, pid, unix_now)
    }

    /// As [`Self::new`], with `clock` in place of the system clock.
    pub fn with_clock(token: String, pid: u32, clock: fn() -> u64) -> Self {
        Self {
            token,
            pid,
            last_time: 0,
            current: None,
            clock,
        }
    }

    /// A `time` newer than any sent before: the clock, or one past the last
    /// report when two land in the same second.
    fn next_time(&mut self) -> u64 {
        let time = (self.clock)().max(self.last_time + 1);
        self.last_time = time;
        time
    }

    /// The sequence reporting `cmd`, remembering it so [`Self::refresh`] can
    /// send it again. When `cmd` can't be expressed this withdraws the
    /// command reported before, if any, so the terminal doesn't keep
    /// resuming it.
    pub fn report(&mut self, cmd: ResumeCommand) -> Option<String> {
        let time = self.next_time();
        match encode_sequence(self.pid, time, Report::Resume(&cmd), &self.token) {
            Some(seq) => {
                self.current = Some(cmd);
                Some(seq)
            }
            None => {
                tracing::debug!("OSC 7577: resume command not expressible; clearing instead");
                self.clear()
            }
        }
    }

    /// The last reported command again, for when the program has the
    /// terminal back (after `fg`). `None` when nothing was reported.
    pub fn refresh(&mut self) -> Option<String> {
        let cmd = self.current.clone()?;
        self.report(cmd)
    }

    /// The sequence that withdraws the report, for a deliberate quit —
    /// `None` when nothing is reported. A `clear` removes the record of the
    /// pid it names, and in a terminal that keeps only the latest report a
    /// stray one would also drop what the program that started us (git
    /// running `$EDITOR`) reported.
    pub fn clear(&mut self) -> Option<String> {
        self.current.take()?;
        let time = self.next_time();
        encode_sequence(self.pid, time, Report::Clear, &self.token)
    }
}

/// This process's reporter, when it runs in a terminal that implements the
/// protocol. Set once by [`init_from_env`], early in `main`; every other
/// entry point is a no-op until then, and stays one in a terminal without
/// the protocol.
static PROGRAM: std::sync::Mutex<Option<ProgramReporter>> = std::sync::Mutex::new(None);

/// Take `OSC7577_TOKEN` out of the environment (always) and keep a reporter
/// for this process when it held a token. Call first thing in `main`, before
/// any thread or child process exists.
pub fn init_from_env() {
    let reporter = ProgramReporter::take_from_env();
    if let Ok(mut slot) = PROGRAM.lock() {
        *slot = reporter;
    }
}

fn with_program(f: impl FnOnce(&mut ProgramReporter) -> Option<String>) {
    let seq = match PROGRAM.lock() {
        Ok(mut slot) => slot.as_mut().and_then(f),
        Err(_) => None,
    };
    write_to_terminal(seq);
}

/// Report `cmd` as the command that resumes this process.
pub fn report_resume(cmd: ResumeCommand) {
    with_program(|p| p.report(cmd));
}

/// Report the last command again: the process has the terminal back.
pub fn refresh_resume() {
    with_program(ProgramReporter::refresh);
}

/// Withdraw the report: the user quit on purpose.
pub fn clear_resume() {
    with_program(ProgramReporter::clear);
}

/// The program to put first in fresh's own resume command.
///
/// The name it was started by when that was a bare name found on `PATH`, so
/// the command keeps working after an upgrade replaces the binary; otherwise
/// the absolute path of the binary (the AppImage itself rather than its
/// temporary mount).
pub fn own_program() -> Option<String> {
    // Only when this binary is the AppImage's own: the variables are
    // inherited, so a fresh started from inside some other AppImage sees
    // that one's.
    if let (Some(appimage), Some(appdir), Ok(exe)) = (
        std::env::var_os("APPIMAGE"),
        std::env::var_os("APPDIR"),
        std::env::current_exe(),
    ) {
        if exe.starts_with(&appdir) {
            return appimage.into_string().ok();
        }
    }
    let argv0 = std::env::args().next()?;
    let path = Path::new(&argv0);
    if !argv0.is_empty() && path.components().count() == 1 && !argv0.starts_with('-') {
        return Some(argv0);
    }
    let exe = std::env::current_exe().ok()?;
    exe.to_str().map(str::to_owned)
}

/// Write a report sequence to the terminal on stdout. Best-effort: the
/// report is a convenience and must never disrupt editing.
pub fn write_to_terminal(seq: Option<String>) {
    use std::io::IsTerminal;
    let Some(seq) = seq else {
        return;
    };
    let mut out = std::io::stdout();
    if !out.is_terminal() {
        return;
    }
    if let Err(e) = out.write_all(seq.as_bytes()).and_then(|()| out.flush()) {
        tracing::debug!("OSC 7577: failed to write report: {e}");
    }
}

// ============================================================================
// Terminal side
// ============================================================================

/// Programs that run what follows them somewhere the token must not go:
/// another machine, a container or VM, another user, or a sandbox. The spec
/// keeps the token on this machine, and has a program that "restricts" its
/// children (another user, a chroot, a sandbox) remove it.
const BOUNDARY_COMMANDS: &[&str] = &[
    // Other machines.
    "ssh",
    "autossh",
    "mosh",
    "mosh-client",
    "et",
    "telnet",
    "rsh",
    "gcloud",
    "az",
    "aws",
    // Containers and VMs.
    "docker",
    "podman",
    "nerdctl",
    "kubectl",
    "oc",
    "lxc",
    "lxc-attach",
    "lxc-execute",
    "incus",
    "distrobox",
    "distrobox-enter",
    "toolbox",
    "machinectl",
    "systemd-nspawn",
    "multipass",
    "vagrant",
    "limactl",
    "lima",
    "orb",
    "orbctl",
    "wsl",
    // Other users.
    "sudo",
    "su",
    "doas",
    "runuser",
    "pkexec",
    "sg",
    "run0",
    // Sandboxes and namespaces.
    "chroot",
    "schroot",
    "bwrap",
    "firejail",
    "nsenter",
    "unshare",
    "flatpak-spawn",
];

/// Programs that run the command after their own options, on this machine,
/// as this user: looked through to find what really runs.
const TRANSPARENT_LAUNCHERS: &[&str] = &["env", "nice", "nohup", "setsid", "stdbuf", "exec"];

/// Whether a terminal started as `command args…` would carry its token across
/// one of those boundaries, so that it must not be given one. Recognised by
/// the program's name, also behind `env`, `nice` and the like; a shell
/// running `ssh` from its startup files can't be seen from here, and there
/// `ssh` itself keeps the variable to this machine unless configured to send
/// it.
pub fn crosses_boundary(command: &str, args: &[String]) -> bool {
    // Either separator, whatever this host uses: the shell setting may name
    // a Windows program (`wsl.exe`) while this build reads it, or the
    // reverse.
    let name = |s: &str| -> String {
        let base = s
            .rsplit(['/', '\\'])
            .next()
            .unwrap_or(s)
            .to_ascii_lowercase();
        base.strip_suffix(".exe").map(str::to_owned).unwrap_or(base)
    };
    let program = name(command);
    if TRANSPARENT_LAUNCHERS.contains(&program.as_str()) {
        // What the launcher runs comes after its own options, some of which
        // take values (`nice -n 5`): rather than parse each launcher, any
        // later argument naming a boundary program counts — erring towards
        // keeping the token back.
        return args
            .iter()
            .any(|a| BOUNDARY_COMMANDS.contains(&name(a).as_str()));
    }
    BOUNDARY_COMMANDS.contains(&program.as_str())
}

/// Why a report was dropped without effect. Kept for logging and tests.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Ignored {
    /// The `?` body the spec reserves.
    Reserved,
    /// No `mac`, or not the last key, or not 64 lowercase hex digits.
    MissingMac,
    /// The MAC does not match this pane's token.
    BadMac,
    /// `pid` or `time` missing or unreadable, so neither the time check nor a
    /// rejection could be applied.
    NoOwner,
    /// `time` outside the window around the receiver's clock.
    Stale,
    /// `time` not newer than the last report accepted from the same pid.
    Replayed,
}

/// What a well-signed, in-window report asks for: a record to keep, a record
/// to drop, or — when its content broke a rule — the rejection, which also
/// drops every record of its owner.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Verdict {
    Resume(ResumeCommand),
    Clear,
    Rejected(&'static str),
}

/// A report that passed the MAC and window checks.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Checked {
    pub pid: u32,
    pub time: u64,
    pub verdict: Verdict,
}

/// Check one report payload (the text between `ESC ] 7577 ;` and its
/// terminator) against `token`, at `now`.
///
/// The order is the spec's: a report that fails the MAC or the time window is
/// ignored outright; only then is the content parsed, and a content error
/// becomes [`Verdict::Rejected`] (which removes the owner's records) rather
/// than silence. The replay check needs per-pid state and is
/// [`ResumeTracker`]'s.
pub fn check_report(payload: &str, token: &str, now: u64) -> Result<Checked, Ignored> {
    if payload == "?" {
        return Err(Ignored::Reserved);
    }
    let (body, mac) = payload.rsplit_once(":mac=").ok_or(Ignored::MissingMac)?;
    if mac.len() != 64 || !mac.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f')) {
        return Err(Ignored::MissingMac);
    }
    if !constant_time_eq(compute_mac(body, token).as_bytes(), mac.as_bytes()) {
        return Err(Ignored::BadMac);
    }

    // The owner and the time, read before the strict parse: a report whose
    // content is wrong is still *rejected* (its owner's records dropped), and
    // that needs both.
    let field = |key: &str| {
        body.split(':')
            .find_map(|pair| pair.strip_prefix(key)?.strip_prefix('='))
    };
    let number = |s: &str| -> Option<u64> {
        (!s.is_empty() && !s.starts_with('0') && s.bytes().all(|b| b.is_ascii_digit()))
            .then(|| s.parse().ok())
            .flatten()
    };
    let time = field("time").and_then(number).ok_or(Ignored::NoOwner)?;
    let pid = field("pid")
        .and_then(number)
        .and_then(|p| u32::try_from(p).ok())
        .ok_or(Ignored::NoOwner)?;
    if time.abs_diff(now) > TIME_WINDOW_SECS {
        return Err(Ignored::Stale);
    }

    let verdict = match parse_body(body) {
        Ok(verdict) => verdict,
        Err(reason) => Verdict::Rejected(reason),
    };
    Ok(Checked { pid, time, verdict })
}

/// The strict parse of a report body (MAC already stripped).
fn parse_body(body: &str) -> Result<Verdict, &'static str> {
    let mut fields: HashMap<&str, &str> = HashMap::new();
    for pair in body.split(':') {
        let (key, value) = pair.split_once('=').ok_or("malformed pair")?;
        if key.is_empty() || !key.bytes().all(|b| b.is_ascii_lowercase()) {
            return Err("malformed key");
        }
        if !value.bytes().all(|b| {
            b.is_ascii_alphanumeric() || matches!(b, b'_' | b'.' | b',' | b'+' | b'/' | b'=' | b'-')
        }) {
            return Err("malformed value");
        }
        // `mac` is the last key, already split off: another one in the
        // body is a repeat.
        if key == "mac" || fields.insert(key, value).is_some() {
            return Err("repeated key");
        }
    }

    if let Some(need) = fields.get("need") {
        if need.is_empty() {
            return Err("empty need");
        }
        if need.split(',').any(|k| !IMPLEMENTED_KEYS.contains(&k)) {
            return Err("needs an unimplemented key");
        }
    }

    match (fields.get("argv"), fields.get("clear")) {
        (Some(_), Some(_)) => Err("both argv and clear"),
        (None, None) => Err("neither argv nor clear"),
        (None, Some(&clear)) => {
            if clear == "1" {
                Ok(Verdict::Clear)
            } else {
                Err("bad clear value")
            }
        }
        (Some(&argv), None) => {
            let argv = argv
                .split(',')
                .map(decode_text)
                .collect::<Result<Vec<_>, _>>()?;
            if argv.len() > MAX_ARGV {
                return Err("command too long");
            }
            if !ResumeCommand::program_is_valid(&argv) {
                return Err("program is not a bare name or absolute path");
            }
            let cwd = match fields.get("cwd") {
                Some(cwd) => {
                    let cwd = PathBuf::from(decode_text(cwd)?);
                    if !cwd.is_absolute() {
                        return Err("relative cwd");
                    }
                    Some(cwd)
                }
                None => None,
            };
            Ok(Verdict::Resume(ResumeCommand { argv, cwd }))
        }
    }
}

/// One base64 element: valid UTF-8 with no control characters.
fn decode_text(b64: &str) -> Result<String, &'static str> {
    let bytes = B64_DECODE.decode(b64).map_err(|_| "bad base64")?;
    let text = String::from_utf8(bytes).map_err(|_| "invalid UTF-8")?;
    if text.chars().any(char::is_control) {
        return Err("control character");
    }
    Ok(text)
}

/// Incremental scanner for `ESC ] 7577 ; <payload> ST` in a raw PTY byte
/// stream. The embedded emulator drops OSCs it doesn't know, and sequences
/// can straddle reads, so — like the OSC 7 scanner — this is a resumable
/// state machine fed every byte that flows to the emulator.
#[derive(Debug, Default)]
pub struct ReportScanner {
    intro_match: usize,
    collecting: bool,
    saw_esc: bool,
    buf: Vec<u8>,
}

const REPORT_INTRO: &[u8] = b"\x1b]7577;";

impl ReportScanner {
    /// Feed one chunk; returns each payload that completes in it.
    pub fn feed(&mut self, data: &[u8], out: &mut Vec<String>) {
        for &byte in data {
            if self.collecting {
                if self.saw_esc {
                    self.saw_esc = false;
                    if byte == b'\\' {
                        self.finish(out);
                        continue;
                    }
                    // Any other byte after ESC abandons this sequence — and
                    // that ESC may be the start of the next one (a real
                    // report after a stray, unterminated introducer), so it
                    // is matched as an introducer below.
                    self.reset();
                    self.intro_match = 1;
                } else if byte == 0x07 {
                    self.finish(out);
                    continue;
                } else if byte == 0x1b {
                    self.saw_esc = true;
                    continue;
                } else if self.buf.len() >= MAX_PAYLOAD_BYTES {
                    // Oversized: not received whole, so ignored.
                    self.reset();
                    continue;
                } else {
                    self.buf.push(byte);
                    continue;
                }
            }
            if byte == REPORT_INTRO[self.intro_match] {
                self.intro_match += 1;
                if self.intro_match == REPORT_INTRO.len() {
                    self.collecting = true;
                    self.intro_match = 0;
                    self.buf.clear();
                }
            } else {
                // ESC is the introducer's only byte that also starts it.
                self.intro_match = usize::from(byte == REPORT_INTRO[0]);
            }
        }
    }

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

/// A process's identity at the time a record was accepted, so a record is
/// dropped when its owner exits — and not inherited by an unrelated process
/// that later reuses the pid.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Owner {
    pid: u32,
    /// Start time where the platform reports one (clock ticks since boot on
    /// Linux, microseconds since the epoch on macOS).
    start: Option<u64>,
}

#[derive(Debug, Clone)]
struct Record {
    owner: Owner,
    record: ResumeRecord,
    /// Acceptance order, newest highest.
    seq: u64,
    /// When the owner was first seen gone. The record is kept for
    /// [`EXIT_GRACE`] after that: at logout or shutdown a program can exit
    /// just before its terminal does, and the spec has the terminal treat
    /// that as still running.
    exited_at: Option<std::time::Instant>,
}

/// How long a record outlives its owner — the spec's "a second or two". Any
/// longer would bring back a program the user quit just before the terminal
/// ended.
pub const EXIT_GRACE: std::time::Duration = std::time::Duration::from_secs(2);

/// One terminal pane's OSC 7577 state: its token and the records its programs
/// have reported.
///
/// Time comes in from the caller (`now`), never from a clock of its own, so
/// the editor drives it from its time source and tests drive it by hand.
#[derive(Debug)]
pub struct ResumeTracker {
    token: String,
    /// The pane's session leader (the shell the PTY was opened for). A report
    /// from a process outside its session is not this pane's, and is ignored.
    session_leader: Option<u32>,
    records: Vec<Record>,
    last_time: HashMap<u32, u64>,
    next_seq: u64,
    /// Whether the records changed since [`Self::take_changed`] last asked —
    /// what tells the editor to save them now rather than at quit, since a
    /// terminal that is killed has no chance to.
    changed: bool,
}

impl ResumeTracker {
    pub fn new(token: String) -> Self {
        Self {
            token,
            session_leader: None,
            records: Vec::new(),
            last_time: HashMap::new(),
            next_seq: 0,
            changed: false,
        }
    }

    /// Bind the tracker to the pane's shell, once its pid is known.
    pub fn set_session_leader(&mut self, pid: Option<u32>) {
        self.session_leader = pid;
    }

    /// Apply one report payload from the pane's output. `unix_time` is the
    /// receiver's clock, in seconds, for the time window.
    pub fn handle_payload(&mut self, payload: &str, unix_time: u64) {
        let checked = match check_report(payload, &self.token, unix_time) {
            Ok(checked) => checked,
            Err(why) => {
                tracing::debug!("OSC 7577 report ignored: {why:?}");
                return;
            }
        };
        // Earlier than the last accepted report from this pid: a report sent
        // before it, arriving late. The same second is fine — the spec's own
        // example reports and clears within one.
        if self
            .last_time
            .get(&checked.pid)
            .is_some_and(|&last| checked.time < last)
        {
            tracing::debug!("OSC 7577 report ignored: {:?}", Ignored::Replayed);
            return;
        }
        // The pid is not a credential (the token is), but a report naming a
        // process that isn't running in this pane would make a record nothing
        // ever clears.
        let Some(owner) = proc_info::owner_in_session(checked.pid, self.session_leader) else {
            tracing::debug!(
                "OSC 7577 report ignored: pid {} is not a live process in this pane",
                checked.pid
            );
            return;
        };
        self.last_time.insert(checked.pid, checked.time);
        let before = self.records.len();
        self.records.retain(|r| r.owner.pid != checked.pid);
        self.changed |= self.records.len() != before;
        match checked.verdict {
            Verdict::Resume(command) => {
                tracing::debug!("OSC 7577: pid {} reported {:?}", checked.pid, command.argv);
                // No `cwd` key: the owner's directory, read now, at acceptance.
                let owner_cwd = if command.cwd.is_none() {
                    proc_info::cwd(checked.pid)
                } else {
                    None
                };
                self.push(owner, ResumeRecord { command, owner_cwd });
            }
            Verdict::Clear => {
                tracing::debug!("OSC 7577: pid {} cleared its record", checked.pid);
            }
            Verdict::Rejected(reason) => {
                tracing::debug!(
                    "OSC 7577 report from pid {} rejected: {reason}",
                    checked.pid
                );
            }
        }
    }

    fn push(&mut self, owner: Owner, record: ResumeRecord) {
        self.next_seq += 1;
        self.records.push(Record {
            owner,
            record,
            seq: self.next_seq,
            exited_at: None,
        });
        self.changed = true;
    }

    /// Make `record` the record of `pid`, as if it had reported it: what a
    /// terminal does for a program it just resumed, which the spec has own
    /// the record it was resumed from until it reports for itself (or exits).
    pub fn adopt(&mut self, pid: u32, record: ResumeRecord) {
        let Some(owner) = proc_info::owner_in_session(pid, None) else {
            return;
        };
        self.records.retain(|r| r.owner.pid != pid);
        self.push(owner, record);
    }

    /// Notice owners that have exited: stamp each the first time it is seen
    /// gone, and drop the ones gone for longer than [`EXIT_GRACE`]. Called
    /// about once a second, so an exit is stamped within a second of when it
    /// happened.
    pub fn observe_exits(&mut self, now: std::time::Instant) {
        for r in &mut self.records {
            if r.exited_at.is_none() && !proc_info::is_alive(r.owner) {
                r.exited_at = Some(now);
                self.changed = true;
            }
        }
        let before = self.records.len();
        self.records.retain(|r| {
            r.exited_at
                .is_none_or(|t| now.saturating_duration_since(t) <= EXIT_GRACE)
        });
        self.changed |= self.records.len() != before;
    }

    /// Whether the records changed since the last call — accepted, replaced,
    /// cleared, rejected, or an owner seen exiting — clearing the flag.
    pub fn take_changed(&mut self) -> bool {
        std::mem::take(&mut self.changed)
    }

    /// The command to resume this pane with, if any of its programs reported
    /// one and is still running — or exited within [`EXIT_GRACE`] of `now`.
    ///
    /// Of the records left, an ancestor's wins over a descendant's (the
    /// outermost program is the one the pane was running; a child it started
    /// reports for itself only), and among unrelated ones the newest.
    pub fn current(&mut self, now: std::time::Instant) -> Option<ResumeRecord> {
        self.observe_exits(now);
        let live: Vec<u32> = self
            .records
            .iter()
            .filter(|r| r.exited_at.is_none())
            .map(|r| r.owner.pid)
            .collect();
        let record = self
            .records
            .iter()
            .filter(|r| {
                !live.iter().any(|&other| {
                    other != r.owner.pid && proc_info::descends_from(r.owner.pid, other)
                })
            })
            .max_by_key(|r| r.seq)?;
        Some(record.record.clone())
    }
}

/// The little of the process table the terminal side needs: a process's
/// parent, session and start time, and its working directory. Linux reads
/// `/proc`; macOS asks `proc_pidinfo`; other Unixes can only tell whether a
/// pid is alive. Windows never hands out a token, so never gets here.
mod proc_info {
    use super::Owner;
    use std::path::PathBuf;

    /// What the checks need to know about one live process.
    #[derive(Debug, Clone, Copy)]
    struct Info {
        ppid: u32,
        session: Option<u32>,
        start: Option<u64>,
    }

    #[cfg(target_os = "linux")]
    fn info(pid: u32) -> Option<Info> {
        // Bytes, not a string: the command name in it need not be UTF-8.
        let bytes = std::fs::read(format!("/proc/{pid}/stat")).ok()?;
        let text = String::from_utf8_lossy(&bytes);
        // The command name is in parentheses and may itself contain spaces
        // or parentheses; every field after the last `)` is plain.
        let rest = &text[text.rfind(')')? + 1..];
        let fields: Vec<&str> = rest.split_whitespace().collect();
        // fields[0] is field 3 (state): ppid is field 4, session field 6,
        // starttime field 22.
        Some(Info {
            ppid: fields.get(1)?.parse().ok()?,
            session: fields.get(3)?.parse().ok(),
            start: fields.get(19)?.parse().ok(),
        })
    }

    #[cfg(target_os = "macos")]
    fn info(pid: u32) -> Option<Info> {
        let pid = libc::pid_t::try_from(pid).ok()?;
        // SAFETY: `proc_bsdinfo` is plain old data, and `proc_pidinfo` writes
        // at most the size it is given into it.
        let mut bsd: libc::proc_bsdinfo = unsafe { std::mem::zeroed() };
        let size = std::mem::size_of::<libc::proc_bsdinfo>() as libc::c_int;
        let got = unsafe {
            libc::proc_pidinfo(
                pid,
                libc::PROC_PIDTBSDINFO,
                0,
                std::ptr::addr_of_mut!(bsd).cast(),
                size,
            )
        };
        if got != size {
            return None;
        }
        // SAFETY: `getsid` has no memory preconditions; -1 is a failure.
        let session = unsafe { libc::getsid(pid) };
        Some(Info {
            ppid: bsd.pbi_ppid,
            session: u32::try_from(session).ok(),
            start: Some(bsd.pbi_start_tvsec * 1_000_000 + bsd.pbi_start_tvusec),
        })
    }

    #[cfg(all(unix, not(any(target_os = "linux", target_os = "macos"))))]
    fn info(pid: u32) -> Option<Info> {
        // SAFETY: signal 0 only checks; it delivers nothing.
        let alive = unsafe { libc::kill(pid as libc::pid_t, 0) == 0 };
        alive.then_some(Info {
            ppid: 0,
            session: None,
            start: None,
        })
    }

    #[cfg(not(unix))]
    fn info(_pid: u32) -> Option<Info> {
        None
    }

    /// `pid`'s identity, when it is a live process in `leader`'s session (or
    /// merely live, where the session can't be read or isn't known).
    pub fn owner_in_session(pid: u32, leader: Option<u32>) -> Option<Owner> {
        let info = info(pid)?;
        if let (Some(leader), Some(session)) = (leader, info.session) {
            if leader != session {
                return None;
            }
        }
        Some(Owner {
            pid,
            start: info.start,
        })
    }

    /// Whether the process `owner` names is still the one that reported.
    pub fn is_alive(owner: Owner) -> bool {
        info(owner.pid).is_some_and(|i| owner.start.is_none() || i.start == owner.start)
    }

    /// Whether `pid` is a (strict) descendant of `ancestor`. Always `false`
    /// where parents can't be read.
    pub fn descends_from(pid: u32, ancestor: u32) -> bool {
        let mut current = pid;
        // Bounded: a cycle can't happen in a real process table, but a
        // racing read must not spin forever.
        for _ in 0..128 {
            match info(current) {
                Some(i) if i.ppid == ancestor => return true,
                Some(i) if i.ppid > 1 => current = i.ppid,
                _ => return false,
            }
        }
        false
    }

    /// `pid`'s working directory, where the platform exposes it.
    pub fn cwd(pid: u32) -> Option<PathBuf> {
        #[cfg(target_os = "linux")]
        {
            std::fs::read_link(format!("/proc/{pid}/cwd")).ok()
        }
        #[cfg(target_os = "macos")]
        {
            use std::os::unix::ffi::OsStrExt;
            let pid = libc::pid_t::try_from(pid).ok()?;
            // SAFETY: as in `info`: plain data, written within its size.
            let mut vnode: libc::proc_vnodepathinfo = unsafe { std::mem::zeroed() };
            let size = std::mem::size_of::<libc::proc_vnodepathinfo>() as libc::c_int;
            let got = unsafe {
                libc::proc_pidinfo(
                    pid,
                    libc::PROC_PIDVNODEPATHINFO,
                    0,
                    std::ptr::addr_of_mut!(vnode).cast(),
                    size,
                )
            };
            if got != size {
                return None;
            }
            // SAFETY: `vip_path` is a NUL-terminated C string the kernel
            // filled in; it lies entirely within `vnode`.
            let path = unsafe { std::ffi::CStr::from_ptr(vnode.pvi_cdir.vip_path.as_ptr().cast()) };
            let path = PathBuf::from(std::ffi::OsStr::from_bytes(path.to_bytes()));
            path.is_absolute().then_some(path)
        }
        #[cfg(not(any(target_os = "linux", target_os = "macos")))]
        {
            let _ = pid;
            None
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Instant;

    /// The token the spec's examples are signed with.
    const SPEC_TOKEN: &str = "dummy-token-replace-me";
    const SPEC_TIME: u64 = 1795543200;

    fn cmd(argv: &[&str], cwd: Option<&str>) -> ResumeCommand {
        ResumeCommand {
            argv: argv.iter().map(|s| s.to_string()).collect(),
            cwd: cwd.map(PathBuf::from),
        }
    }

    /// The record a tracker keeps for `cmd` from this (live) test process.
    fn record(cmd: &ResumeCommand) -> ResumeRecord {
        ResumeRecord {
            command: cmd.clone(),
            owner_cwd: if cmd.cwd.is_none() && cfg!(target_os = "linux") {
                std::env::current_dir().ok()
            } else {
                None
            },
        }
    }

    /// The spec's example reports, byte for byte.
    #[test]
    fn encodes_the_spec_examples() {
        let nvim = cmd(
            &[
                "nvim",
                "-S",
                "/home/user/.local/state/nvim/sessions/8f2c1d.vim",
            ],
            None,
        );
        assert_eq!(
            encode_sequence(74877, SPEC_TIME, Report::Resume(&nvim), SPEC_TOKEN).unwrap(),
            "\x1b]7577;pid=74877:time=1795543200:argv=bnZpbQ==,LVM=,\
             L2hvbWUvdXNlci8ubG9jYWwvc3RhdGUvbnZpbS9zZXNzaW9ucy84ZjJjMWQudmlt:\
             mac=9dbb99bfb856749a87563839d7ce9062818d78cf25909db93f309e0cd3b1909b\x1b\\"
        );
        assert_eq!(
            encode_sequence(74877, SPEC_TIME, Report::Clear, SPEC_TOKEN).unwrap(),
            "\x1b]7577;pid=74877:time=1795543200:clear=1:\
             mac=c30603369f98fef581a4098be889175b0c74f0641e49f8b25f4326cb38f97c93\x1b\\"
        );
        let lazygit = cmd(&["lazygit"], Some("/home/user/src/project"));
        assert_eq!(
            encode_sequence(74877, SPEC_TIME, Report::Resume(&lazygit), SPEC_TOKEN).unwrap(),
            "\x1b]7577;pid=74877:time=1795543200:argv=bGF6eWdpdA==:\
             cwd=L2hvbWUvdXNlci9zcmMvcHJvamVjdA==:\
             mac=35cb909805c380336efd3689a125acc774a9dec8422a1d21492ebec06ca758e1\x1b\\"
        );
    }

    fn payload(seq: &str) -> &str {
        seq.strip_prefix("\x1b]7577;")
            .and_then(|s| s.strip_suffix("\x1b\\"))
            .unwrap()
    }

    #[test]
    fn checks_the_spec_examples() {
        let lazygit = cmd(&["lazygit"], Some("/home/user/src/project"));
        let seq = encode_sequence(74877, SPEC_TIME, Report::Resume(&lazygit), SPEC_TOKEN).unwrap();
        assert_eq!(
            check_report(payload(&seq), SPEC_TOKEN, SPEC_TIME + 30),
            Ok(Checked {
                pid: 74877,
                time: SPEC_TIME,
                verdict: Verdict::Resume(lazygit),
            })
        );
        let clear = encode_sequence(74877, SPEC_TIME, Report::Clear, SPEC_TOKEN).unwrap();
        assert_eq!(
            check_report(payload(&clear), SPEC_TOKEN, SPEC_TIME).map(|c| c.verdict),
            Ok(Verdict::Clear)
        );
    }

    #[test]
    fn ignores_reports_that_fail_the_mac_or_window() {
        let seq = encode_sequence(7, SPEC_TIME, Report::Clear, SPEC_TOKEN).unwrap();
        let p = payload(&seq);
        assert_eq!(
            check_report(p, "another-token-of-22-chars", SPEC_TIME),
            Err(Ignored::BadMac)
        );
        assert_eq!(
            check_report(p, SPEC_TOKEN, SPEC_TIME + TIME_WINDOW_SECS + 1),
            Err(Ignored::Stale)
        );
        assert_eq!(
            check_report("?", SPEC_TOKEN, SPEC_TIME),
            Err(Ignored::Reserved)
        );
        assert_eq!(
            check_report("pid=7:time=1795543200:clear=1", SPEC_TOKEN, SPEC_TIME),
            Err(Ignored::MissingMac)
        );
        // `mac` must be the last key.
        let body = "pid=7:time=1795543200:clear=1";
        let mac = compute_mac(body, SPEC_TOKEN);
        assert_eq!(
            check_report(&format!("mac={mac}:{body}"), SPEC_TOKEN, SPEC_TIME),
            Err(Ignored::MissingMac)
        );
    }

    /// Sign an arbitrary body, the way a (possibly buggy) program would.
    fn signed(body: &str) -> String {
        format!("{body}:mac={}", compute_mac(body, SPEC_TOKEN))
    }

    fn verdict(body: &str) -> Verdict {
        check_report(&signed(body), SPEC_TOKEN, SPEC_TIME)
            .unwrap()
            .verdict
    }

    #[test]
    fn rejects_well_signed_reports_that_break_the_rules() {
        let t = "pid=7:time=1795543200";
        let b64 = |s: &str| STANDARD.encode(s);
        let rejected = |body: String| {
            assert!(
                matches!(verdict(&body), Verdict::Rejected(_)),
                "should reject {body}"
            );
        };
        rejected(format!("{t}:argv={}:clear=1", b64("vim")));
        rejected(t.to_string());
        rejected(format!("{t}:argv={}", b64("bin/vim")));
        rejected(format!("{t}:argv={}", b64("-vim")));
        rejected(format!("{t}:argv={}:cwd={}", b64("vim"), b64("src")));
        rejected(format!("{t}:argv={}:need=env", b64("vim")));
        rejected(format!("{t}:argv={}:argv={}", b64("vim"), b64("vim")));
        rejected(format!("{t}:argv={}", b64("vim\nrm")));
        rejected(format!("{t}:argv=!!!"));
        rejected(format!("{t}:clear=2"));
        rejected(format!("{t}:argv={},{}", b64(""), b64("x")));
        rejected(format!("{t}:argv={}:mac=00", b64("vim")));
    }

    #[test]
    fn accepts_the_lenient_forms_the_spec_allows() {
        let t = "pid=7:time=1795543200";
        // Padding optional, empty non-program elements, unknown keys, a need
        // of implemented keys.
        assert_eq!(
            verdict(&format!("{t}:argv=dmlt,,LVM:future=x:need=argv,cwd")),
            Verdict::Resume(cmd(&["vim", "", "-S"], None))
        );
        assert_eq!(
            verdict(&format!("{t}:argv={}", STANDARD.encode("/usr/bin/vim"))),
            Verdict::Resume(cmd(&["/usr/bin/vim"], None))
        );
    }

    #[test]
    fn program_side_refuses_what_it_cannot_express() {
        let bad = cmd(&["./fresh"], None);
        assert!(encode_body(1, 1, Report::Resume(&bad)).is_none());
        let long = cmd(&["fresh", &"x".repeat(3000)], None);
        assert!(encode_sequence(1, 1, Report::Resume(&long), SPEC_TOKEN).is_none());
    }

    #[test]
    fn reporter_times_strictly_increase_and_fall_back_to_clear() {
        let mut reporter = ProgramReporter::new(SPEC_TOKEN.to_string(), 42);
        let first = reporter
            .report(cmd(&["fresh", "--restore"], Some("/tmp")))
            .unwrap();
        let second = reporter.refresh().unwrap();
        let time = |seq: &str| {
            check_report(payload(seq), SPEC_TOKEN, unix_now())
                .unwrap()
                .time
        };
        assert!(time(&second) > time(&first));
        // A command that can't be expressed withdraws the old one.
        let fallback = reporter.report(cmd(&["./relative"], None)).unwrap();
        assert_eq!(
            check_report(payload(&fallback), SPEC_TOKEN, unix_now())
                .unwrap()
                .verdict,
            Verdict::Clear
        );
        assert!(reporter.refresh().is_none());
        // Nothing standing: nothing to clear, and no stray `clear` sent.
        assert!(reporter.clear().is_none());
        assert!(reporter.report(cmd(&["./relative"], None)).is_none());
    }

    #[test]
    fn scanner_finds_reports_split_across_reads_with_either_terminator() {
        let mut scanner = ReportScanner::default();
        let mut out = Vec::new();
        scanner.feed(b"hello \x1b]75", &mut out);
        scanner.feed(b"77;pid=1:mac=ab\x1b", &mut out);
        assert!(out.is_empty());
        scanner.feed(b"\\ world \x1b]7577;x\x07 \x1b]7;file:///tmp\x07", &mut out);
        assert_eq!(out, vec!["pid=1:mac=ab".to_string(), "x".to_string()]);

        // A stray, unterminated introducer doesn't swallow the report after
        // it: that report's ESC both ends the stray and starts itself.
        let mut out = Vec::new();
        scanner.feed(b"\x1b]7577;junk \x1b]7577;real\x1b\\", &mut out);
        assert_eq!(out, vec!["real".to_string()]);
    }

    #[test]
    fn boundary_crossing_shells_are_recognised() {
        let args = |a: &[&str]| a.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        assert!(!crosses_boundary("/bin/bash", &args(&["-l"])));
        assert!(!crosses_boundary("fish", &[]));
        assert!(!crosses_boundary("/usr/bin/env", &args(&["FOO=1", "zsh"])));
        assert!(crosses_boundary("/usr/bin/ssh", &args(&["host"])));
        assert!(crosses_boundary("distrobox", &args(&["enter", "box"])));
        assert!(crosses_boundary("sudo", &args(&["-i"])));
        assert!(crosses_boundary(
            "/usr/bin/env",
            &args(&["-i", "X=1", "toolbox", "enter"])
        ));
        assert!(crosses_boundary(
            "nice",
            &args(&["-n", "5", "env", "ssh", "h"])
        ));
        assert!(crosses_boundary("C:\\Windows\\System32\\wsl.exe", &[]));
    }

    #[test]
    fn token_shape() {
        assert!(is_valid_token(&new_token()));
        assert_eq!(new_token().len(), 64);
        assert!(is_valid_token(SPEC_TOKEN));
        assert!(!is_valid_token("short"));
        assert!(!is_valid_token("has a space in it, which is not ok"));
    }

    /// The tracker end to end against this test process itself, which is a
    /// live pid (in whatever session the test runs in).
    #[test]
    fn tracker_records_replaces_and_clears() {
        let pid = std::process::id();
        let now = unix_now();
        let mut tracker = ResumeTracker::new(SPEC_TOKEN.to_string());
        let report = |cmd: &ResumeCommand, time| {
            payload(&encode_sequence(pid, time, Report::Resume(cmd), SPEC_TOKEN).unwrap())
                .to_string()
        };
        let vim = cmd(&["vim"], Some("/tmp"));
        tracker.handle_payload(&report(&vim, now), now);
        assert_eq!(tracker.current(Instant::now()), Some(record(&vim)));

        // A report earlier than the last accepted one is ignored; one in the
        // same second (the spec's own example does that) or later replaces.
        let htop = cmd(&["htop"], Some("/"));
        tracker.handle_payload(&report(&htop, now - 1), now);
        assert_eq!(tracker.current(Instant::now()), Some(record(&vim)));
        tracker.handle_payload(&report(&htop, now), now);
        assert_eq!(tracker.current(Instant::now()), Some(record(&htop)));
        let top = cmd(&["top"], Some("/"));
        tracker.handle_payload(&report(&top, now + 1), now);
        assert_eq!(tracker.current(Instant::now()), Some(record(&top)));

        // A well-signed report that breaks a rule drops the owner's record.
        let body = format!("pid={pid}:time={}:argv=!!", now + 2);
        tracker.handle_payload(&signed(&body), now);
        assert_eq!(tracker.current(Instant::now()), None);

        let vim = cmd(&["vim"], None);
        tracker.handle_payload(&report(&vim, now + 3), now);
        // No cwd key: the owner's own working directory, kept apart from it.
        assert_eq!(tracker.current(Instant::now()), Some(record(&vim)));
        let clear = encode_sequence(pid, now + 4, Report::Clear, SPEC_TOKEN).unwrap();
        tracker.handle_payload(payload(&clear), now);
        assert_eq!(tracker.current(Instant::now()), None);
    }

    #[test]
    fn tracker_adopts_a_resumed_programs_record_until_it_reports() {
        let pid = std::process::id();
        let now = unix_now();
        let mut tracker = ResumeTracker::new(SPEC_TOKEN.to_string());
        let resumed = record(&cmd(&["vim", "-S", "/tmp/s.vim"], Some("/tmp")));
        tracker.adopt(pid, resumed.clone());
        assert_eq!(tracker.current(Instant::now()), Some(resumed));
        // Its own report supersedes the adopted record.
        let own = cmd(&["vim"], Some("/"));
        let seq = encode_sequence(pid, now, Report::Resume(&own), SPEC_TOKEN).unwrap();
        tracker.handle_payload(payload(&seq), now);
        assert_eq!(tracker.current(Instant::now()), Some(record(&own)));
    }

    /// A child process that reports and exits: its record is kept for the
    /// grace after the exit is first seen (logout kills programs a moment
    /// before their terminal), and gone after it. Every step raises the
    /// change flag the editor saves on.
    #[cfg(unix)]
    #[test]
    fn tracker_keeps_an_exited_owner_for_the_grace_only() {
        let mut child = std::process::Command::new("sleep")
            .arg("600")
            .spawn()
            .unwrap();
        let pid = child.id();
        let unix = unix_now();
        let mut tracker = ResumeTracker::new(SPEC_TOKEN.to_string());
        let vim = cmd(&["vim"], Some("/tmp"));
        let seq = encode_sequence(pid, unix, Report::Resume(&vim), SPEC_TOKEN).unwrap();
        tracker.handle_payload(payload(&seq), unix);
        assert!(tracker.take_changed(), "an accepted report is a change");
        assert!(!tracker.take_changed());

        let t0 = Instant::now();
        tracker.observe_exits(t0);
        assert!(!tracker.take_changed(), "nothing happened");

        child.kill().unwrap();
        child.wait().unwrap();
        tracker.observe_exits(t0);
        assert!(tracker.take_changed(), "an owner seen exiting is a change");
        let expected = ResumeRecord {
            command: vim,
            owner_cwd: None,
        };
        assert_eq!(tracker.current(t0 + EXIT_GRACE), Some(expected));
        assert!(!tracker.take_changed());
        assert_eq!(
            tracker.current(t0 + EXIT_GRACE + std::time::Duration::from_millis(1)),
            None
        );
        assert!(tracker.take_changed(), "the record expiring is a change");
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn tracker_ignores_processes_outside_the_pane() {
        let pid = std::process::id();
        let now = unix_now();
        let mut tracker = ResumeTracker::new(SPEC_TOKEN.to_string());
        // A session leader this process does not belong to.
        tracker.set_session_leader(Some(u32::MAX - 1));
        let seq =
            encode_sequence(pid, now, Report::Resume(&cmd(&["vim"], None)), SPEC_TOKEN).unwrap();
        tracker.handle_payload(payload(&seq), now);
        assert_eq!(tracker.current(Instant::now()), None);
    }
}
