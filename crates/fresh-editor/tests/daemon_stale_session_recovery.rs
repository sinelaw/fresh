//! A daemon killed without cleaning up (`SIGKILL`, or `SIGTERM`, whose exit
//! path leaves its sockets behind) must not lock its session up: the next
//! `fresh -a` used to take the leftover pid file for a live server whenever
//! that pid still answered `kill(pid, 0)` — a zombie not yet reaped, a pid
//! reused by another process, or the daemon itself in the seconds it takes
//! to exit — skip starting a new one, and fail on the socket nobody was
//! listening on with "Connection refused" and a backtrace.
//!
//! The killed daemon is staged by hand, so the state is exact rather than
//! raced for: socket files nothing listens on, a pid file naming a process
//! that is alive but is not a daemon, and — for the daemon still on its way
//! out — the session's lock held by this test, as a dying daemon holds it
//! until its last moment.
//!
//! Linux-gated like the other binary-driving tests: `XDG_*` isolation of the
//! socket tree works there.
#![cfg(target_os = "linux")]

use crate::common::pty::{pty_available, spawn_on_pty, ChildStdin, PtyChild};
use std::path::{Path, PathBuf};
use std::process::{Child, Command};
use std::time::Duration;
use fresh::model::filesystem::Canonical;

const SESSION: &str = "stale";

struct Sandbox {
    _dir: tempfile::TempDir,
    home: PathBuf,
}

impl Sandbox {
    fn new() -> Self {
        let dir = tempfile::tempdir().unwrap();
        let home = dir.path().canonical().unwrap();
        std::fs::create_dir_all(home.join("project")).unwrap();
        std::fs::create_dir_all(Self::socket_dir_of(&home)).unwrap();
        Self { _dir: dir, home }
    }

    fn socket_dir_of(home: &Path) -> PathBuf {
        home.join("run").join("fresh")
    }

    fn file(&self, suffix: &str) -> PathBuf {
        Self::socket_dir_of(&self.home).join(format!("{SESSION}.{suffix}"))
    }

    /// What a killed daemon leaves: both sockets, with nothing listening on
    /// them, and its pid file — naming `pid`.
    fn leave_dead_daemon(&self, pid: u32) {
        for suffix in ["data.sock", "ctrl.sock"] {
            // Bound and dropped: the file stays, the listener is gone, so a
            // connect is refused exactly as after a kill.
            drop(std::os::unix::net::UnixListener::bind(self.file(suffix)).unwrap());
        }
        std::fs::write(self.file("pid"), pid.to_string()).unwrap();
    }

    /// The session's lock, held as a live daemon holds it.
    fn hold_lock(&self) -> std::fs::File {
        let lock = std::fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(self.file("lock"))
            .unwrap();
        lock.try_lock().unwrap();
        lock
    }

    fn attach(&self) -> PtyChild {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_fresh"));
        cmd.current_dir(self.home.join("project"))
            .env("HOME", &self.home)
            .env("TMPDIR", &self.home)
            .env("XDG_CONFIG_HOME", self.home.join("config"))
            .env("XDG_DATA_HOME", self.home.join("data"))
            .env("XDG_STATE_HOME", self.home.join("state"))
            .env("XDG_CACHE_HOME", self.home.join("cache"))
            .env("XDG_RUNTIME_DIR", self.home.join("run"))
            .env("TERM", "xterm-256color")
            .env("LANG", "C.UTF-8")
            .env_remove("LC_ALL")
            .env_remove("FRESH_SESSION")
            .env_remove("FRESH_BIN")
            .args(["--no-plugins", "-a", SESSION]);
        spawn_on_pty(cmd, ChildStdin::Terminal, 100, 30).expect("spawn fresh")
    }

    /// Wait for the attached editor's status bar, then return the pid of
    /// the daemon now serving the session.
    fn wait_for_editor(&self, client: &mut PtyChild) -> Result<u32, String> {
        client.wait_for_cells_within(Duration::from_secs(60), |screen| {
            screen.contents().contains("Ln 1, Col 1")
        })?;
        std::fs::read_to_string(self.file("pid"))
            .map_err(|e| e.to_string())?
            .trim()
            .parse()
            .map_err(|e| format!("{e}"))
    }
}

impl Drop for Sandbox {
    /// The daemon a client started outlives the client: stop it.
    fn drop(&mut self) {
        if let Ok(pid) = std::fs::read_to_string(self.file("pid")) {
            if let Ok(pid) = pid.trim().parse::<i32>() {
                let cmdline = std::fs::read(format!("/proc/{pid}/cmdline")).unwrap_or_default();
                if String::from_utf8_lossy(&cmdline).contains("--server") {
                    unsafe { libc::kill(pid, libc::SIGKILL) };
                }
            }
        }
    }
}

/// A process that is alive and is not a daemon: what the pid file of a
/// killed daemon names once its pid is reused (or while it is a zombie).
fn bystander() -> Child {
    Command::new("sleep").arg("60").spawn().unwrap()
}

#[test]
fn a_client_replaces_a_killed_daemon_whose_pid_is_still_taken() {
    if !pty_available() {
        eprintln!("Skipping: no PTY available in this environment");
        return;
    }
    let sandbox = Sandbox::new();
    let mut other = bystander();
    sandbox.leave_dead_daemon(other.id());

    let mut client = sandbox.attach();
    let attached = sandbox.wait_for_editor(&mut client);
    let screen = client.screen();
    client.kill();
    let _ = other.kill();
    let _ = other.wait();

    let pid = attached.unwrap_or_else(|e| panic!("no editor after a killed daemon: {e}"));
    assert_ne!(pid, other.id(), "a new daemon serves the session:\n{screen}");
    assert!(!screen.contains("Connection refused"), "{screen}");
}

#[test]
fn a_client_waits_for_a_daemon_on_its_way_out() {
    if !pty_available() {
        eprintln!("Skipping: no PTY available in this environment");
        return;
    }
    let sandbox = Sandbox::new();
    let mut dying = bystander();
    sandbox.leave_dead_daemon(dying.id());
    let lock = sandbox.hold_lock();

    let mut client = sandbox.attach();
    // The daemon finishes exiting a moment after the client arrived.
    std::thread::sleep(Duration::from_millis(1500));
    drop(lock);
    let _ = dying.kill();
    let _ = dying.wait();

    let attached = sandbox.wait_for_editor(&mut client);
    let screen = client.screen();
    client.kill();

    let pid = attached.unwrap_or_else(|e| panic!("no editor after the daemon exited: {e}"));
    assert_ne!(pid, dying.id(), "a new daemon serves the session:\n{screen}");
}

/// A daemon that keeps its session (holds the lock) but answers nobody is
/// not the client's to replace: it gives up with a message, and leaves the
/// session's files alone.
#[test]
fn a_client_leaves_a_wedged_daemons_session_alone() {
    if !pty_available() {
        eprintln!("Skipping: no PTY available in this environment");
        return;
    }
    let sandbox = Sandbox::new();
    let mut wedged = bystander();
    sandbox.leave_dead_daemon(wedged.id());
    let _lock = sandbox.hold_lock();

    let mut client = sandbox.attach();
    let reported = client.wait_for_cells_within(Duration::from_secs(60), |screen| {
        screen.contents().contains("not accepting connections")
    });
    let screen = client.screen();
    client.kill();
    let _ = wedged.kill();
    let _ = wedged.wait();

    assert!(reported.is_ok(), "the client never gave up:\n{screen}");
    for suffix in ["data.sock", "ctrl.sock", "pid"] {
        assert!(
            sandbox.file(suffix).exists(),
            "{suffix} of a session still owned was removed"
        );
    }
}
