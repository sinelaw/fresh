//! Stopping a process together with everything it started, on whichever host
//! it runs.
//!
//! Killing only the process a spawner started leaves its own children
//! running: `cargo build`'s compilers, a test runner's workers, a shell
//! script's pipeline. So each spawner starts its process as the leader of a
//! process group, and stopping it signals the whole group:
//!
//! - **Here** (local spawners): the child is made a group leader
//!   ([`lead_group`]) and the group is sent `SIGKILL` ([`kill_group`]).
//!   Windows has no process groups: there [`kill_group`] ends the process
//!   tree under the child (`taskkill /T /F`), which reaches what a `.cmd`
//!   shim's `cmd.exe` started (npm's `devcontainer.cmd` runs Node).
//! - **Through the remote agent** (one-shot spawns over SSH or into a pod):
//!   the agent starts each process in a session of its own and signals its
//!   group (`agent.py`, `stop_process`).
//! - **Through a client that does not carry signals** (`docker exec`, and the
//!   `ssh` / `kubectl exec` a language server runs under): the client's death
//!   does not stop the process on the other side. The process is run by a
//!   small `sh` there that records its pid in a file ([`HostGroup::wrap`]);
//!   `sshd` and the container runtime start every command as a session
//!   leader, so that pid names its group, and [`HostGroup::stop`] signals it
//!   through the same client.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::OnceLock;

/// Make the child of `cmd` lead a process group of its own, so
/// [`kill_group`] reaches everything it starts. A no-op off Unix.
pub(crate) fn lead_group(cmd: &mut tokio::process::Command) {
    #[cfg(unix)]
    cmd.process_group(0);
    #[cfg(not(unix))]
    let _ = cmd;
}

/// Send `SIGKILL` to the process group led by `pid`; on Windows, end the
/// process tree under `pid`. Returns whether it was sent (false when the
/// group or process is gone).
///
/// `pid` must be a child the caller has not reaped (a `Child` it holds):
/// then the id cannot have been reused for another process. On Windows this
/// waits for `taskkill`, tens of milliseconds.
pub(crate) fn kill_group(pid: u32) -> bool {
    #[cfg(windows)]
    {
        kill_tree(pid)
    }
    #[cfg(not(windows))]
    {
        signal_group(pid, "SIGKILL") == Ok(true)
    }
}

/// End the process `pid` and every process under it, by parent id, with
/// the system's own `taskkill` (by full path, not a `taskkill` on `PATH`).
/// It must run while `pid` is alive: once it has ended, what it started has
/// no living parent to be found under.
#[cfg(windows)]
fn kill_tree(pid: u32) -> bool {
    use std::os::windows::process::CommandExt;
    const CREATE_NO_WINDOW: u32 = 0x0800_0000;
    let system_root = std::env::var_os("SystemRoot").unwrap_or_else(|| r"C:\Windows".into());
    let taskkill = std::path::Path::new(&system_root)
        .join("System32")
        .join("taskkill.exe");
    std::process::Command::new(taskkill)
        .args(["/T", "/F", "/PID", &pid.to_string()])
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .creation_flags(CREATE_NO_WINDOW)
        .status()
        .is_ok_and(|s| s.success())
}

/// Send `signal` (`SIGTERM`, `SIGKILL`, `SIGINT` or `SIGHUP`) to the process
/// group led by `pid`: true when sent, false when the group is gone; an
/// error for another signal, or off Unix, where there are no groups.
pub(crate) fn signal_group(pid: u32, signal: &str) -> Result<bool, String> {
    #[cfg(unix)]
    {
        use nix::sys::signal::Signal;
        let sig = match signal {
            "SIGTERM" => Signal::SIGTERM,
            "SIGKILL" => Signal::SIGKILL,
            "SIGINT" => Signal::SIGINT,
            "SIGHUP" => Signal::SIGHUP,
            other => return Err(format!("not a signal that can be sent: {other}")),
        };
        let pid = i32::try_from(pid).map_err(|e| e.to_string())?;
        match nix::sys::signal::killpg(nix::unistd::Pid::from_raw(pid), sig) {
            Ok(()) => Ok(true),
            Err(nix::errno::Errno::ESRCH) => Ok(false),
            Err(e) => Err(format!("{signal} to group {pid}: {e}")),
        }
    }
    #[cfg(not(unix))]
    {
        let _ = pid;
        Err(format!("{signal}: this system has no process groups"))
    }
}

/// The `sh` script a wrapped process runs under on its host. `$0` is the
/// stem of its files there, `"$@"` the program and its arguments. The
/// script stays the program's parent (not `exec`), so it removes its pid
/// file when the program ends; a process stopped before it started exits
/// at once.
const WRAP_SCRIPT: &str = "echo $$ >\"$0.pid\"; \
if [ -e \"$0.kill\" ]; then rm -f \"$0.pid\" \"$0.kill\"; exit 143; fi; \
\"$@\"; s=$?; rm -f \"$0.pid\"; exit $s";

/// A process on another host, reached through a client that does not carry
/// signals to it, recorded there so it can be stopped with its group.
#[derive(Debug, Clone)]
pub struct HostGroup {
    /// The argv that stops it, run here.
    stop: Vec<String>,
}

impl HostGroup {
    /// A stem for the files of a process on its host, unique to this
    /// process of the editor.
    fn stem() -> String {
        static INSTANCE: OnceLock<String> = OnceLock::new();
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let instance = INSTANCE.get_or_init(|| {
            let nanos = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos())
                .unwrap_or(0);
            format!("{}-{nanos}", std::process::id())
        });
        let n = NEXT.fetch_add(1, Ordering::SeqCst);
        format!("/tmp/fresh-pg-{instance}-{n}")
    }

    /// Wrap `command` with `args` to record its process on the host: the
    /// `(command, args)` to run through the client instead. `stop_via` gives
    /// the argv that runs a `sh -c` script on the same host (`docker exec …
    /// sh -c <script>`, `ssh … 'exec sh -c <script>'`).
    pub(crate) fn wrap(
        command: &str,
        args: &[String],
        stop_via: impl FnOnce(&str) -> Vec<String>,
    ) -> (Self, (String, Vec<String>)) {
        let stem = Self::stem();
        let quoted = super::spawner::shell_quote(&stem);
        // `kill -s SIG -- -PGID`: the form every POSIX `sh` takes (dash
        // refuses `kill -KILL -- -PGID`).
        let stop = format!(
            "F={quoted}; touch \"$F.kill\"; \
             if [ -f \"$F.pid\" ]; then p=$(cat \"$F.pid\"); \
             kill -s KILL -- \"-$p\" 2>/dev/null || kill -s KILL \"$p\" 2>/dev/null; \
             rm -f \"$F.pid\" \"$F.kill\"; fi; true"
        );
        let mut wrapped = vec!["-c".to_string(), WRAP_SCRIPT.to_string(), stem];
        wrapped.push(command.to_string());
        wrapped.extend(args.iter().cloned());
        (
            Self {
                stop: stop_via(&stop),
            },
            ("sh".to_string(), wrapped),
        )
    }

    /// Send `SIGKILL` to the process's group on its host; one that has not
    /// started yet exits as soon as it does. Blocks until the host has run
    /// the signal.
    pub fn stop(&self) {
        let Some((program, args)) = self.stop.split_first() else {
            return;
        };
        let mut cmd = std::process::Command::new(program);
        cmd.args(args)
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null());
        if let Err(e) = cmd.status() {
            tracing::debug!("process group: could not run {program} to stop it: {e}");
        }
    }

    /// The argv [`Self::stop`] runs.
    #[cfg(test)]
    pub(crate) fn stop_argv(&self) -> &[String] {
        &self.stop
    }
}

/// What the tests of stopping processes look at: the processes running here.
#[cfg(all(test, target_os = "linux"))]
pub(crate) mod probe {
    use std::time::{Duration, Instant};

    /// Whether a process whose command line is `marker` is running (not a
    /// zombie).
    pub(crate) fn running(marker: &str) -> bool {
        std::fs::read_dir("/proc").unwrap().flatten().any(|e| {
            let line = std::fs::read(e.path().join("cmdline"))
                .map(|c| String::from_utf8_lossy(&c).replace('\0', " "))
                .unwrap_or_default();
            let zombie = std::fs::read_to_string(e.path().join("stat")).is_ok_and(|s| {
                s.rsplit(')')
                    .next()
                    .is_some_and(|t| t.trim_start().starts_with('Z'))
            });
            line.trim_end() == marker && !zombie
        })
    }

    /// Wait (up to 10 s) until `f` holds; whether it did.
    pub(crate) fn wait_until(mut f: impl FnMut() -> bool) -> bool {
        let end = Instant::now() + Duration::from_secs(10);
        while Instant::now() < end {
            if f() {
                return true;
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        false
    }
}

#[cfg(all(test, target_os = "linux"))]
mod tests {
    use super::probe::{running, wait_until};
    use super::*;

    /// `sh -c <script>` here, as a client to another host would run it
    /// there.
    fn here(script: &str) -> Vec<String> {
        vec!["sh".into(), "-c".into(), script.into()]
    }

    /// A wrapped program, started as a session leader the way `sshd` and the
    /// container runtime start it.
    fn start(program: &str, args: &[&str]) -> (HostGroup, std::process::Child) {
        let args: Vec<String> = args.iter().map(|a| a.to_string()).collect();
        let (group, (cmd, wrapped)) = HostGroup::wrap(program, &args, here);
        let mut c = std::process::Command::new("setsid");
        c.arg(cmd).args(wrapped);
        (group, c.spawn().unwrap())
    }

    #[test]
    fn stop_signals_the_whole_group_on_the_host() {
        let (group, mut child) = start("sh", &["-c", "sleep 7311 & sleep 7312; wait"]);
        assert!(wait_until(|| running("sleep 7311") && running("sleep 7312")));
        group.stop();
        assert!(wait_until(
            || !running("sleep 7311") && !running("sleep 7312")
        ));
        child.wait().unwrap();
    }

    #[test]
    fn a_program_ends_with_its_code_and_leaves_nothing_behind() {
        let (group, mut child) = start("sh", &["-c", "exit 3"]);
        assert_eq!(child.wait().unwrap().code(), Some(3));
        let script = &group.stop_argv()[2];
        let file = script
            .split('\'')
            .nth(1)
            .expect("the stop script names the stem");
        assert!(!std::path::Path::new(&format!("{file}.pid")).exists());
    }

    #[test]
    fn a_program_stopped_before_it_starts_never_runs() {
        let args = vec!["ran".to_string()];
        let (group, (cmd, wrapped)) = HostGroup::wrap("echo", &args, here);
        group.stop();
        let out = std::process::Command::new(cmd)
            .args(wrapped)
            .output()
            .unwrap();
        assert!(out.stdout.is_empty());
        assert_eq!(out.status.code(), Some(143));
    }

    #[test]
    fn kill_group_reaches_a_local_childs_children() {
        let mut cmd = tokio::process::Command::new("sh");
        cmd.args(["-c", "sleep 7321 & sleep 7322; wait"]);
        lead_group(&mut cmd);
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        rt.block_on(async {
            let mut child = cmd.spawn().unwrap();
            assert!(wait_until(|| running("sleep 7321") && running("sleep 7322")));
            assert!(kill_group(child.id().unwrap()));
            child.wait().await.unwrap();
        });
        assert!(wait_until(
            || !running("sleep 7321") && !running("sleep 7322")
        ));
    }
}
