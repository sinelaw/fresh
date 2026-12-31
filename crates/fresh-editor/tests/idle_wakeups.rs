//! Regression test for idle background wakeups in `fresh`.
//!
//! Previously, an idle `fresh` process generated ~128 wakeups/sec with a single
//! workspace (~840 wakeups/sec with 15 workspaces) due to tight `thread::sleep`
//! polling loops in `workspace_server::host::{lsp,workspace,process}` and
//! `session_daemon::local_control`.

#[cfg(target_os = "macos")]
mod macos_idle_wakeups {
    use std::io::Read;
    use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
    use std::process::{Command, Stdio};
    use std::time::{Duration, Instant};

    const RUSAGE_INFO_V6: libc::c_int = 6;

    // Raw buffer large enough for `struct rusage_info_v6` (464 bytes on macOS
    // arm64/x86_64; 60 u64s = 480 bytes provides headroom).
    #[derive(Clone, Copy)]
    struct RUsageSample {
        user_ticks: u64,
        sys_ticks: u64,
        pkg_idle_wkups: u64,
        interrupt_wkups: u64,
        energy_nj: u64,
    }

    extern "C" {
        fn proc_pid_rusage(
            pid: libc::c_int,
            flavor: libc::c_int,
            buffer: *mut libc::c_void,
        ) -> libc::c_int;
    }

    fn sample_rusage(pid: u32) -> RUsageSample {
        let mut buf = [0u64; 60];
        // SAFETY: `buf` is 480 bytes, exceeding `sizeof(rusage_info_v6)`.
        let rc =
            unsafe { proc_pid_rusage(pid as libc::c_int, RUSAGE_INFO_V6, buf.as_mut_ptr().cast()) };
        assert_eq!(rc, 0, "proc_pid_rusage failed for pid {pid}");
        RUsageSample {
            user_ticks: buf[2],
            sys_ticks: buf[3],
            pkg_idle_wkups: buf[4],
            interrupt_wkups: buf[5],
            energy_nj: buf[42],
        }
    }

    fn open_pty() -> (OwnedFd, OwnedFd) {
        let mut master: libc::c_int = -1;
        let mut slave: libc::c_int = -1;
        // SAFETY: `openpty` initializes `master` and `slave` on success.
        let rc = unsafe {
            libc::openpty(
                &mut master,
                &mut slave,
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                std::ptr::null_mut(),
            )
        };
        assert_eq!(rc, 0, "openpty failed");
        // SAFETY: `master` and `slave` are newly opened valid fds.
        unsafe { (OwnedFd::from_raw_fd(master), OwnedFd::from_raw_fd(slave)) }
    }

    fn dup_fd(fd: libc::c_int) -> libc::c_int {
        // SAFETY: `fd` is a valid open file descriptor.
        let duped = unsafe { libc::dup(fd) };
        assert!(duped >= 0, "dup({fd}) failed");
        duped
    }

    struct ChildGuard(std::process::Child);

    impl Drop for ChildGuard {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }

    fn drain_pty_for(master: &OwnedFd, duration: Duration) {
        let mut file = unsafe { std::fs::File::from_raw_fd(dup_fd(master.as_raw_fd())) };
        let flags = unsafe { libc::fcntl(file.as_raw_fd(), libc::F_GETFL) };
        unsafe { libc::fcntl(file.as_raw_fd(), libc::F_SETFL, flags | libc::O_NONBLOCK) };
        let mut buf = [0u8; 8192];
        let deadline = Instant::now() + duration;
        while Instant::now() < deadline {
            let remaining = deadline.saturating_duration_since(Instant::now());
            let mut pfd = libc::pollfd {
                fd: file.as_raw_fd(),
                events: libc::POLLIN,
                revents: 0,
            };
            let ms = remaining.as_millis().min(50) as libc::c_int;
            unsafe { libc::poll(&mut pfd, 1, ms) };
            let _ = file.read(&mut buf);
        }
    }

    #[test]
    fn idle_fresh_stays_below_wakeup_budget() {
        let td = tempfile::TempDir::new().unwrap();
        let home = td.path().join("home");
        let work = td.path().join("work");
        std::fs::create_dir_all(&home).unwrap();
        std::fs::create_dir_all(&work).unwrap();
        let file = work.join("hello.rs");
        std::fs::write(&file, "fn main() {}\n").unwrap();

        let (master, slave) = open_pty();
        let slave_in = unsafe { Stdio::from_raw_fd(dup_fd(slave.as_raw_fd())) };
        let slave_out = unsafe { Stdio::from_raw_fd(dup_fd(slave.as_raw_fd())) };
        let slave_err = unsafe { Stdio::from_raw_fd(dup_fd(slave.as_raw_fd())) };

        let mut child = ChildGuard(
            Command::new(env!("CARGO_BIN_EXE_fresh"))
                .arg(&file)
                .current_dir(&work)
                .env("HOME", &home)
                .env("XDG_CONFIG_HOME", td.path().join("cfg"))
                .env("XDG_DATA_HOME", td.path().join("data"))
                .env("XDG_STATE_HOME", td.path().join("state"))
                .env("TERM", "xterm-256color")
                .env_remove("FRESH_SESSION")
                .stdin(slave_in)
                .stdout(slave_out)
                .stderr(slave_err)
                .spawn()
                .expect("failed to spawn fresh"),
        );
        drop(slave);

        // Let startup settle before sampling.
        drain_pty_for(&master, Duration::from_secs(3));
        assert!(
            child.0.try_wait().unwrap().is_none(),
            "fresh exited prematurely during startup settle"
        );

        let before = sample_rusage(child.0.id());
        let t0 = Instant::now();
        drain_pty_for(&master, Duration::from_secs(5));
        let elapsed = t0.elapsed().as_secs_f64();
        assert!(
            child.0.try_wait().unwrap().is_none(),
            "fresh exited prematurely during idle sampling"
        );
        let after = sample_rusage(child.0.id());

        drop(child);

        let int_wkups = after.interrupt_wkups.saturating_sub(before.interrupt_wkups);
        let pkg_wkups = after.pkg_idle_wkups.saturating_sub(before.pkg_idle_wkups);
        let energy_mj = after.energy_nj.saturating_sub(before.energy_nj) as f64 / 1e6;
        let wkups_per_sec = int_wkups as f64 / elapsed;

        eprintln!(
            "idle fresh (1 workspace, {elapsed:.2}s): interrupt_wkups={int_wkups} ({wkups_per_sec:.1}/s), \
             pkg_idle_wkups={pkg_wkups}, energy={energy_mj:.2} mJ ({:.2} mW), cpu_ticks={}",
            energy_mj / elapsed,
            (after.user_ticks - before.user_ticks) + (after.sys_ticks - before.sys_ticks),
        );

        // Before this fix, a single idle workspace generated ~120 wakeups/sec
        // (50 Hz LSP pump + 50 Hz local_control + 20 Hz main loop + 8 Hz host).
        // With background pollers parked and adaptive 500 ms idle backoff, it stays ~10/sec.
        assert!(
            wkups_per_sec < 35.0,
            "idle wakeup rate regressed: {wkups_per_sec:.1}/s (expected < 35/s)"
        );
    }
}
