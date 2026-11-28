//! Fresh as an OSC 7577 ("Program Resume") terminal: a program running in
//! one of its terminals reports how to resume it, and when the workspace is
//! restored that terminal comes back running the program instead of a bare
//! shell — in the directory it reported — and returns to the shell once the
//! program quits.
//!
//! The "program" is a shell script that does what the protocol asks of a real
//! one (`nvim`, `lazygit`): it signs `pid=…:time=…:argv=…:cwd=…` with the
//! `OSC7577_TOKEN` its terminal handed it, writes the sequence, and keeps
//! running. A report signed with any other token must be ignored, so a program
//! that merely *prints* such a sequence (a `cat` of a log, a remote host) can
//! never plant a command.
//!
//! The terminal's shell is a wrapper that counts its starts on screen
//! (`SHELL-START-<n>`), so a restored terminal that came back as a shell, and
//! the shell returning after the resumed program, are both visible. Linux-only
//! and skipped without a PTY, like the other terminal-restore tests; the
//! scripts need `base64` and `sha256sum` (coreutils).
#![cfg(target_os = "linux")]

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, TerminalShellConfig};
use fresh::config_io::DirectoryContext;
use portable_pty::{native_pty_system, PtySize};
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// Whether these tests can run here: they need a PTY. Root is fine — the
/// harness opts in with `terminal.resume_programs_as_root`, so a CI that runs
/// as root runs them rather than skipping.
fn can_run() -> bool {
    if !pty_available() {
        eprintln!("Skipping terminal-program-resume test: PTY not available");
        return false;
    }
    true
}

fn running_as_root() -> bool {
    // SAFETY: `geteuid` has no preconditions and cannot fail.
    unsafe { libc::geteuid() == 0 }
}

fn pty_available() -> bool {
    native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok()
}

/// The test's directories and scripts.
struct Fixture {
    _temp: TempDir,
    root: PathBuf,
    project: PathBuf,
    /// Where the reported program asks to run — not the project, so the
    /// restored terminal's directory proves the report's `cwd` was used.
    elsewhere: PathBuf,
    dir_context: DirectoryContext,
}

impl Fixture {
    fn new() -> Self {
        let temp = TempDir::new().unwrap();
        let root = temp.path().canonicalize().unwrap();
        let project = root.join("project");
        let elsewhere = root.join("elsewhere");
        std::fs::create_dir(&project).unwrap();
        std::fs::create_dir(&elsewhere).unwrap();
        let dir_context = DirectoryContext::for_testing(&root);

        // The terminal's shell: count the start, show it, become `/bin/sh`.
        std::fs::write(
            root.join("shell.sh"),
            format!(
                "n=$(cat '{count}' 2>/dev/null || echo 0)\n\
                 n=$((n+1))\n\
                 echo $n > '{count}'\n\
                 echo SHELL-START-$n\n\
                 exec /bin/sh\n",
                count = root.join("shell-starts").display()
            ),
        )
        .unwrap();

        // The program a restore should bring back, numbering its runs like
        // the shell does: `RESUMED-AT:<dir>:RUN-<n>`.
        std::fs::write(
            root.join("resumed.sh"),
            format!(
                "n=$(cat '{count}' 2>/dev/null || echo 0)\n\
                 n=$((n+1))\n\
                 echo $n > '{count}'\n\
                 echo \"RESUMED-AT:$(pwd):RUN-$n\"\n\
                 read line\n",
                count = root.join("resumed-runs").display()
            ),
        )
        .unwrap();

        // A program that reports `<$2> resumed.sh` in `elsewhere`, signed
        // with `$1`, then runs until it reads a line — a record whose owner
        // has exited is dropped (after a short grace), so it has to be alive
        // when the workspace is saved.
        std::fs::write(
            root.join("report.sh"),
            format!(
                "b() {{ printf '%s' \"$1\" | base64 | tr -d '\\n'; }}\n\
                 body=\"pid=$$:time=$(date +%s):argv=$(b \"$2\"),$(b '{resumed}'):cwd=$(b '{cwd}')\"\n\
                 mac=$(printf '%s:%s' \"$body\" \"$1\" | sha256sum | cut -c1-64)\n\
                 printf '\\033]7577;%s:mac=%s\\033\\\\' \"$body\" \"$mac\"\n\
                 echo REPORTED-$((40+2))\n\
                 read line\n",
                resumed = root.join("resumed.sh").display(),
                cwd = elsewhere.display(),
            ),
        )
        .unwrap();

        Self {
            _temp: temp,
            root,
            project,
            elsewhere,
            dir_context,
        }
    }

    fn harness(&self, resume_programs: bool) -> EditorTestHarness {
        self.harness_with(resume_programs, true)
    }

    fn harness_with(&self, resume_programs: bool, as_root: bool) -> EditorTestHarness {
        let mut config = Config::default();
        config.editor.hot_exit = true;
        config.terminal.resume_programs = resume_programs;
        config.terminal.resume_programs_as_root = as_root;
        config.terminal.shell = Some(TerminalShellConfig {
            command: "/bin/sh".to_string(),
            args: vec![self.root.join("shell.sh").display().to_string()],
        });
        EditorTestHarness::create(
            200,
            30,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(self.project.clone())
                .with_shared_dir_context(self.dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap()
    }

    /// Session 1: open a terminal, run the reporting program with `token`
    /// (a shell expression) reporting `program` to run `resumed.sh`, and quit
    /// while it is still running.
    fn report_and_quit(&self, token: &str, program: &str) {
        let mut harness = self.report(token, program);
        harness.shutdown(true).unwrap();
    }

    /// Session 1 up to the report: the reporting program is running in the
    /// terminal, and the editor is handed back still open.
    fn report(&self, token: &str, program: &str) -> EditorTestHarness {
        let mut harness = self.harness(true);
        harness.startup(true, &[]).unwrap();
        harness.editor_mut().open_terminal();
        harness.render().unwrap();
        harness.wait_for_screen_contains("SHELL-START-1").unwrap();
        run_in_terminal(
            &mut harness,
            &format!(
                "sh '{}' {token} {program}",
                self.root.join("report.sh").display()
            ),
        );
        // The report precedes this line in the program's output, so the
        // terminal has taken it by the time the line shows.
        harness.wait_for_screen_contains("REPORTED-42").unwrap();
        harness
    }

    /// The editor's periodic check of its terminals' resume records, run
    /// once (it runs at most once a second of editor time).
    fn poll_records(harness: &mut EditorTestHarness) {
        harness.advance_time(std::time::Duration::from_millis(1100));
        harness.tick_and_render().unwrap();
    }
}

fn run_in_terminal(harness: &mut EditorTestHarness, line: &str) {
    harness.type_text(line).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
}

/// What the resumed program prints on its `run`-th start.
fn resumed_marker(dir: &Path, run: u32) -> String {
    format!("RESUMED-AT:{}:RUN-{run}", dir.display())
}

/// Wait for whichever of the two restore outcomes shows first: the resumed
/// program, or a fresh shell in its place.
fn wait_for_restore(harness: &mut EditorTestHarness, resumed: &str) -> String {
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains(resumed) || s.contains("SHELL-START-2")
        })
        .unwrap_or_else(|e| {
            panic!(
                "the restored terminal ran neither the program nor the shell: {e}\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
    harness.screen_to_string()
}

/// The protocol's purpose, end to end: the reported program comes back, in
/// its directory, and when it quits the terminal is its shell again.
#[test]
fn a_reported_program_is_resumed_and_the_shell_returns_after_it() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    fx.report_and_quit("\"$OSC7577_TOKEN\"", "/bin/sh");

    // Session 2: the program comes back, in its directory.
    let resumed = resumed_marker(&fx.elsewhere, 1);
    {
        let mut harness = fx.harness(true);
        harness.startup(true, &[]).unwrap();
        harness.render().unwrap();
        let screen = wait_for_restore(&mut harness, &resumed);
        assert!(
            screen.contains(&resumed),
            "the restored terminal should run the program its last program reported \
             (in {}), not a bare shell.\nScreen:\n{screen}",
            fx.elsewhere.display()
        );
        // Quit the editor while the resumed program still runs. It never
        // reports for itself, but the record it was resumed from is now its
        // own, so the next restore brings it back again.
        harness.shutdown(true).unwrap();
    }

    // Session 3: back once more, as its second run.
    let resumed = resumed_marker(&fx.elsewhere, 2);
    let mut harness = fx.harness(true);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let screen = wait_for_restore(&mut harness, &resumed);
    assert!(
        screen.contains(&resumed),
        "a resumed program keeps its record across another restart.\nScreen:\n{screen}"
    );

    // Quit the resumed program: the shell it replaced comes back.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_screen_contains("SHELL-START-2").unwrap();
    run_in_terminal(&mut harness, "echo BACK$((1+2))");
    harness.wait_for_screen_contains("BACK3").unwrap();
}

/// A report signed with anything but the terminal's own token is ignored, so
/// the terminal comes back as the shell it was.
#[test]
fn a_report_with_the_wrong_token_is_ignored() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    fx.report_and_quit("not-the-token-this-terminal-gave", "/bin/sh");

    let mut harness = fx.harness(true);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let resumed = resumed_marker(&fx.elsewhere, 1);
    let screen = wait_for_restore(&mut harness, &resumed);
    assert!(
        !screen.contains(&resumed),
        "a forged report must not decide what a restored terminal runs.\nScreen:\n{screen}"
    );
}

/// `terminal.resume_programs` off: the report is kept but not acted on.
#[test]
fn resume_programs_off_restores_the_shell() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    fx.report_and_quit("\"$OSC7577_TOKEN\"", "/bin/sh");

    let mut harness = fx.harness(false);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let resumed = resumed_marker(&fx.elsewhere, 1);
    let screen = wait_for_restore(&mut harness, &resumed);
    assert!(
        !screen.contains(&resumed),
        "with terminal.resume_programs off the shell should come back.\nScreen:\n{screen}"
    );
}

/// A reported program that can't be started any more (uninstalled, or only
/// on a `PATH` the shell's startup files set) leaves the terminal as the
/// shell it was — not missing from the restored workspace.
#[test]
fn a_program_that_cannot_start_leaves_the_shell() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    fx.report_and_quit("\"$OSC7577_TOKEN\"", "/nonexistent/program-resume-test");

    let mut harness = fx.harness(true);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    harness.wait_for_screen_contains("SHELL-START-2").unwrap();
    run_in_terminal(&mut harness, "echo BACK$((1+2))");
    harness.wait_for_screen_contains("BACK3").unwrap();
}

/// A killed editor has no chance to save at quit — logout, a reboot, a
/// crash. The record is saved when it is reported, so the program still
/// comes back.
#[test]
fn a_reported_program_survives_the_editor_being_killed() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    {
        let mut harness = fx.report("\"$OSC7577_TOKEN\"", "/bin/sh");
        Fixture::poll_records(&mut harness);
        // Dropped without `shutdown`: nothing is saved on the way out.
    }

    let mut harness = fx.harness(true);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let resumed = resumed_marker(&fx.elsewhere, 1);
    let screen = wait_for_restore(&mut harness, &resumed);
    assert!(
        screen.contains(&resumed),
        "a record saved as it was reported should survive a kill.\nScreen:\n{screen}"
    );
}

/// A program the user quit well before the editor did is not brought back:
/// the grace for an owner's exit is a second or two, not forever.
#[test]
fn a_program_quit_before_the_editor_is_not_resumed() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    {
        let mut harness = fx.report("\"$OSC7577_TOKEN\"", "/bin/sh");
        // End the reporting program, and see its shell take over.
        harness
            .send_key(KeyCode::Enter, KeyModifiers::NONE)
            .unwrap();
        run_in_terminal(&mut harness, "echo GONE$((1+1))");
        harness.wait_for_screen_contains("GONE2").unwrap();
        // The exit is noticed, then the grace runs out.
        Fixture::poll_records(&mut harness);
        harness.advance_time(std::time::Duration::from_secs(3));
        Fixture::poll_records(&mut harness);
        harness.shutdown(true).unwrap();
    }

    let mut harness = fx.harness(true);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let resumed = resumed_marker(&fx.elsewhere, 1);
    let screen = wait_for_restore(&mut harness, &resumed);
    assert!(
        !screen.contains(&resumed),
        "a program quit long before the editor must not come back.\nScreen:\n{screen}"
    );
}

/// As root the editor resumes only with `terminal.resume_programs_as_root`
/// on (a restore would run, as root, whatever a program asked for); as
/// anyone else that setting doesn't matter. Asserted for whichever user the
/// test runs as.
#[test]
fn resuming_as_root_needs_the_opt_in() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    fx.report_and_quit("\"$OSC7577_TOKEN\"", "/bin/sh");

    let mut harness = fx.harness_with(true, false);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let resumed = resumed_marker(&fx.elsewhere, 1);
    let screen = wait_for_restore(&mut harness, &resumed);
    if running_as_root() {
        assert!(
            !screen.contains(&resumed),
            "as root, without the opt-in, the shell comes back.\nScreen:\n{screen}"
        );
    } else {
        assert!(
            screen.contains(&resumed),
            "not root: the opt-in plays no part.\nScreen:\n{screen}"
        );
    }
}

/// `terminal.resume_programs` off: terminals take no part at all — no token
/// is handed out, so no program can report.
#[test]
fn resume_programs_off_gives_terminals_no_token() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    let mut harness = fx.harness(false);
    harness.startup(true, &[]).unwrap();
    harness.editor_mut().open_terminal();
    harness.render().unwrap();
    harness.wait_for_screen_contains("SHELL-START-1").unwrap();
    run_in_terminal(
        &mut harness,
        "[ -n \"$OSC7577_TOKEN\" ] && echo HAS$((1+1)) || echo NONE$((1+1))",
    );
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("HAS2") || s.contains("NONE2")
        })
        .unwrap();
    harness.assert_screen_contains("NONE2");
}
