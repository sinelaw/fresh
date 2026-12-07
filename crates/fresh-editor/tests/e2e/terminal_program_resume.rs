//! Fresh as an OSC 7577 terminal: a program in one of its terminals reports
//! how to resume it, and a restored workspace runs it in place of the shell.
//!
//! The "program" is a shell script that signs its report with the terminal's
//! `OSC7577_TOKEN`. The terminal's shell is a wrapper that prints
//! `SHELL-START-<n>`, so a shell coming back is visible. Linux-only; needs a
//! PTY, `base64` and `sha256sum`.
#![cfg(target_os = "linux")]

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, TerminalShellConfig};
use fresh::config_io::DirectoryContext;
use fresh::model::filesystem::Canonical;
use portable_pty::{native_pty_system, PtySize};
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// Root is fine: the harness sets `terminal.resume_programs_as_root`.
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

struct Fixture {
    _temp: TempDir,
    root: PathBuf,
    project: PathBuf,
    /// Not the project, so the restored directory proves `cwd` was used.
    elsewhere: PathBuf,
    dir_context: DirectoryContext,
}

impl Fixture {
    fn new() -> Self {
        let temp = TempDir::new().unwrap();
        let root = temp.path().canonical().unwrap();
        let project = root.join("project");
        let elsewhere = root.join("elsewhere");
        std::fs::create_dir(&project).unwrap();
        std::fs::create_dir(&elsewhere).unwrap();
        let dir_context = DirectoryContext::for_testing(&root);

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

        // Reports `<$2> resumed.sh` in `elsewhere`, signed with `$1`, then
        // stays alive (a record dies with its owner) until it reads a line.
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

    fn report_and_quit(&self, token: &str, program: &str) {
        let mut harness = self.report(token, program);
        harness.shutdown(true).unwrap();
    }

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
        // The report precedes this line in the output.
        harness.wait_for_screen_contains("REPORTED-42").unwrap();
        harness
    }

    /// Runs the editor's once-a-second record check.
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

fn resumed_marker(dir: &Path, run: u32) -> String {
    format!("RESUMED-AT:{}:RUN-{run}", dir.display())
}

/// Whichever shows first: the resumed program or a new shell.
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
        // The resumed program never reports, but it owns the record now.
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

    // The quit is saved at once: an editor killed now (dropped without
    // `shutdown`) comes back with the shell, not the program.
    drop(harness);
    let mut harness = fx.harness(true);
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    let resumed = resumed_marker(&fx.elsewhere, 3);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains(&resumed) || s.contains("SHELL-START-3")
        })
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains(&resumed),
        "a program quit after being resumed must not come back.\nScreen:\n{screen}"
    );
}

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

/// E.g. uninstalled: the terminal must come back as the shell, not vanish.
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

/// Records are saved when reported, not only at quit.
#[test]
fn a_reported_program_survives_the_editor_being_killed() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    {
        let mut harness = fx.report("\"$OSC7577_TOKEN\"", "/bin/sh");
        Fixture::poll_records(&mut harness);
        // Dropped without `shutdown`: nothing is saved at exit.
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

/// The exit grace is a couple of seconds, not forever.
#[test]
fn a_program_quit_before_the_editor_is_not_resumed() {
    if !can_run() {
        return;
    }
    let fx = Fixture::new();
    {
        let mut harness = fx.report("\"$OSC7577_TOKEN\"", "/bin/sh");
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

/// Asserted for whichever user runs the test.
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
