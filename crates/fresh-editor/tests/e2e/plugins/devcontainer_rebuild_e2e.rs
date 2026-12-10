//! Rebuilding a dev container, through the fake CLI
//! (`src/bin/fake_devcontainer.rs`), as a user does it: from the palette,
//! watching the build log, cancelling a build.
//!
//! "Rebuilding doesn't properly rebuild the image" (Windows users):
//!
//! - There was no rebuild that skips Docker's build cache, so a rebuild kept
//!   the layers (and base image) the first build got.
//! - On Windows the build log stayed empty until `devcontainer up` ended, so a
//!   rebuild of several minutes looked like nothing happening.
//! - On Windows, cancelling killed only the `cmd.exe` running npm's
//!   `devcontainer.cmd`: the build under it went on, and holding its output
//!   pipes, kept the cancelled `up` from ending; the next rebuild raced it.
//!
//! The last two hold only on Windows: these tests pass on Unix either way and
//! are the Windows CI's regression tests.

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use std::fs;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

fn set_up_workspace() -> (tempfile::TempDir, PathBuf) {
    fresh::i18n::set_locale("en");
    let temp = tempfile::tempdir().unwrap();
    let workspace = temp.path().canonicalize().unwrap();
    let dc = workspace.join(".devcontainer");
    fs::create_dir_all(&dc).unwrap();
    fs::write(
        dc.join("devcontainer.json"),
        r#"{ "name": "rebuild-e2e", "image": "mcr.microsoft.com/devcontainers/base:ubuntu" }"#,
    )
    .unwrap();
    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "devcontainer");
    (temp, workspace)
}

fn harness_for(workspace: &Path) -> EditorTestHarness {
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new()
            .with_working_dir(workspace.to_path_buf())
            .with_fake_devcontainer(),
    )
    .unwrap();
    harness.tick_and_render().unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Dev Container: rebuild-e2e"))
        .unwrap();
    harness
}

fn state_file(harness: &EditorTestHarness, name: &str) -> Option<String> {
    fs::read_to_string(harness.fake_devcontainer_state().unwrap().join(name)).ok()
}

/// The text of the newest build log under the workspace.
fn build_log(workspace: &Path) -> String {
    let dir = workspace.join(".fresh-cache").join("devcontainer-logs");
    let mut logs: Vec<PathBuf> = fs::read_dir(&dir)
        .map(|rd| rd.filter_map(|e| e.ok().map(|e| e.path())).collect())
        .unwrap_or_default();
    logs.retain(|p| p.extension().is_some_and(|e| e == "log"));
    logs.sort();
    logs.last()
        .and_then(|p| fs::read_to_string(p).ok())
        .unwrap_or_default()
}

/// Pump the editor until `done`, or panic with `what` after `limit`.
fn pump_until(
    harness: &mut EditorTestHarness,
    limit: Duration,
    what: &str,
    mut done: impl FnMut(&mut EditorTestHarness) -> bool,
) {
    let deadline = Instant::now() + limit;
    while !done(harness) {
        assert!(
            Instant::now() < deadline,
            "{what} (waited {limit:?})\nScreen:\n{}",
            harness.screen_to_string()
        );
        std::thread::sleep(Duration::from_millis(50));
        harness.tick_and_render().unwrap();
    }
}

/// Start an attach whose `up` hangs (`FAKE_DC_UP_HANG`), and wait until the
/// fake is hanging: it counts in `up_heartbeat` from then on.
fn start_hanging_attach(harness: &mut EditorTestHarness) {
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_HANG", "1");
    harness
        .run_palette_command("Dev Container: Attach")
        .unwrap();
    pump_until(
        harness,
        Duration::from_secs(60),
        "the fake `devcontainer up` never started hanging",
        |h| state_file(h, "up_heartbeat").is_some(),
    );
}

/// Stop the hanging fake if the test left it running (it failed), so a
/// failed run does not leave a process behind. Its pid is in `up_pid`.
struct StopHangingUp(PathBuf);

impl Drop for StopHangingUp {
    fn drop(&mut self) {
        let Ok(pid) = fs::read_to_string(self.0.join("up_pid")) else {
            return;
        };
        let pid = pid.trim();
        #[cfg(windows)]
        let _ = std::process::Command::new("taskkill")
            .args(["/T", "/F", "/PID", pid])
            .output();
        #[cfg(unix)]
        let _ = std::process::Command::new("kill")
            .args(["-9", pid])
            .output();
    }
}

/// An attach whose window is in the background when `up` starts: its build
/// log opens when the user comes back to the window (`inWindow`), by which
/// time the CLI has printed to it. It opens at its end, the newest line in
/// sight, where it follows what the CLI prints next; not at the line the
/// log's header ends on, which would be its end only had nothing come yet.
#[cfg(unix)]
#[test]
fn build_log_opened_late_opens_at_its_end() {
    let (_temp, workspace) = set_up_workspace();
    // The window is left once `initializeCommand` runs, and `up` starts once
    // it has been: `initializeCommand` waits for the test's word.
    let gate = workspace.join("gate");
    fs::create_dir_all(&gate).unwrap();
    fs::write(
        workspace.join(".devcontainer").join("devcontainer.json"),
        format!(
            r#"{{ "name": "rebuild-e2e", "image": "mcr.microsoft.com/devcontainers/base:ubuntu",
                 "initializeCommand": "touch '{g}/waiting'; while [ ! -e '{g}/go' ]; do sleep 0.05; done" }}"#,
            g = gate.display()
        ),
    )
    .unwrap();
    let mut harness = harness_for(&workspace);
    let _stop = StopHangingUp(harness.fake_devcontainer_state().unwrap().to_path_buf());
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_LINES", "80");
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_DELAY_MS", "1");
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_HANG_AFTER_LINES", "1");
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_HANG", "1");
    let home = harness.editor().active_window_id();
    harness
        .run_palette_command("Dev Container: Attach")
        .unwrap();
    harness
        .wait_until(|_| gate.join("waiting").exists())
        .unwrap();

    // Away in another window while `up` prints all it will.
    let elsewhere = tempfile::tempdir().unwrap();
    let editor = harness.editor_mut();
    let other = editor.create_window_at(elsewhere.path().to_path_buf(), "elsewhere".to_string());
    editor.set_active_window(other);
    fs::write(gate.join("go"), "").unwrap();
    harness
        .wait_until(|_| build_log(&workspace).contains("Hanging on purpose"))
        .unwrap();

    // Back: the log opens, at its end.
    harness.editor_mut().set_active_window(home);
    harness
        .wait_until(|h| {
            h.get_buffer_content()
                .is_some_and(|t| t.contains("Hanging on purpose"))
        })
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Hanging on purpose") && !screen.contains("$ devcontainer up"),
        "the build log must open at its end, its newest line in sight:\n{screen}"
    );
}

/// "Rebuild Without Cache" asks the CLI for a build without Docker's cache
/// (and so with the base image pulled again), replacing the container.
#[test]
fn rebuild_without_cache_asks_the_cli_not_to_use_the_build_cache() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = harness_for(&workspace);

    harness
        .run_palette_command("Dev Container: Rebuild Without Cache")
        .unwrap();
    pump_until(
        &mut harness,
        Duration::from_secs(60),
        "the rebuild never ran `devcontainer up`",
        |h| state_file(h, "up_history").is_some_and(|s| !s.is_empty()),
    );

    let ups = state_file(&harness, "up_history").unwrap();
    let args: Vec<&str> = ups.lines().last().unwrap().split('\t').collect();
    assert!(
        args.contains(&"--build-no-cache") && args.contains(&"--remove-existing-container"),
        "Rebuild Without Cache must run `up --remove-existing-container \
         --build-no-cache`; it ran `up` with {args:?}"
    );
}

/// The build log shows the CLI's progress while `up` runs, not only once it
/// ends: a long rebuild must not look like nothing is happening.
#[test]
fn build_log_shows_progress_while_up_runs() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = harness_for(&workspace);
    let _stop = StopHangingUp(harness.fake_devcontainer_state().unwrap().to_path_buf());

    start_hanging_attach(&mut harness);
    // `up` is running (hanging) now; what it printed is in the log already.
    pump_until(
        &mut harness,
        Duration::from_secs(30),
        &format!(
            "the build log did not show `up`'s progress while it ran. Log so \
             far: {:?}",
            build_log(&workspace)
        ),
        |_| build_log(&workspace).contains("Hanging on purpose"),
    );

    harness
        .run_palette_command("Dev Container: Cancel Startup")
        .unwrap();
}

/// Cancelling stops `up` together with what it started. On Windows `up`
/// runs as npm's `devcontainer.cmd` (a `cmd.exe` with Node under it), as
/// the shim below stands for.
#[test]
fn cancel_stops_up_and_what_it_started() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = harness_for(&workspace);
    let state = harness.fake_devcontainer_state().unwrap().to_path_buf();
    let _stop = StopHangingUp(state.clone());

    #[cfg(windows)]
    let _shim_dir = {
        // `devcontainer.cmd` ahead of the fake's `devcontainer.exe` on
        // `PATH`, running it as npm's shim runs Node.
        let bin = state.parent().unwrap().join("bin");
        let shim_dir = tempfile::tempdir().unwrap();
        fs::write(
            shim_dir.path().join("devcontainer.cmd"),
            format!("@\"{}\" %*\r\n", bin.join("devcontainer.exe").display()),
        )
        .unwrap();
        harness.fake_devcontainer_env().prepend_dir(shim_dir.path());
        shim_dir
    };

    start_hanging_attach(&mut harness);
    harness
        .run_palette_command("Dev Container: Cancel Startup")
        .unwrap();

    // Stopped: the count stays the same for a second (it rises every 50 ms
    // while the fake lives).
    let heartbeat = |h: &EditorTestHarness| state_file(h, "up_heartbeat").unwrap_or_default();
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        let before = heartbeat(&harness);
        for _ in 0..20 {
            std::thread::sleep(Duration::from_millis(50));
            harness.tick_and_render().unwrap();
        }
        let after = heartbeat(&harness);
        if before == after {
            break;
        }
        assert!(
            Instant::now() < deadline,
            "the cancelled `devcontainer up` is still running 30s after \
             Cancel Startup (its heartbeat went {before} -> {after})"
        );
    }
}

/// Discord report: the build log does not follow the output. It is opened
/// while `up` runs and grows as the CLI prints, but the view stays where it
/// was (the top), so a build longer than the split shows its first lines
/// only and the user has to scroll to see progress. There is no toggle to
/// follow the end either.
#[test]
fn build_log_follows_the_end_as_up_prints() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = harness_for(&workspace);
    let _stop = StopHangingUp(harness.fake_devcontainer_state().unwrap().to_path_buf());

    // Far more lines than the log's split shows, then hang (so the build
    // log stays up, as in a long real build).
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_LINES", "80");
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_DELAY_MS", "10");
    harness
        .fake_devcontainer_env()
        .set_env("FAKE_DC_UP_HANG_AFTER_LINES", "1");
    start_hanging_attach(&mut harness);
    pump_until(
        &mut harness,
        Duration::from_secs(30),
        "the fake never printed its last line to the build log",
        |_| build_log(&workspace).contains("Hanging on purpose"),
    );

    // The log buffer catches up with the file (auto-revert looks at it on
    // the editor's clock), and its view shows the newest line.
    harness.advance_time(Duration::from_millis(2100));
    harness
        .wait_until(|h| {
            h.get_buffer_content()
                .is_some_and(|t| t.contains("Hanging on purpose"))
        })
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Hanging on purpose"),
        "the build log must follow its newest line while `up` prints \
         (like `tail -f`); the view stayed put.\nScreen:\n{screen}"
    );

    harness
        .run_palette_command("Dev Container: Cancel Startup")
        .unwrap();
}
