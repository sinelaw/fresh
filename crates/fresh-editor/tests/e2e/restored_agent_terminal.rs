//! Regression test: an Orchestrator agent terminal survives a restart.
//!
//! Orchestrator sessions spawn their agent as an *ephemeral* terminal whose
//! spawn argv is recorded in `Window::terminal_commands` (see
//! `create_window_with_terminal`). Before the fix, workspace-save dropped every
//! ephemeral terminal, so a saved session held no terminal at all and came back
//! as a blank `[No Name]` pane on restore. The fix persists a command-carrying
//! ephemeral terminal and re-runs that command on restore.
//!
//! This test reproduces the round-trip at the window level: spawn an ephemeral
//! terminal with a recognizable command, save, restore in a fresh editor that
//! shares the same data dir, and assert the terminal comes back (a terminal
//! buffer, showing the command's marker) rather than a blank pane.
//!
//! Requires a working PTY (/dev/ptmx); skips when unavailable, like the other
//! terminal e2e tests.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use portable_pty::{native_pty_system, PtySize};
use tempfile::TempDir;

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

fn session_config() -> Config {
    let mut config = Config::default();
    config.editor.hot_exit = true;
    // Isolate the restored-terminal behaviour from the "new output re-enters
    // terminal mode" path so the assertions don't depend on shell timing.
    config.terminal.jump_to_end_on_output = false;
    config
}

/// Spawn an ephemeral, command-carrying terminal into `window` the way
/// `create_window_with_terminal` does: an ephemeral PTY plus a
/// `terminal_commands` entry marking it as a restorable *session* terminal.
fn spawn_agent_terminal(window: &mut fresh::app::window::Window, argv: &[&str]) {
    let argv: Vec<String> = argv.iter().map(|s| s.to_string()).collect();
    let (terminal_id, _buffer_id, _leaf) = window
        .create_plugin_terminal(fresh::app::PluginTerminalSpec {
            cwd: None,
            direction: None, // no split direction — seed/attach in the active split
            ratio: None,
            focus: true,       // the agent terminal is the seed
            persistent: false, // ephemeral — exactly the Orchestrator agent case
            local: false,
            command: Some(argv.clone()),
            title: None,
            env: std::collections::HashMap::new(),
        })
        .expect("agent terminal should spawn");
    // create_window_with_terminal records this marker; mirror it here so the
    // ephemeral terminal is recognised as a restorable session terminal.
    window.terminal_commands.insert(terminal_id, argv);
}

/// Like `spawn_agent_terminal`, but also records an agent-resume argv — the
/// way `create_window_with_terminal` does when the Orchestrator provisions a
/// resumable agent (launch with `--session-id`, resume with `--resume`).
fn spawn_resumable_agent_terminal(
    window: &mut fresh::app::window::Window,
    launch: &[&str],
    resume: &[&str],
) {
    let launch: Vec<String> = launch.iter().map(|s| s.to_string()).collect();
    let resume: Vec<String> = resume.iter().map(|s| s.to_string()).collect();
    let (terminal_id, _buffer_id, _leaf) = window
        .create_plugin_terminal(fresh::app::PluginTerminalSpec {
            cwd: None,
            direction: None,
            ratio: None,
            focus: true,
            persistent: false,
            local: false,
            command: Some(launch.clone()),
            title: None,
            env: std::collections::HashMap::new(),
        })
        .expect("agent terminal should spawn");
    window.terminal_commands.insert(terminal_id, launch);
    window.terminal_agent_resume.insert(
        terminal_id,
        fresh::workspace::AgentResume {
            argv: resume,
            requires: None,
            relaunch: None,
        },
    );
}

#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses a Unix shell command
fn test_orchestrator_agent_terminal_restores_after_restart() {
    if !pty_available() {
        eprintln!("Skipping agent-terminal restore test: PTY not available");
        return;
    }

    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // A long-lived command so the terminal is live (not exited) at save time.
    let argv = ["sh", "-c", "exec sleep 30"];

    // ---- Session 1: spawn the agent terminal, then save. ----
    {
        let mut harness = EditorTestHarness::create(
            120,
            30,
            HarnessOptions::new()
                .with_config(session_config())
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();
        harness.editor_mut().set_session_mode(true);

        spawn_agent_terminal(harness.editor_mut().active_window_mut(), &argv);
        harness.render().unwrap();
        // The spawned agent terminal is the active buffer in this session.
        let active = harness.editor().active_buffer_id();
        assert!(
            harness.editor().active_window().is_terminal_buffer(active),
            "agent terminal should be the active buffer before save"
        );

        harness.shutdown(true).unwrap();
    }

    // ---- Session 2: restart sharing the same data dir, then verify the
    // agent terminal is back (not a blank pane). ----
    {
        let mut harness = EditorTestHarness::create(
            120,
            30,
            HarnessOptions::new()
                .with_config(session_config())
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "session should have been restored");
        harness.render().unwrap();

        // The fix: a terminal buffer comes back. Without it, the ephemeral
        // terminal was dropped on save and the restored window holds only an
        // empty `[No Name]` buffer, so the active buffer is NOT a terminal.
        let active = harness.editor().active_buffer_id();
        assert!(
            harness.editor().active_window().is_terminal_buffer(active),
            "restored Orchestrator session should come back as a terminal, not a blank pane"
        );
    }
}

/// On restore, a terminal carrying an agent-resume spec runs the *resume*
/// argv, not the launch command — proving agent sessions rejoin rather than
/// restart. Asserted via a filesystem side effect so there's no dependence on
/// live PTY output timing: launch and resume `touch` different sentinel files;
/// after restart only the resume sentinel should appear.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses a Unix shell command
fn test_agent_resume_runs_resume_command_on_restart() {
    if !pty_available() {
        eprintln!("Skipping agent-resume test: PTY not available");
        return;
    }

    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Sentinels in a dir that survives between the two sessions.
    let sentinels = temp_dir.path().join("sentinels");
    std::fs::create_dir(&sentinels).unwrap();
    let launched = sentinels.join("LAUNCHED");
    let resumed = sentinels.join("RESUMED");
    let launch_cmd = format!("touch '{}'; exec sleep 30", launched.display());
    let resume_cmd = format!("touch '{}'; exec sleep 30", resumed.display());
    let launch = ["sh", "-c", launch_cmd.as_str()];
    let resume = ["sh", "-c", resume_cmd.as_str()];

    // ---- Session 1: launch the resumable agent, then save. ----
    {
        let mut harness = EditorTestHarness::create(
            120,
            30,
            HarnessOptions::new()
                .with_config(session_config())
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();
        harness.editor_mut().set_session_mode(true);

        spawn_resumable_agent_terminal(harness.editor_mut().active_window_mut(), &launch, &resume);
        harness.render().unwrap();
        // The launch command ran (not the resume one).
        harness
            .wait_until(|_| launched.exists())
            .expect("launch command should run in the first session");
        assert!(
            !resumed.exists(),
            "resume command must not run during the initial launch"
        );

        harness.shutdown(true).unwrap();
    }

    // ---- Session 2: restart; the resume argv should run, not the launch. ----
    {
        let mut harness = EditorTestHarness::create(
            120,
            30,
            HarnessOptions::new()
                .with_config(session_config())
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "session should have been restored");
        harness.render().unwrap();

        harness
            .wait_until(|_| resumed.exists())
            .expect("restore should run the agent-resume command, not the launch command");
    }
}

/// Spawn an agent terminal carrying a full resume record (`resume` and
/// `relaunch`), split off the current pane when `split` is set.
fn spawn_agent_with_record(
    window: &mut fresh::app::window::Window,
    launch: &[&str],
    resume: &[&str],
    relaunch: &[&str],
    split: bool,
) {
    let v = |a: &[&str]| a.iter().map(|s| s.to_string()).collect::<Vec<_>>();
    let (terminal_id, _buffer_id, _leaf) = window
        .create_plugin_terminal(fresh::app::PluginTerminalSpec {
            cwd: None,
            direction: split.then_some(fresh::model::event::SplitDirection::Vertical),
            ratio: None,
            focus: true,
            persistent: false,
            local: false,
            command: Some(v(launch)),
            title: None,
            env: std::collections::HashMap::new(),
        })
        .expect("agent terminal should spawn");
    window.terminal_commands.insert(terminal_id, v(launch));
    window.terminal_agent_resume.insert(
        terminal_id,
        fresh::workspace::AgentResume {
            argv: v(resume),
            requires: None,
            relaunch: Some(v(relaunch)),
        },
    );
}

/// A shell command that appends a line to `file`, then stays alive.
fn mark(file: &std::path::Path) -> String {
    format!("echo x >> '{}'; exec sleep 30", file.display())
}

fn lines(file: &std::path::Path) -> usize {
    std::fs::read_to_string(file).map_or(0, |s| s.lines().count())
}

fn harness_for(
    project_dir: &std::path::Path,
    dir_context: &DirectoryContext,
    config: Config,
) -> EditorTestHarness {
    EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(project_dir.to_path_buf())
            .with_shared_dir_context(dir_context.clone())
            .without_empty_plugins_dir(),
    )
    .unwrap()
}

/// `terminal.resume_agents` off: a restored agent starts afresh with its
/// `relaunch` argv. Re-running the launch command instead would reuse its
/// pinned session id, which the agent refuses once that conversation exists.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses a Unix shell command
fn test_agent_with_resume_off_restores_with_its_relaunch_command() {
    if !pty_available() {
        eprintln!("Skipping agent-relaunch test: PTY not available");
        return;
    }
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());
    let launched = temp_dir.path().join("LAUNCHED");
    let resumed = temp_dir.path().join("RESUMED");
    let fresh_start = temp_dir.path().join("RELAUNCHED");
    let (l, r, f) = (mark(&launched), mark(&resumed), mark(&fresh_start));

    {
        let mut harness = harness_for(&project_dir, &dir_context, session_config());
        harness.editor_mut().set_session_mode(true);
        spawn_agent_with_record(
            harness.editor_mut().active_window_mut(),
            &["sh", "-c", &l],
            &["sh", "-c", &r],
            &["sh", "-c", &f],
            false,
        );
        harness.render().unwrap();
        harness.wait_until(|_| lines(&launched) == 1).unwrap();
        harness.shutdown(true).unwrap();
    }

    let mut config = session_config();
    config.terminal.resume_agents = false;
    let mut harness = harness_for(&project_dir, &dir_context, config);
    assert!(harness.startup(true, &[]).unwrap());
    harness.render().unwrap();
    harness.wait_until(|_| lines(&fresh_start) == 1).unwrap();
    assert_eq!(lines(&launched), 1, "the pinned launch must not run again");
    assert_eq!(lines(&resumed), 0, "resuming is off");
}

/// Two agents in one folder whose resume is "the latest session here"
/// (`codex resume --last`) would both rejoin the same conversation: the
/// first resumes, the second starts afresh.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses a Unix shell command
fn test_two_agents_sharing_a_latest_session_resume_only_once() {
    if !pty_available() {
        eprintln!("Skipping shared-resume test: PTY not available");
        return;
    }
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());
    let launched = temp_dir.path().join("LAUNCHED");
    let resumed = temp_dir.path().join("RESUMED");
    let fresh_start = temp_dir.path().join("RELAUNCHED");
    let (l, r, f) = (mark(&launched), mark(&resumed), mark(&fresh_start));

    {
        let mut harness = harness_for(&project_dir, &dir_context, session_config());
        harness.editor_mut().set_session_mode(true);
        for split in [false, true] {
            spawn_agent_with_record(
                harness.editor_mut().active_window_mut(),
                &["sh", "-c", &l],
                &["sh", "-c", &r],
                &["sh", "-c", &f],
                split,
            );
        }
        harness.render().unwrap();
        harness.wait_until(|_| lines(&launched) == 2).unwrap();
        harness.shutdown(true).unwrap();
    }

    let mut harness = harness_for(&project_dir, &dir_context, session_config());
    assert!(harness.startup(true, &[]).unwrap());
    harness.render().unwrap();
    harness
        .wait_until(|_| lines(&resumed) + lines(&fresh_start) == 2)
        .unwrap();
    assert_eq!(lines(&resumed), 1, "only one may rejoin the latest session");
    assert_eq!(lines(&fresh_start), 1, "the other starts afresh");
}

/// An agent that quit before its first conversation (a declined trust prompt
/// on a first run) has no transcript folder at all, only its config folder:
/// that is "nothing to resume", so it comes back from its launch command
/// rather than a resume that can only fail.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // Uses a Unix shell command
fn test_agent_without_a_transcript_folder_is_launched_not_resumed() {
    if !pty_available() {
        eprintln!("Skipping no-transcript test: PTY not available");
        return;
    }
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());
    // The agent's config folder exists; its `projects` folder never did.
    let config_dir = temp_dir.path().join("agent-config");
    std::fs::create_dir(&config_dir).unwrap();
    let launched = temp_dir.path().join("LAUNCHED");
    let resumed = temp_dir.path().join("RESUMED");
    let (l, r) = (mark(&launched), mark(&resumed));

    {
        let mut harness = harness_for(&project_dir, &dir_context, session_config());
        harness.editor_mut().set_session_mode(true);
        let window = harness.editor_mut().active_window_mut();
        spawn_agent_with_record(window, &["sh", "-c", &l], &["sh", "-c", &r], &["sh"], false);
        let id = *window.terminal_agent_resume.keys().next().unwrap();
        window.terminal_agent_resume.get_mut(&id).unwrap().requires =
            Some(config_dir.join("projects/*/0000.jsonl"));
        harness.render().unwrap();
        harness.wait_until(|_| lines(&launched) == 1).unwrap();
        harness.shutdown(true).unwrap();
    }

    let mut harness = harness_for(&project_dir, &dir_context, session_config());
    assert!(harness.startup(true, &[]).unwrap());
    harness.render().unwrap();
    harness.wait_until(|_| lines(&launched) == 2).unwrap();
    assert_eq!(lines(&resumed), 0, "there is no conversation to resume");
}
