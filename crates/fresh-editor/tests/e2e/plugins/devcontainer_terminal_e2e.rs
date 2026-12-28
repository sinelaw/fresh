//! The integrated terminal after a dev-container attach, against the fake
//! CLI (`src/bin/fake_devcontainer.rs`), on every platform.
//!
//! The attach suites never open a terminal, so nothing covered the step
//! users report broken on Windows: the container is attached, and the shell
//! does not open.
//!
//! The fake is on the editor process's `PATH` only (the harness prepends its
//! directory), as `docker` is when a shell profile or dev shell puts it
//! there. The attach finds it that way; the terminal must too. On Windows
//! portable-pty rebuilds a child's environment from the registry, so the
//! terminal either fails ("File not found") or, on a machine with Docker
//! installed, runs some other `docker` — which is why the assertion is that
//! *the fake* received the terminal's `exec`, not only that a terminal opened.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::time::Duration;

fn set_up_workspace() -> (tempfile::TempDir, std::path::PathBuf) {
    set_up_workspace_with(
        r#"{ "name": "terminal-e2e", "image": "mcr.microsoft.com/devcontainers/base:ubuntu", "remoteUser": "vscode" }"#,
    )
}

fn set_up_workspace_with(devcontainer_json: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    fresh::i18n::set_locale("en");
    let temp = tempfile::tempdir().unwrap();
    let workspace = temp.path().canonicalize().unwrap();
    let dc = workspace.join(".devcontainer");
    fs::create_dir_all(&dc).unwrap();
    fs::write(dc.join("devcontainer.json"), devcontainer_json).unwrap();
    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "devcontainer");
    (temp, workspace)
}

/// The terminal's `docker exec … bash -l` lines the fake recorded.
fn terminal_execs(harness: &EditorTestHarness) -> Vec<String> {
    let state = harness.fake_devcontainer_state().unwrap();
    fs::read_to_string(state.join("exec_history"))
        .unwrap_or_default()
        .lines()
        .filter(|l| l.ends_with("\tbash -l"))
        .map(str::to_string)
        .collect()
}

#[test]
fn terminal_after_attach_runs_the_docker_the_attach_used() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new()
            .with_working_dir(workspace)
            .with_fake_devcontainer(),
    )
    .unwrap();
    harness.tick_and_render().unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Dev Container: terminal-e2e"))
        .unwrap();
    harness.editor().fire_plugins_loaded_hook();
    harness
        .wait_until(|h| h.screen_to_string().contains("Reopen in Container"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.editor()
                .authority()
                .programs()
                .display_label
                .starts_with("Container:")
        })
        .unwrap();
    assert!(terminal_execs(&harness).is_empty());

    harness.editor_mut().open_terminal();
    harness.tick_and_render().unwrap();
    let opened = harness.editor().is_terminal_mode();
    // The fake records the exec before running anything; the wait covers
    // process start-up on a loaded runner (a ConPTY on Windows). Nothing
    // here depends on the shell itself.
    let deadline = std::time::Instant::now() + Duration::from_secs(60);
    while terminal_execs(&harness).is_empty() && std::time::Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(50));
        harness.tick_and_render().unwrap();
    }
    let execs = terminal_execs(&harness);
    assert!(
        opened && !execs.is_empty(),
        "the terminal must run the `docker` the attach ran (the fake, on this \
         process's PATH). terminal opened: {opened}; terminal execs the fake \
         saw: {execs:?}\nScreen:\n{}",
        harness.screen_to_string()
    );
}

/// A terminal in the container is named for the dev container (its
/// `devcontainer.json` `name`), not for the `docker` client the host runs to
/// reach it (issue #3963: on Windows the tab read
/// `C:\Program Files\Docker\Docker\resources\bin\docker.exe`, the client's
/// console title; on Linux, the host's foreground process).
#[test]
fn terminal_tab_after_attach_is_named_for_the_container() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new()
            .with_working_dir(workspace)
            .with_fake_devcontainer(),
    )
    .unwrap();
    enable_auto_title(&mut harness);
    harness.tick_and_render().unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Dev Container: terminal-e2e"))
        .unwrap();
    harness.editor().fire_plugins_loaded_hook();
    harness
        .wait_until(|h| h.screen_to_string().contains("Reopen in Container"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.editor()
                .authority()
                .programs()
                .display_label
                .starts_with("Container:")
        })
        .unwrap();

    harness.editor_mut().open_terminal();
    // The shell starts in the container (the fake runs it here); the tab
    // names the container, in brackets, once auto-naming has run.
    harness
        .wait_until(|h| h.get_tab_bar().contains("[terminal-e2e]"))
        .unwrap();
    let tab_bar = harness.get_tab_bar();
    assert!(
        !tab_bar.to_lowercase().contains("docker"),
        "the tab must not be named for the host's `docker` client: {tab_bar:?}"
    );
}

/// A dev container with no `name` is named for its container's short id,
/// in brackets.
#[test]
fn terminal_tab_of_an_unnamed_dev_container_is_its_short_id() {
    let (_temp, workspace) = set_up_workspace_with(
        r#"{ "image": "mcr.microsoft.com/devcontainers/base:ubuntu", "remoteUser": "vscode" }"#,
    );
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new()
            .with_working_dir(workspace)
            .with_fake_devcontainer(),
    )
    .unwrap();
    enable_auto_title(&mut harness);
    harness.tick_and_render().unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Dev Container:"))
        .unwrap();
    harness.editor().fire_plugins_loaded_hook();
    harness
        .wait_until(|h| h.screen_to_string().contains("Reopen in Container"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.editor()
                .authority()
                .programs()
                .display_label
                .starts_with("Container:")
        })
        .unwrap();
    // The label is `Container:<short id>`; the tab, `[<short id>]`.
    let id =
        harness.editor().authority().programs().display_label["Container:".len()..].to_string();

    harness.editor_mut().open_terminal();
    harness
        .wait_until(|h| h.get_tab_bar().contains(&format!("[{id}]")))
        .unwrap();
}

/// Tab auto-naming, on by default for users. It has to be turned on after
/// construction: the harness turns it off on the config it builds so tabs
/// elsewhere keep their static `*Terminal N*` names.
fn enable_auto_title(harness: &mut EditorTestHarness) {
    let mut config = harness.editor().config().clone();
    config.editor.terminal_auto_title = true;
    harness.editor_mut().set_config(config);
}

/// The same against the *real* `docker.exe` client and a real container, on
/// a Windows host, where the tab took the client's console title: only
/// `devcontainer up` is the fake's, reporting the real container's id. The
/// terminal's `docker exec -it [-u <user>] -w <dir> <id> bash -l` runs the
/// first `docker` on `PATH`, which the fake no longer shadows, so its ConPTY
/// runs the real client and titles the console as it really does. Every
/// title the tab takes is printed, in order.
///
/// `scripts/windows-repro/scenarios.ps1` runs it against a Windows container
/// (the runner's own engine) and Linux containers on a Docker Engine in
/// WSL 2 that the Windows client reaches through a context, as Docker
/// Desktop's does.
///
/// Opt-in: runs only on Windows with `FRESH_REAL_DOCKER_CONTAINER` naming a
/// running container. `FRESH_REAL_DOCKER_WORKDIR` is an existing directory
/// in it (default `C:\`), `FRESH_REAL_DOCKER_USER` the user to exec as
/// (default none), and `FRESH_REAL_DOCKER_PROMPT` text the shell's prompt
/// shows (default `<workdir>>`, cmd's).
#[test]
fn terminal_tab_with_the_real_docker_client_is_named_for_the_container() {
    let Some(container) = std::env::var("FRESH_REAL_DOCKER_CONTAINER")
        .ok()
        .filter(|v| !v.is_empty())
    else {
        eprintln!("skipped: FRESH_REAL_DOCKER_CONTAINER is not set");
        return;
    };
    if !cfg!(windows) {
        eprintln!("skipped: the real-docker check is for Windows hosts");
        return;
    }
    let workdir = std::env::var("FRESH_REAL_DOCKER_WORKDIR").unwrap_or_else(|_| r"C:\".into());
    let user = std::env::var("FRESH_REAL_DOCKER_USER").unwrap_or_default();
    let prompt_text = std::env::var("FRESH_REAL_DOCKER_PROMPT")
        .ok()
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| format!("{}>", workdir.trim_end_matches('\\')));

    let (_temp, workspace) = set_up_workspace_with(
        r#"{ "name": "terminal-e2e", "image": "real-container", "userEnvProbe": "none" }"#,
    );
    let mut harness = EditorTestHarness::create(
        160,
        40,
        HarnessOptions::new()
            .with_working_dir(workspace)
            .with_fake_devcontainer(),
    )
    .unwrap();
    // The fake's `docker` goes; its `devcontainer` stays, reporting the
    // real container.
    let fake_bin = harness
        .fake_devcontainer_state()
        .unwrap()
        .parent()
        .unwrap()
        .join("bin");
    fs::remove_file(fake_bin.join(format!("docker{}", std::env::consts::EXE_SUFFIX))).unwrap();
    let real_docker = which::which("docker").expect("a real docker on PATH");
    eprintln!("[real docker] {}", real_docker.display());
    let env = harness.fake_devcontainer_env();
    env.set_env("FAKE_DC_CONTAINER_ID", &container);
    env.set_env("FAKE_DC_REMOTE_USER", &user);
    env.set_env("FAKE_DC_REMOTE_WORKSPACE", &workdir);
    harness.tick_and_render().unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Dev Container: terminal-e2e"))
        .unwrap();
    harness.editor().fire_plugins_loaded_hook();
    harness
        .wait_until(|h| h.screen_to_string().contains("Reopen in Container"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.editor()
                .authority()
                .programs()
                .display_label
                .starts_with("Container:")
        })
        .unwrap();
    eprintln!(
        "[authority] {:?}",
        harness.editor().authority().programs().display_label
    );
    // The tab's name: the config's `name`, in brackets.
    let place = "[terminal-e2e]";

    enable_auto_title(&mut harness);
    harness.editor_mut().open_terminal();
    harness.tick_and_render().unwrap();
    let buffer = harness.editor().active_buffer();
    let started = std::time::Instant::now();
    let mut titles: Vec<(u128, String)> = Vec::new();
    let mut step = |harness: &mut EditorTestHarness| {
        std::thread::sleep(Duration::from_millis(50));
        harness.advance_time(Duration::from_millis(50));
        harness.tick_and_render().unwrap();
        let title = harness.editor().get_buffer_display_name(buffer);
        if titles.last().is_none_or(|(_, t)| *t != title) {
            titles.push((started.elapsed().as_millis(), title));
        }
    };
    // The shell in the container is up once its prompt shows.
    let deadline = std::time::Instant::now() + Duration::from_secs(60);
    let mut prompt = false;
    while std::time::Instant::now() < deadline {
        step(&mut harness);
        if harness.screen_to_string().contains(&prompt_text) {
            prompt = true;
            break;
        }
    }
    // Then give the title time to land and settle (it was final ~60 ms
    // after the terminal opened in the reported runs).
    let settle = std::time::Instant::now() + Duration::from_secs(5);
    while std::time::Instant::now() < settle {
        step(&mut harness);
    }
    let title = harness.editor().get_buffer_display_name(buffer);
    let screen = harness.screen_to_string();
    eprintln!("[shell prompt {prompt_text:?} seen] {prompt}");
    for (ms, t) in &titles {
        eprintln!("[tab title at {ms} ms] {t:?}");
    }
    eprintln!("[terminal tab, real docker] {title:?}\nScreen:\n{screen}");
    assert!(
        prompt,
        "the terminal never showed the container shell's prompt ({prompt_text:?}); \
         tab {title:?}\nScreen:\n{screen}"
    );
    assert!(
        title.starts_with(place) && !title.to_lowercase().contains("docker"),
        "the tab of a shell in the container must be named for the container \
         ({place:?}), not the host's docker client; it is {title:?}\nScreen:\n{screen}"
    );
}
