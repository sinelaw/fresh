//! Each window's backend is its own: the connection it was made with, for as
//! long as it is open, and where its programs run (`Editor::run_programs_in`,
//! what attaching a container does).

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crate::common::remote_fs::{open_far_window, RemoteFs};
use fresh::services::authority::{
    AuthorityPayload, FilesystemSpec, SpawnerSpec, TerminalWrapperSpec,
};
use fresh_core::WindowId;

fn container(label: &str) -> AuthorityPayload {
    AuthorityPayload {
        filesystem: FilesystemSpec::Local,
        spawner: SpawnerSpec::Local,
        terminal_wrapper: TerminalWrapperSpec::HostShell,
        display_label: label.to_string(),
        place_name: None,
        path_translation: None,
    }
}

fn harness_in(dir: &std::path::Path) -> anyhow::Result<EditorTestHarness> {
    EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(dir.to_path_buf()),
    )
}

/// A window of its own for the folder `name` in `dir`.
fn window_at(harness: &mut EditorTestHarness, dir: &std::path::Path, name: &str) -> WindowId {
    let root = dir.join(name);
    std::fs::create_dir_all(&root).unwrap();
    harness.editor_mut().create_window_at(root, name.into())
}

fn attach(harness: &mut EditorTestHarness, window: &WindowId, label: &str) {
    harness
        .editor_mut()
        .run_programs_in(window, Some(container(label)))
        .unwrap();
}

/// What says where `window`'s programs run.
fn label_of(harness: &EditorTestHarness, window: &WindowId) -> String {
    let window = harness.editor().session(window.clone()).unwrap();
    window.authority().programs().display_label.clone()
}

/// Where the active window's programs run, as the rest of the editor sees it.
fn active_label(harness: &EditorTestHarness) -> String {
    harness
        .editor()
        .authority()
        .programs()
        .display_label
        .clone()
}

/// A container attached to a window is that window's, and the editor's while
/// it is active.
#[test]
fn a_container_is_the_windows_it_is_attached_to() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let mut harness = harness_in(temp.path())?;
    let first = harness.editor().active_window_id();
    let second = window_at(&mut harness, temp.path(), "second");
    assert_eq!(active_label(&harness), "");

    attach(&mut harness, &second, "Container:second");
    assert_eq!(active_label(&harness), "", "the active window's is its own");
    harness.editor_mut().set_active_window(second.clone());
    assert_eq!(active_label(&harness), "Container:second");
    harness.editor_mut().set_active_window(first.clone());
    assert_eq!(active_label(&harness), "");

    attach(&mut harness, &first, "Container:first");
    assert_eq!(active_label(&harness), "Container:first");
    assert_eq!(label_of(&harness, &second), "Container:second");

    // A window that is gone changes nothing.
    attach(
        &mut harness,
        &WindowId::from_string("ws-9999"),
        "Container:gone",
    );
    assert_eq!(active_label(&harness), "Container:first");
    Ok(())
}

/// A window on another machine opens beside the others, on a connection of
/// its own; every other window stays on its own.
#[test]
fn another_machine_opens_in_a_window_of_its_own() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let mut harness = harness_in(temp.path())?;
    let here = harness.editor().active_window_id();
    let fs = RemoteFs::connected("dev@far");

    let far = open_far_window(harness.editor_mut(), fs.clone(), temp.path());
    assert_ne!(far, here, "the same path there is another folder");
    assert_eq!(harness.editor().active_window_id(), far);
    assert_eq!(harness.editor().session_count(), 2);
    let host = |h: &EditorTestHarness, w: &WindowId| {
        let window = h.editor().session(w.clone()).unwrap();
        let fs = window.authority().filesystem.clone();
        fs.remote_connection_info().map(str::to_string)
    };
    assert_eq!(host(&harness, &far).as_deref(), Some("dev@far"));
    assert_eq!(host(&harness, &here), None);

    // Opened again, it is the window that is open.
    harness.editor_mut().set_active_window(here);
    let again = open_far_window(harness.editor_mut(), fs, temp.path());
    assert_eq!(again, far);
    assert_eq!(harness.editor().active_window_id(), far);
    assert_eq!(harness.editor().session_count(), 2);
    Ok(())
}

/// Disconnected, the window on the other machine closes, for one on this
/// computer.
#[test]
fn leaving_another_machine_closes_its_window() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let mut harness = harness_in(temp.path())?;
    let here = harness.editor().active_window_id();
    let fs = RemoteFs::connected("dev@far");
    let far = open_far_window(harness.editor_mut(), fs, temp.path());

    harness.editor_mut().clear_authority();
    assert!(harness.editor().session(far).is_none());
    assert!(harness.editor().session(here).is_some());
    let active = harness.editor().authority().filesystem.clone();
    assert_eq!(active.remote_connection_info(), None);
    Ok(())
}

/// A machine reached again while its window's own link is lost: that window
/// is shown, and its link tried again now.
#[test]
fn reaching_a_machine_again_retries_its_windows_lost_link() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let mut harness = harness_in(temp.path())?;
    let link = RemoteFs::connected("dev@far");
    let far = open_far_window(harness.editor_mut(), link.clone(), temp.path());
    link.disconnect();

    let again = RemoteFs::connected("dev@far");
    let shown = open_far_window(harness.editor_mut(), again, temp.path());
    assert_eq!(shown, far);
    assert_eq!(link.retries(), 1);
    Ok(())
}

/// A container works on this computer's files: it is not attached to a
/// window whose files are another machine's.
#[test]
fn a_container_is_not_attached_to_another_machine() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let mut harness = harness_in(temp.path())?;
    let fs = RemoteFs::connected("dev@far");
    let far = open_far_window(harness.editor_mut(), fs, temp.path());
    let refused = harness
        .editor_mut()
        .run_programs_in(&far, Some(container("Container:dc")));
    assert!(refused.is_err());
    assert_eq!(active_label(&harness), "");
    Ok(())
}

/// PTY availability guard — `create_window_with_terminal` spawns a real
/// shell, which the CI sandbox occasionally can't allocate.
fn pty_available() -> bool {
    portable_pty::native_pty_system()
        .openpty(portable_pty::PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok()
}

#[test]
fn new_local_session_is_born_with_its_own_local_authority() -> anyhow::Result<()> {
    // Repro for: open a devcontainer project + attach, then create a new
    // session for *another* project via the Orchestrator dock — the new
    // session kept acting through the devcontainer authority (its terminal
    // ran `docker exec` into the container, the status bar showed
    // `Container:…`) instead of its own local backend.
    //
    // Root cause: `create_window_with_terminal` built the new window from
    // `window_resources()`, which clones the *active* window's authority.
    // A new local session must be born under its own local authority.
    if !pty_available() {
        eprintln!("Skipping new-session authority test: PTY not available");
        return Ok(());
    }

    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;
    harness.tick_and_render()?;

    // Attach: the active (working-dir) session now runs under a container
    // authority — the state after `editor.setAuthority(...)`.
    let owner = harness.editor_mut().active_window_id();
    attach(&mut harness, &owner, "Container:dc");
    assert_eq!(
        harness.editor_mut().authority().programs().display_label,
        "Container:dc"
    );

    // Orchestrator "New Session (Local)" for a different project — the
    // dispatcher hands `create_window_with_terminal` a fresh local
    // authority, so the window is born local.
    let proj_b = temp.path().join("projB");
    std::fs::create_dir_all(&proj_b)?;
    let born_authority = harness.editor().local_session_authority(&proj_b);
    let (new_win, _terminal, _buffer) = harness
        .editor_mut()
        .create_window_with_terminal(
            proj_b.clone(),
            "projB".into(),
            Some(proj_b.clone()),
            Some(vec!["sh".into(), "-c".into(), "sleep 60".into()]),
            Some("agent".into()),
            std::sync::Arc::new(fresh::services::authority::Connection::plain(
                born_authority,
            )),
            None,
            None,
            false,
            None,
        )
        .map_err(anyhow::Error::msg)?;

    // The new session is active and runs under its OWN local authority,
    // not the devcontainer's.
    assert_eq!(harness.editor().active_window_id(), new_win);
    assert_eq!(
        harness.editor().authority().programs().display_label,
        "",
        "a new local session must not inherit the devcontainer authority"
    );
    assert_eq!(
        harness
            .editor()
            .session(new_win)
            .unwrap()
            .authority()
            .programs()
            .display_label,
        "",
        "the new window's own authority must be local"
    );

    // The original devcontainer session still owns the container backend —
    // the fix scopes the authority per-session, it doesn't drop it.
    harness.editor_mut().set_active_window(owner);
    assert_eq!(
        harness.editor().authority().programs().display_label,
        "Container:dc",
        "switching back to the devcontainer session restores its authority"
    );
    Ok(())
}

#[test]
fn attach_does_not_leak_authority_onto_background_windows() -> anyhow::Result<()> {
    // Repro for the pre-existing-session variant: with another project
    // already open as a background session, attaching a devcontainer to the
    // active project leaked the container authority onto *every* window, so
    // switching to the background project via the dock kept acting through
    // the devcontainer.
    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;

    let owner = harness.editor_mut().active_window_id();
    let bg_root = temp.path().join("projB");
    std::fs::create_dir_all(&bg_root)?;
    let background = harness
        .editor_mut()
        .create_window_at(bg_root, "projB".into());

    // Attach a devcontainer to the active project.
    attach(&mut harness, &owner, "Container:dc");

    // The owner runs under the container; the background project does not.
    assert_eq!(
        harness
            .editor()
            .session(owner)
            .unwrap()
            .authority()
            .programs()
            .display_label,
        "Container:dc",
        "the attaching session owns the container authority"
    );
    assert_eq!(
        harness
            .editor()
            .session(background.clone())
            .unwrap()
            .authority()
            .programs()
            .display_label,
        "",
        "a background project must not inherit the devcontainer authority"
    );

    // Switching to the background project must use ITS authority (local),
    // not keep routing through the devcontainer — the reported bug.
    harness.editor_mut().set_active_window(background);
    assert_eq!(
        harness.editor().authority().programs().display_label,
        "",
        "the switched-to project must use its own local authority"
    );
    Ok(())
}

#[test]
fn a_failed_remote_reconnect_shows_disconnected_on_the_status_line() -> anyhow::Result<()> {
    // When a window's most recent remote reconnect fails, the `{remote}`
    // status indicator must surface it — but as a short "Disconnected", not the
    // full SSH error, which used to fill the whole bar. The reason is carried on
    // the window (`remote_reconnect_error`, threaded through `render.rs`) and
    // shown in the remote-indicator popup / warning log; the bar itself stays
    // glanceable. Without the derivation branch in `status_bar.rs` the indicator
    // would fall back to "Local" and the failure would be invisible.
    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;

    // The async reconnect path (`RemoteAttachFailed` for an existing window)
    // records the carrier's diagnostic on the window. Drive that end state
    // directly so the assertion stays on rendered output and needs no network.
    harness
        .editor_mut()
        .active_window_mut()
        .remote_reconnect_error =
        Some("Agent failed to start: SSH could not connect (exit code 255)".into());
    harness.render()?;

    harness.assert_screen_contains("Disconnected");
    harness.assert_screen_not_contains("Agent failed to start");

    Ok(())
}

#[test]
fn trusting_one_session_does_not_change_another() -> anyhow::Result<()> {
    // Per-session trust: each open session owns its own WorkspaceTrust scoped
    // to its root, so a trust decision in one project never changes the live
    // trust level another open session's spawns are gated against (issue
    // #2280). Before this, every session shared one trust `Arc`, so trusting
    // one folder trusted them all.
    use fresh::services::workspace_trust::TrustLevel;

    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;
    let session_a = harness.editor_mut().active_window_id();
    let root_b = temp.path().join("projB");
    std::fs::create_dir_all(&root_b)?;
    let session_b = harness
        .editor_mut()
        .create_window_at(root_b, "projB".into());

    // Record distinct decisions in the two sessions.
    harness
        .editor()
        .session(session_a.clone())
        .unwrap()
        .authority()
        .workspace_trust
        .set_level(TrustLevel::Trusted);
    harness
        .editor()
        .session(session_b.clone())
        .unwrap()
        .authority()
        .workspace_trust
        .set_level(TrustLevel::Restricted);

    // Neither decision leaked: a shared handle would have left both at the
    // last value set (Restricted).
    assert_eq!(
        harness
            .editor()
            .session(session_a)
            .unwrap()
            .authority()
            .workspace_trust
            .level(),
        TrustLevel::Trusted,
        "session A keeps its own Trusted decision when B is set Restricted"
    );
    assert_eq!(
        harness
            .editor()
            .session(session_b)
            .unwrap()
            .authority()
            .workspace_trust
            .level(),
        TrustLevel::Restricted,
        "session B keeps its own Restricted decision"
    );
    Ok(())
}

#[test]
fn activating_env_in_one_session_does_not_affect_another() -> anyhow::Result<()> {
    // Per-session env: each session owns its own EnvProvider, so activating
    // an env (venv/direnv/mise) in one project never activates it for another
    // open session (issue #2280). Before this, every session shared one
    // EnvProvider handle.
    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;
    let session_a = harness.editor_mut().active_window_id();
    let root_b = temp.path().join("projB");
    std::fs::create_dir_all(&root_b)?;
    let session_b = harness
        .editor_mut()
        .create_window_at(root_b, "projB".into());

    // Activate an env in session A.
    harness
        .editor()
        .session(session_a.clone())
        .unwrap()
        .authority()
        .env_provider
        .set("export FRESH_TEST=1".into(), None);

    assert!(
        harness
            .editor()
            .session(session_a)
            .unwrap()
            .authority()
            .env_provider
            .is_active(),
        "session A's env is active after activation"
    );
    assert!(
        !harness
            .editor()
            .session(session_b)
            .unwrap()
            .authority()
            .env_provider
            .is_active(),
        "activating an env in session A must not activate session B's env"
    );
    Ok(())
}

/// Regression (orchestrator "Trust restarted everything"): activating an env
/// via `setEnv` — the path the env-manager drives on `trust_changed` for a
/// shell/venv project — must NOT request a process-wide editor restart.
///
/// The `EnvProvider` is updated in place and every *new* spawn inherits it, so
/// no rebuild is needed. The old `handle_set_env` called `request_restart`,
/// which rebuilds the whole editor process — dropping every window's
/// `terminal_manager` (all orchestrator sessions' PTYs) and reconstructing the
/// orchestrator plugin (closing the dock). Asserting `!should_quit()` after
/// activation locks that out. Drives `PluginCommand::SetEnv` directly (what
/// `editor.setEnv` dispatches) rather than poking the provider, so it covers
/// the actual restart decision.
#[cfg(feature = "plugins")]
#[test]
fn activating_env_does_not_restart_the_editor() -> anyhow::Result<()> {
    use fresh::services::workspace_trust::TrustLevel;
    use fresh_core::api::PluginCommand;

    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;
    let active = harness.editor_mut().active_window_id();
    // Env activation only applies in a Trusted workspace (`handle_set_env`).
    harness
        .editor()
        .session(active.clone())
        .unwrap()
        .authority()
        .workspace_trust
        .set_level(TrustLevel::Trusted);

    harness
        .editor_mut()
        .handle_plugin_command(PluginCommand::SetEnv {
            snippet: "export FRESH_TEST=1".into(),
            dir: None,
        })?;

    assert!(
        harness
            .editor()
            .session(active)
            .unwrap()
            .authority()
            .env_provider
            .is_active(),
        "env activated in place"
    );
    assert!(
        !harness.editor().should_quit(),
        "activating an env must not request a process-wide editor restart \
         (a rebuild tears down other sessions' terminals and closes the dock)"
    );
    Ok(())
}

/// A window built after boot registers its connection; closing it closes only that one.
#[test]
fn every_window_connection_is_registered_and_closing_one_closes_it() -> anyhow::Result<()> {
    let temp = tempfile::tempdir()?;
    let mut harness = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new().with_working_dir(temp.path().to_path_buf()),
    )?;

    // The boot window was built before the registry existed.
    assert_eq!(
        harness.editor_mut().open_connection_count(),
        1,
        "the boot window's connection is adopted into the registry"
    );

    let second_root = temp.path().join("second");
    std::fs::create_dir_all(&second_root)?;
    let second = harness
        .editor_mut()
        .create_window_at(second_root, "second".into());
    assert_eq!(
        harness.editor_mut().open_connection_count(),
        2,
        "a new window opens its own connection rather than sharing the boot one"
    );

    attach(&mut harness, &second, "Container:second");
    assert_eq!(
        harness.editor_mut().open_connection_labels(),
        vec!["Container:second", "local"],
        "a container runs the programs of the connection the window has"
    );

    assert!(
        harness.editor_mut().close_window(second),
        "the second window closes"
    );
    assert_eq!(
        harness.editor_mut().open_connection_count(),
        1,
        "closing the window closed its connection, and only its connection"
    );
    assert_eq!(harness.editor_mut().open_connection_labels(), vec!["local"]);
    Ok(())
}
