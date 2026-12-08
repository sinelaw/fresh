//! E2E: submitting a *remote* (SSH) workspace whose host isn't reachable yet
//! is non-blocking. Instead of parking the editor behind a modal
//! "Connecting… press Cancel to abort" dialog, the workspace shows up in the
//! orchestrator dock as its own "Connecting…" row while the connect proceeds
//! in the background — so the user can keep working or switch elsewhere even
//! though it may never connect.
//!
//! Deterministic via the `tests/fixtures/fake-ssh-hang` shim: the host
//! accepts the connection but never completes the handshake, so the connect
//! stays in-flight for the whole test with no network.
//!
//! The fake-ssh PATH shim rides a `PathPin` and persistence a thread-local
//! data-dir pin (`isolated_dir_context`), so neither leaks into a concurrent
//! test.
#![cfg(all(target_os = "linux", feature = "plugins"))]

use crate::common::dormant_ssh::{hanging_fake_ssh_on_path, isolated_dir_context};
use crate::common::launch_form;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::model::filesystem::Canonical;

#[test]
fn ssh_submit_is_non_blocking_and_shows_connecting_row() {
    let _fake_ssh = hanging_fake_ssh_on_path();
    fresh::i18n::set_locale("en");
    let base = tempfile::tempdir().unwrap();
    let (dir_context, _data_dir_pin) = isolated_dir_context(base.path());
    let project = base.path().join("project");
    std::fs::create_dir_all(&project).unwrap();
    let project = project.canonical().unwrap();
    // A remote workspace runs only on a saved machine.
    launch_form::plant_saved_ssh_machine(&dir_context.data_dir, "dead-host", "dead-host", "dead-host");

    let plugins_dir = project.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");

    let mut h = EditorTestHarness::create(
        160,
        50,
        HarnessOptions::new()
            .with_working_dir(project.clone())
            .with_shared_dir_context(dir_context),
    )
    .unwrap();
    h.tick_and_render().unwrap();
    h.wait_until(|h| {
        let reg = h.editor().command_registry().read().unwrap();
        reg.get_all()
            .iter()
            .any(|c| c.get_localized_name() == "Orchestrator: New Workspace")
    })
    .unwrap();

    // Open the form.
    launch_form::open_new_workspace_form(&mut h);
    // Switch the Machine control from Local to the saved machine, the next
    // option.
    launch_form::focus_stop(&mut h, "▸ Machine:");
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Machine: [dead-host"))
        .unwrap();

    // Submit — the connect starts in the background and the form closes.
    h.send_key(KeyCode::Enter, KeyModifiers::CONTROL).unwrap();

    // A "Connecting…" dock row appears — not a modal.
    h.wait_until(|h| h.screen_to_string().contains("Connecting"))
        .unwrap();
    let s = h.screen_to_string();
    assert!(
        !s.contains(launch_form::FORM_TITLE) && !s.contains("press Cancel to abort"),
        "SSH submit must be non-blocking (a dock row, not a modal Cancel dialog). Screen:\n{s}",
    );
    // Identified by the machine it is connecting to, on the same row as the
    // status. It used to be asserted as the literal label `ssh:dead-host`,
    // which was the whole label when the name field was left blank — and that
    // was the defect: the row named the machine (twice, counting the target
    // segment beside it) and the workspace never. The form now supplies its
    // generated default instead, so the row reads `⇅ project-1  dead-host`:
    // the workspace name, then the machine once, with `⇅` already saying ssh.
    // Asserted per-line, because "somewhere on this screen" would also accept
    // a host that had been pushed onto a different row.
    assert!(
        s.lines()
            .any(|l| l.contains('⇅') && l.contains("dead-host") && l.contains("Connecting")),
        "the connecting SSH workspace should be listed, on one row, by the \
         machine it is reaching and what it is doing. Screen:\n{s}",
    );
}
