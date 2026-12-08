//! E2E: a local workspace that was still being created when the editor quit
//! is restored on the next launch. The non-blocking New-Workspace flow
//! persists in-flight *local* specs (a remote connect is instead recovered by
//! the host's own dormant-session persistence), and the orchestrator replays
//! them on the `ready` lifecycle hook as paused, resumable dock rows — so an
//! interrupted worktree create is never silently lost.
//!
//! We seed the persisted pending-workspace state exactly as a prior session
//! would have left it, then fire `ready` and assert the row comes back. This
//! drives the real recovery path (`recoverPendingWorkspaces`) and asserts on
//! rendered output; without it, firing `ready` leaves nothing on screen.
//!
//! `isolated_dir_context` pins this thread's data dir, keeping all
//! persistence inside the per-test temp tree.
#![cfg(all(target_os = "linux", feature = "plugins"))]

use crate::common::dormant_ssh::isolated_dir_context;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use fresh_core::api::PluginCommand;
use serde_json::json;
use fresh::model::filesystem::Canonical;

#[test]
fn interrupted_local_workspace_is_restored_paused_on_launch() {
    fresh::i18n::set_locale("en");
    let base = tempfile::tempdir().unwrap();
    let (dir_context, _data_dir_pin) = isolated_dir_context(base.path());
    let project = base.path().join("project");
    std::fs::create_dir_all(&project).unwrap();
    let project = project.canonical().unwrap();

    let plugins_dir = project.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");

    // Card density: the affordance asserted at the end of this test rides on
    // the card's name row, and the dock opens compact by default.
    let mut config = fresh::config::Config::default();
    config.plugins.insert(
        "orchestrator".to_string(),
        fresh::config::PluginConfig {
            enabled: true,
            path: None,
            settings: serde_json::json!({ "default_view": "card" }),
        },
    );

    let mut h = EditorTestHarness::create(
        160,
        50,
        HarnessOptions::new()
            .with_working_dir(project.clone())
            .with_config(config)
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

    // The state a previous session left behind: a local workspace that was
    // still being created (its worktree not yet made) when the editor quit,
    // under the orchestrator's pending-workspace key. The persisted `label`
    // ("resumed-alias") is the *resolved* name the row last showed — distinct
    // from the spec's capture-time `displayLabel` ("stale-default", derived
    // from the then-empty name field) and from the project dir basename
    // ("proj_dir"). Recovery must restore the row under the persisted `label`,
    // not re-derive the stale default — so a row showing "resumed-alias" proves
    // the persisted label was honoured.
    let target = project.join("proj_dir");
    let target_str = target.to_string_lossy().to_string();
    let pending = json!([{
        "spec": {
            "backend": "local",
            "projectPath": target_str,
            "name": "",
            "cmd": "",
            "branch": "",
            "createWorktree": false,
            "displayLabel": "stale-default",
            "displayProject": target_str,
        },
        "label": "resumed-alias",
    }]);
    h.editor_mut()
        .handle_plugin_command(PluginCommand::SetGlobalState {
            plugin_name: "orchestrator".to_string(),
            key: "orchestrator.pending".to_string(),
            value: Some(pending),
        })
        .unwrap();

    // Push the just-set global state into the shared snapshot the plugin thread
    // reads before firing `ready`. In production this ordering is guaranteed —
    // startup runs `update_plugin_state_snapshot` (with the disk-loaded state)
    // several times before `fire_ready_hook` (main.rs), so the `ready` handler
    // always sees the persisted pending specs. Skipping it here left the plugin
    // reading a stale, empty snapshot whenever the fire-and-forget `ready`
    // request beat the test's first `wait_until`/render to the shared lock —
    // `recoverPendingWorkspaces` then found nothing and rendered no dock,
    // hanging the wait (a flaky timeout under load, not a product bug).
    h.editor_mut().update_plugin_state_snapshot();

    // The `ready` lifecycle hook replays persisted pending specs (this is the
    // "editor just launched" signal).
    h.editor_mut().fire_ready_hook();

    // The interrupted workspace comes back — paused and resumable — in the
    // dock, labelled with the resolved name it last showed ("resumed-alias"),
    // NOT the stale capture-time default. Without honouring the persisted
    // `label`, the row would render "stale-default" and this wait would hang.
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("resumed-alias") && s.contains("Interrupted")
    })
    .unwrap();
    // And the stale default name is not what surfaced.
    assert!(
        !h.screen_to_string().contains("stale-default"),
        "restored row must show the persisted resolved name, not the stale \
         capture-time default. Screen:\n{}",
        h.screen_to_string(),
    );
    // The card keeps its one-key way out of the interrupted state. The
    // two-row card has no spare line for the old sentence-long hint, so
    // the affordance rides at the right of the name row — losing it
    // would leave a stuck row with no visible way to resume it. Stated in
    // card density, which the dock no longer opens at; the compact row
    // carries the same affordance in place of its (unfittable) message.
    assert!(
        h.screen_to_string().contains("↵ Retry"),
        "an interrupted workspace's card must still offer its retry key. Screen:\n{}",
        h.screen_to_string(),
    );
}
