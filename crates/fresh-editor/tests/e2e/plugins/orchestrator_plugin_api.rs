//! E2E coverage for the Orchestrator's *plugin API* — the surface a script
//! (or another plugin) reaches through `editor.getPluginApi("orchestrator")`.
//!
//! The API used to publish only the two create dialogs plus "focus a
//! workspace", so everything a user does *after* a workspace exists — rename
//! it, file it under a folder, change what the dock shows, act on its
//! lifecycle — was reachable from the dock's menus and from nowhere else.
//! These tests pin the verbs that closed that gap.
//!
//! Per CONTRIBUTING.md §2 they drive keyboard/mouse only and assert on
//! rendered output: a probe plugin registers one command per scenario, the
//! command is run from the palette, and the assertion is what the dock (or
//! the status line) then shows.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::path::PathBuf;

/// A probe plugin: one palette command per API verb under test.
///
/// Results are written into the open buffer rather than the status bar,
/// because the status segment truncates to about twenty columns and the
/// interesting part of a folder listing or a refusal message is past that.
/// The buffer renders at the editor's full width beside the dock.
///
/// Every command resolves its target the way a real caller would — through
/// `listWorkspaces()`, picking the row it marks `active` — so the summary
/// fields are exercised alongside the verbs.
const PROBE_PLUGIN: &str = r#"
const editor = getEditor();

function orch(): any {
    return editor.getPluginApi("orchestrator");
}

// The workspace the editor is focused on, as `listWorkspaces()` reports it.
function me(): any {
    return orch().listWorkspaces().find((w: any) => w.active);
}

// Report a result where a screen assertion can read all of it.
function report(msg: string): void {
    const id = editor.getActiveBufferId();
    if (id !== null && id !== undefined) editor.insertText(id, 0, msg);
}

registerHandler("probe_file_under_folder", function () {
    const o = orch();
    const id = o.createFolder("Reviews");
    o.moveWorkspace(me().workspaceId, id);
    report("PROBE_FILED " + id);
});

registerHandler("probe_rename", function () {
    orch().renameWorkspace(me().workspaceId, "RenamedByScript");
    report("PROBE_RENAMED");
});

registerHandler("probe_list_folders", function () {
    const o = orch();
    const outer = o.createFolder("Outer");
    o.createFolder("Inner", outer);
    const shown = o.listFolders()
        .map(function (f: any) { return f.depth + "-" + f.name; })
        .join("/");
    report("PROBE_FOLDERS " + shown);
});

registerHandler("probe_compact", function () {
    orch().setDockView("compact");
    report("PROBE_COMPACT");
});

registerHandler("probe_filter_text", function () {
    orch().setDockFilter({ text: "zzzznomatch" });
    report("PROBE_FILTERED");
});

// The launch workspace has no agent terminal, so Stop is refused. The
// picker greys the button out; a caller gets the reason instead.
registerHandler("probe_stop", function () {
    try {
        orch().stopWorkspace(me().workspaceId);
        report("PROBE_STOP_RAN");
    } catch (e: any) {
        report("PROBE_STOP_REFUSED " + e.message);
    }
});

// An id that matches nothing is a `false`, not a throw — the convention the
// whole surface follows so a caller that is guessing can branch.
registerHandler("probe_unknown_target", function () {
    const o = orch();
    try {
        const ok = o.renameWorkspace("ws-does-not-exist", "nope");
        report(ok ? "PROBE_UNKNOWN_TRUE" : "PROBE_UNKNOWN_FALSE");
    } catch (e: any) {
        report("PROBE_UNKNOWN_THREW");
    }
});

// An unknown *folder* is the other half of the convention: the workspace
// exists, so the refusal is an error rather than a silent top-level filing.
registerHandler("probe_unknown_folder", function () {
    try {
        orch().moveWorkspace(me().workspaceId, "df-nope");
        report("PROBE_FOLDER_RAN");
    } catch (e: any) {
        report("PROBE_FOLDER_REFUSED " + e.message);
    }
});

// The archive starts empty and stays readable — a caller can ask before
// anything has ever been archived without special-casing the answer.
registerHandler("probe_list_archived", async function () {
    const rows = await orch().listArchived();
    report("PROBE_ARCHIVED " + rows.length);
});

// An archive written under an older per-project directory name is still
// listed, and unarchiving one of its entries has to clear it from the file it
// was found in. Clearing the file the storage key now points at instead would
// leave the old one still saying the workspace is archived, so it would keep
// being listed after it came back.
registerHandler("probe_unarchive_legacy", async function () {
    const before = (await orch().listArchived()).length;
    let ok = false;
    let err = "";
    try {
        ok = await orch().unarchiveWorkspace("planted-one");
    } catch (e: any) {
        err = " threw=" + e.message;
    }
    const left = (await orch().listArchived()).map(function (r: any) { return r.name; }).join(",");
    report("PROBE_LEGACY before=" + before + " ok=" + ok + " left=" + left + err);
});

// Unarchiving something that was never archived is a `false`, not a throw.
registerHandler("probe_unarchive_missing", async function () {
    try {
        const ok = await orch().unarchiveWorkspace("never-archived");
        report(ok ? "PROBE_UNARCH_TRUE" : "PROBE_UNARCH_FALSE");
    } catch (e: any) {
        report("PROBE_UNARCH_THREW " + e.message);
    }
});

// An SSH create with no host is refused before anything is spawned — the
// dialog keeps itself open on the same condition. Proves the API reaches
// the shared spec builder's validation rather than a copy of it.
registerHandler("probe_ssh_no_host", async function () {
    try {
        await orch().newWorkspace({ backend: "ssh", host: "" });
        report("PROBE_SSH_RAN");
    } catch (e: any) {
        report("PROBE_SSH_REFUSED " + e.message);
    }
});

// `getWorkspace` answers by workspace id and by dock name,
// and carries the decision chain behind the state badge. The launch
// workspace has no agent terminal, so it reads `idle` under the built-in
// rules with a reason that says so.
registerHandler("probe_get_workspace", function () {
    const o = orch();
    const w = o.getWorkspace(me().workspaceId);
    const byName = o.getWorkspace(me().name);
    const missing = o.getWorkspace("ws-does-not-exist");
    report(
        "PROBE_GET " + w.agentState + " " + w.explain.state + " rules=" + w.explain.rules.source +
        " reasons=" + w.explain.reasons.length +
        " name=" + (byName && byName.workspaceId === w.workspaceId) +
        " missing=" + (missing === null),
    );
});

// `waitForState` returns as soon as the state is one of `until`, reports a
// timeout without throwing, and throws only for a workspace that does not
// exist.
registerHandler("probe_wait", async function () {
    const o = orch();
    const now = await o.waitForState(me().workspaceId, { until: "idle", timeoutMs: 2000 });
    const late = await o.waitForState(me().workspaceId, { until: ["working"], timeoutMs: 300 });
    let threw = "no";
    try {
        await o.waitForState("ws-does-not-exist", { timeoutMs: 100 });
    } catch (e: any) {
        threw = "yes";
    }
    report(
        "PROBE_WAIT " + now.state + " " + now.timedOut + " then " + late.state + " " + late.timedOut +
        " unknown_threw=" + threw,
    );
});

editor.registerCommand("Probe Get Workspace", "", "probe_get_workspace", null);
editor.registerCommand("Probe Wait For State", "", "probe_wait", null);
editor.registerCommand("Probe File Under Folder", "", "probe_file_under_folder", null);
editor.registerCommand("Probe Rename Workspace", "", "probe_rename", null);
editor.registerCommand("Probe List Folders", "", "probe_list_folders", null);
editor.registerCommand("Probe Compact View", "", "probe_compact", null);
editor.registerCommand("Probe Filter Text", "", "probe_filter_text", null);
editor.registerCommand("Probe Stop Workspace", "", "probe_stop", null);
editor.registerCommand("Probe Unknown Target", "", "probe_unknown_target", null);
editor.registerCommand("Probe Unknown Folder", "", "probe_unknown_folder", null);
editor.registerCommand("Probe List Archived", "", "probe_list_archived", null);
editor.registerCommand("Probe Unarchive Missing", "", "probe_unarchive_missing", null);
editor.registerCommand("Probe Unarchive Legacy", "", "probe_unarchive_legacy", null);
// A bare IPv6 literal is a host, not a host with a port. The pending row's
// name is `ssh:<destination>`, which is the only place the parsed
// destination is observable without a host that answers.
registerHandler("probe_ssh_ipv6", async function () {
    const o = orch();
    // Never awaited: the attach will not reach `2001:db8::1` (a reserved
    // documentation prefix), and the row this reads exists as soon as the
    // spec is built. Caught so the eventual rejection is not unhandled,
    // which under `set_panic_on_js_errors` would kill the plugin host.
    o.newWorkspace({ backend: "ssh", host: "2001:db8::1" }).catch(function () {});
    await editor.delay(50);
    const row = o.listWorkspaces().find(function (w: any) { return w.kind === "pending"; });
    report("PROBE_V6 " + (row ? row.name : "none"));
});

// A local create that fails (no such branch to cut the worktree from) leaves
// a row waiting for a retry or a dismiss.
registerHandler("probe_failed_create", async function () {
    try {
        await orch().newWorkspace({ path: editor.getCwd(), branch: "no-such-branch" });
        editor.setStatus("PROBE_CREATE_OK");
    } catch (e: any) {
        editor.setStatus("PROBE_CREATE_FAILED");
    }
});

// A script's create with its own agent, in a folder that is not a repository.
registerHandler("probe_script_agent", async function () {
    const dir = editor.pathJoin(editor.getCwd(), "plain");
    try {
        await orch().newWorkspace({ path: dir, worktree: false, agent: "bash" });
        editor.setStatus("PROBE_AGENT_OK");
    } catch (e: any) {
        editor.setStatus("PROBE_AGENT_FAILED " + e.message);
    }
});

// A script's agent in the current workspace with the Fresh CLI contract
// asked for. `claude` injects it as an `--append-system-prompt` flag, so
// whether it was injected is visible in the argv the agent is launched with.
registerHandler("probe_run_agent_teach", async function () {
    try {
        await orch().runAgent({ agent: "claude", teach: true, wait: false });
        editor.setStatus("PROBE_TEACH_OK");
    } catch (e: any) {
        editor.setStatus("PROBE_TEACH_FAILED " + e.message);
    }
});

// A script's agent in the current workspace, without waiting for it.
registerHandler("probe_script_run_agent", async function () {
    try {
        await orch().runAgent({ agent: "bash", wait: false });
        editor.setStatus("PROBE_RUN_OK");
    } catch (e: any) {
        editor.setStatus("PROBE_RUN_FAILED " + e.message);
    }
});

editor.registerCommand("Probe Failed Create", "", "probe_failed_create", null);
editor.registerCommand("Probe Script Run Agent", "", "probe_script_run_agent", null);
editor.registerCommand("Probe Run Agent Teach", "", "probe_run_agent_teach", null);
editor.registerCommand("Probe Script Agent", "", "probe_script_agent", null);
editor.registerCommand("Probe Ssh No Host", "", "probe_ssh_no_host", null);
editor.registerCommand("Probe Ssh IPv6", "", "probe_ssh_ipv6", null);
"#;

/// A git project with the orchestrator plugin and the API probe installed.
fn setup_project() -> (tempfile::TempDir, PathBuf) {
    fresh::i18n::set_locale("en");

    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("alphaproj");
    fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");
    fs::write(plugins_dir.join("api_probe.ts"), PROBE_PLUGIN).unwrap();
    fs::write(root.join("readme.txt"), "hello\n").unwrap();
    let ok = std::process::Command::new("git")
        .args(["init", "-q"])
        .current_dir(&root)
        .status()
        .unwrap()
        .success();
    assert!(ok);
    (temp_dir, root)
}

/// Like [`harness`], but on a data dir this test knows the path of, so it can
/// plant state the plugin will read back. Returns the project root too.
#[cfg(unix)]
fn harness_with_data_home(
    data_home: &tempfile::TempDir,
) -> (tempfile::TempDir, PathBuf, EditorTestHarness) {
    let (tmp, root) = setup_project();
    let mut h = EditorTestHarness::with_shared_dir_context(
        120,
        32,
        Default::default(),
        root.clone(),
        fresh::config_io::DirectoryContext::for_testing(data_home.path()),
    )
    .unwrap();
    h.render().unwrap();
    (tmp, root, h)
}

/// Write an `archived.json` holding two in-place entries under the
/// per-project directory name a release before `pathStorageKey` used: the
/// path with its separators folded to `_` and a leading one dropped.
///
/// In place (`root` equal to `original_root`) so unarchiving is purely the
/// manifest bookkeeping this is about — no `git worktree move` runs, and the
/// directories need not exist.
#[cfg(unix)]
fn plant_legacy_archive(data_home: &tempfile::TempDir, root: &std::path::Path) {
    let legacy = root
        .to_string_lossy()
        .trim_start_matches(['/', '\\'])
        .replace(['/', '\\'], "_");
    let dir = data_home
        .path()
        .join("data")
        .join("orchestrator")
        .join(legacy);
    fs::create_dir_all(&dir).unwrap();
    let entry = |name: &str, at: &str| {
        let ws = root.join(name);
        serde_json::json!({
            "label": name,
            "root": ws,
            "original_root": ws,
            "branch": name,
            "archived_at": at,
            "repo_root": root,
        })
    };
    let manifest = serde_json::json!({
        "version": 1,
        "sessions": [
            entry("planted-one", "2026-01-02T00:00:00Z"),
            entry("planted-two", "2026-01-01T00:00:00Z"),
        ],
    });
    fs::write(dir.join("archived.json"), manifest.to_string()).unwrap();
}

fn harness() -> (tempfile::TempDir, EditorTestHarness) {
    let (tmp, root) = setup_project();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 32, Default::default(), root).unwrap();
    h.render().unwrap();
    (tmp, h)
}

/// Toggle the dock open and wait for it to render *and* take keyboard focus
/// (the plugin sets focus asynchronously after the mount, so a key dispatched
/// on render alone can land before the dock is listening).
fn open_dock(h: &mut EditorTestHarness) {
    run_command(h, "Orchestrator: Toggle Dock");
    h.wait_until(|h| h.screen_to_string().contains("+ New") && h.editor().is_dock_focused())
        .unwrap();
}

/// Run a command by its palette name.
fn run_command(h: &mut EditorTestHarness, name: &str) {
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text(name).unwrap();
    h.wait_until(|h| h.screen_to_string().contains(name))
        .unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
}

/// The dock's own columns of the screen. The editor beside it carries the
/// project name in its own chrome, so any "the dock does / does not list X"
/// assertion has to be scoped to the dock's column or it reads the editor's
/// tab bar by accident. 32 is inside the dock at this harness width (the
/// responsive default lands at 34 for a 120-column terminal).
fn dock_column(screen: &str) -> String {
    screen
        .lines()
        .map(|l| l.chars().take(32).collect::<String>())
        .collect::<Vec<_>>()
        .join("\n")
}

/// Put the dock in card density through the Menu's "card view" row, so
/// the probe has a density to change from. The menu is closed again after.
fn set_card_view(h: &mut EditorTestHarness) {
    open_dock_menu(h);
    let (vcol, vrow) = h
        .find_text_on_screen("( ) Cards")
        .unwrap_or_else(|| panic!("screen missing '( ) Cards':\n{}", h.screen_to_string()));
    h.mouse_click(vcol + 1, vrow).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("(•) Cards"))
        .unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    // The dock gets the keyboard back a beat after the Menu panel goes.
    h.wait_until(|h| !h.screen_to_string().contains("Machines…") && h.editor().is_dock_focused())
        .unwrap();
}

/// Open the dock header's Menu, which holds the density rows (the
/// applied one wears a `●`), the show switches and the project scope.
fn open_dock_menu(h: &mut EditorTestHarness) {
    let (mcol, mrow) = h
        .find_text_on_screen("Menu ▾")
        .unwrap_or_else(|| panic!("screen missing 'Menu ▾':\n{}", h.screen_to_string()));
    h.mouse_click(mcol, mrow).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Machines…"))
        .unwrap();
}

/// `createFolder` + `moveWorkspace` put the workspace under the folder on the
/// dock — the headless twin of "New Folder…" plus "Move to Folder…".
#[test]
fn create_folder_and_move_workspace_files_the_row_on_the_dock() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);
    // The workspace starts at the top level: no folder on the dock at all.
    h.assert_screen_contains("alphaproj");
    h.assert_screen_not_contains("Reviews");

    run_command(&mut h, "Probe File Under Folder");

    // The folder now renders, and the workspace renders underneath it rather
    // than at the top level.
    h.wait_until(|h| h.screen_to_string().contains("Reviews"))
        .unwrap();
    let screen = h.screen_to_string();
    let dock = dock_column(&screen);
    let folder_row = dock
        .lines()
        .position(|l| l.contains("Reviews"))
        .unwrap_or_else(|| panic!("dock missing 'Reviews':\n{screen}"));
    let ws_row = dock
        .lines()
        .skip(folder_row + 1)
        .position(|l| l.contains("alphaproj"))
        .unwrap_or_else(|| panic!("workspace never rendered below its folder:\n{screen}"));
    // A card is a bordered three-line pill, so "directly under" is a few
    // rows, not one — but it is nowhere near the whole dock.
    assert!(
        ws_row < 6,
        "workspace should sit just under its folder, not {ws_row} rows below:\n{screen}"
    );
    // Nothing is left at the top level above the folder.
    assert!(
        !dock
            .lines()
            .take(folder_row)
            .any(|l| l.contains("alphaproj")),
        "workspace still listed above its folder:\n{screen}"
    );
}

/// `renameWorkspace` relabels the row — the headless twin of "Rename…".
#[test]
fn rename_workspace_relabels_the_row_on_the_dock() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);
    h.assert_screen_contains("alphaproj");
    h.assert_screen_not_contains("RenamedByScript");

    run_command(&mut h, "Probe Rename Workspace");

    h.wait_until(|h| h.screen_to_string().contains("RenamedByScript"))
        .unwrap();
}

/// `getWorkspace` resolves the same workspace by workspace id and by dock
/// name, returns `null` for an id that matches nothing, and
/// explains the badge: the launch workspace has no agent terminal, so it is
/// `idle` under the built-in rules with at least one reason.
#[test]
fn get_workspace_resolves_by_id_and_name_and_explains_the_state() {
    let (_tmp, mut h) = harness();

    run_command(&mut h, "Probe Get Workspace");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_GET "))
        .unwrap();
    // The report lands in the buffer, so the screen row carries the
    // line-number gutter before it; read from the marker on.
    let screen = h.screen_to_string();
    let row = screen.lines().find(|l| l.contains("PROBE_GET ")).unwrap();
    let line = row[row.find("PROBE_GET ").unwrap()..].trim().to_string();
    assert!(
        line.starts_with("PROBE_GET idle idle rules=built-in reasons=")
            && line.contains(" name=true missing=true"),
        "unexpected probe line: {line}"
    );
}

/// Which rule set `getWorkspace().explain` reports, with `rules` planted on
/// disk, where the workspace server reads them.
fn reported_rule_source(rules: &str) -> String {
    let (_tmp, root) = setup_project();
    let data_home = tempfile::tempdir().unwrap();
    let rules_dir = data_home.path().join("data").join("orchestrator");
    fs::create_dir_all(&rules_dir).unwrap();
    fs::write(rules_dir.join("detection-rules.json"), rules).unwrap();

    let dir_context = fresh::config_io::DirectoryContext::for_testing(data_home.path());
    let mut h = EditorTestHarness::create(
        120,
        32,
        crate::common::harness::HarnessOptions::new()
            .with_working_dir(root)
            .with_shared_dir_context(dir_context),
    )
    .unwrap();
    h.render().unwrap();
    h.editor_mut().fire_ready_hook();

    run_command(&mut h, "Probe Get Workspace");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_GET "))
        .unwrap();
    let screen = h.screen_to_string();
    let row = screen.lines().find(|l| l.contains("PROBE_GET ")).unwrap();
    let line = row[row.find("PROBE_GET ").unwrap()..].trim().to_string();
    let at = line.find("rules=").expect("probe reports a rule source");
    line[at + "rules=".len()..]
        .split_whitespace()
        .next()
        .unwrap()
        .to_string()
}

/// **A rules file with no usable rule leaves the built-ins.** The server
/// reads every terminal by these rules, and with `detection_rules_url` they
/// are remote data; its regex engine runs in linear time, so a pattern like
/// `(x+x+)+y` is merely a pattern, but one that does not compile is no rule,
/// and a file of nothing else must not leave nothing detecting.
///
/// **The benign case is half the test, not a courtesy.** Without it the
/// fallback assertion passes whenever the file is not read at all. A test
/// that cannot tell "refused" from "never looked" is not testing anything.
#[test]
fn a_rules_file_with_no_usable_rule_leaves_the_built_ins() {
    assert_eq!(
        reported_rule_source(r#"{"version": 99, "blocked": ["(x+x+)+y"]}"#),
        "file",
        "a usable planted file must be read and reported — if this fails, the \
         plant never arrived and the fallback case below proves nothing",
    );

    assert_eq!(
        reported_rule_source(r#"{"version": 99, "blocked": ["(unclosed"]}"#),
        "built-in",
        "the file's only rule does not compile, so the built-ins must be in \
         force *and* be what is reported",
    );
}

/// `waitForState` returns at once when the state already matches, reports a
/// timeout (rather than throwing) when it never does, and throws for a
/// workspace that does not exist.
#[test]
fn wait_for_state_returns_times_out_and_refuses_unknown_targets() {
    let (_tmp, mut h) = harness();

    run_command(&mut h, "Probe Wait For State");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_WAIT "))
        .unwrap();
    h.assert_screen_contains("PROBE_WAIT idle false then idle true unknown_threw=yes");
}

/// `listFolders` reports what the dock shows, parents before children, with
/// the nesting depth a caller needs to render the tree.
#[test]
fn list_folders_reports_the_tree_the_dock_renders() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe List Folders");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_FOLDERS"))
        .unwrap();
    h.assert_screen_contains("PROBE_FOLDERS 0-Outer/1-Inner");
    // ...and both really are on the dock.
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Outer") && s.contains("Inner")
    })
    .unwrap();
}

/// `setDockView` flips the density the dock's own Menu rows flip.
#[test]
fn set_dock_view_switches_the_dock_to_compact() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);
    // Start from card, so the probe has a density to change.
    set_card_view(&mut h);

    run_command(&mut h, "Probe Compact View");

    open_dock_menu(&mut h);
    h.wait_until(|h| h.screen_to_string().contains("(•) Compact"))
        .unwrap();
    h.assert_screen_not_contains("(•) Cards");
}

/// `setDockFilter` drives the dock's search box: a needle nothing matches
/// empties the list, and the box shows the needle that did it.
#[test]
fn set_dock_filter_narrows_the_dock_list() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);
    h.assert_screen_contains("alphaproj");

    run_command(&mut h, "Probe Filter Text");

    h.wait_until(|h| h.screen_to_string().contains("zzzznomatch"))
        .unwrap();
    let screen = h.screen_to_string();
    // The dock column is the leading ~32 cells of each row; the editor to its
    // right still has the project name in its own chrome, so scope the
    // "no workspace listed" assertion to the dock's own columns.
    let dock: String = screen
        .lines()
        .map(|l| l.chars().take(32).collect::<String>())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(
        !dock.contains("alphaproj"),
        "filtered-out workspace still listed on the dock:\n{screen}"
    );
}

/// Stop is refused for a workspace with no agent process, with the reason —
/// the picker greys the button out, a caller gets an error it can read.
#[test]
fn stop_workspace_refuses_a_workspace_with_no_agent() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe Stop Workspace");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_STOP_"))
        .unwrap();
    h.assert_screen_contains("PROBE_STOP_REFUSED");
    h.assert_screen_contains("no agent process to stop");
}

/// An id that matches no workspace returns `false` rather than throwing —
/// the convention that lets a caller branch without try/catch.
#[test]
fn an_unknown_workspace_id_returns_false_instead_of_throwing() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe Unknown Target");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_UNKNOWN_"))
        .unwrap();
    h.assert_screen_contains("PROBE_UNKNOWN_FALSE");
}

/// An unknown folder id is the other half of that convention: the workspace
/// exists, so a move that cannot be honoured throws instead of quietly
/// filing the row at the top level.
#[test]
fn an_unknown_folder_id_throws_instead_of_filing_at_top_level() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe Unknown Folder");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_FOLDER_"))
        .unwrap();
    h.assert_screen_contains("PROBE_FOLDER_REFUSED");
    h.assert_screen_contains("no such folder");
}

/// `listArchived` answers on a machine that has never archived anything —
/// it walks the per-repo manifest directory, and a missing directory is an
/// empty archive, not a failure.
#[test]
fn list_archived_reports_an_empty_archive_rather_than_failing() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe List Archived");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_ARCHIVED"))
        .unwrap();
    h.assert_screen_contains("PROBE_ARCHIVED 0");
}

/// Unarchiving a name that is not in the archive returns `false` — the same
/// "the thing does not exist" convention the workspace verbs follow, rather
/// than an exception a caller has to distinguish from a real restore failure.
#[test]
fn unarchiving_something_not_archived_returns_false() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe Unarchive Missing");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_UNARCH_"))
        .unwrap();
    h.assert_screen_contains("PROBE_UNARCH_FALSE");
}

/// **An entry is cleared from the manifest it was found in.** The
/// per-project state directory is named by `editor.pathStorageKey()` now, and
/// a project whose archive was written under the older separator-folded name
/// still has it there. Nothing moves it — a worktree is found through git,
/// which records it by absolute path, and every path inside an entry is
/// absolute — so the manifest is read, and written, where it already is.
///
/// Without that, `unarchiveWorkspace` dropped the entry through a path
/// rebuilt from the repo root, i.e. the *new* name's manifest. The restore
/// itself worked, but `scanArchiveManifests` walks every directory and cares
/// nothing for the name, so the old file kept the entry and kept listing a
/// workspace that was already back — and a second unarchive of it failed on a
/// worktree that had moved. Asserted on what the archive lists afterwards,
/// which is the surface a caller sees.
// The directory this plants is the name a previous release gave the project,
// which for a Windows root carried the drive colon — a name Windows cannot
// hold, which is exactly why that release's state was never usable there. So
// there is no legacy directory to find on Windows, and the scenario is a
// POSIX one.
#[cfg(unix)]
#[test]
fn unarchiving_clears_the_entry_from_the_manifest_it_was_found_in() {
    let data_home = tempfile::tempdir().unwrap();
    let (_tmp, root, mut h) = harness_with_data_home(&data_home);
    plant_legacy_archive(&data_home, &root);
    open_dock(&mut h);

    run_command(&mut h, "Probe Unarchive Legacy");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_LEGACY"))
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen.contains("PROBE_LEGACY before=2 ok=true left=planted-two"),
        "a legacy archive is listed, the restored entry leaves the file it was \
         found in, and the other entry stays. Screen:\n{screen}",
    );
}

/// An SSH create with no host is refused with the dialog's own message, and
/// nothing is spawned. The API and the form reach the same validation because
/// they build the spec with the same function.
///
/// The refusal must also leave the plugin host alive. An `async` verb that
/// throws before its first `await` returns an already-rejected promise, and
/// the runtime reports that as an unhandled rejection *even though the caller
/// catches it* — the tracker fires a tick before `await` attaches a handler.
/// Under this harness (`set_panic_on_js_errors`) that kills the plugin thread,
/// so the last step here drives a second command through the plugin and waits
/// for its answer: if the refusal had poisoned the host, nothing would come
/// back.
#[test]
fn an_ssh_create_without_a_host_is_refused_without_killing_the_plugin_host() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe Ssh No Host");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_SSH_"))
        .unwrap();
    h.assert_screen_contains("PROBE_SSH_REFUSED");
    // The dialog's own localized string for the same condition.
    h.assert_screen_contains("a host is required");
    // No pending row appeared on the dock: the refusal happened before any
    // connect was started.
    let screen = h.screen_to_string();
    assert!(
        !dock_column(&screen).contains("ssh:"),
        "a refused ssh create still added a dock row:\n{screen}"
    );

    // The plugin still answers.
    run_command(&mut h, "Probe List Archived");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_ARCHIVED"))
        .unwrap();
}

/// **An IPv6 literal is all colons, so a bare `host:port` split is a guess.**
/// `buildSshSpec` kept its own copy of the parse — `/^(.+):(\d+)$/`, greedy —
/// which reads `2001:db8::1` as the host `2001:db8:` on port 1. The dialog's
/// own parser had already been taught the bracketed form; the copy had not, so
/// the same address was right in the resolved-target note and wrong in the
/// transport built from it, and the connection failure named a host the user
/// never typed.
///
/// The pending row is where the parsed destination surfaces: it is labelled
/// `ssh:<destination>`, and it exists as soon as the spec is built, before
/// anything has tried to connect.
#[test]
fn a_bare_ipv6_host_is_not_split_into_a_host_and_a_port() {
    let (_tmp, mut h) = harness();
    open_dock(&mut h);

    run_command(&mut h, "Probe Ssh IPv6");

    h.wait_until(|h| h.screen_to_string().contains("PROBE_V6 "))
        .unwrap();
    h.assert_screen_contains("PROBE_V6 ssh:2001:db8::1");
}

/// A create that failed waits on the user, and the Workboard's beacon counts
/// it as waiting, so Jump to Attention goes there instead of saying nothing
/// needs you (#3804).
#[test]
fn jump_to_attention_goes_to_a_failed_create() {
    let (_tmp, mut h) = harness();
    let home = h.editor().active_window_id();

    run_command(&mut h, "Probe Failed Create");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_CREATE_"))
        .unwrap();
    h.assert_screen_contains("PROBE_CREATE_FAILED");
    // The failed row's window is not the one the user is in.
    if h.editor().active_window_id() != home {
        h.editor_mut().set_active_window(home.clone());
        h.render().unwrap();
    }

    run_command(&mut h, "Orchestrator: Jump to Attention");
    h.wait_until(|h| h.editor().active_window_id() != home)
        .unwrap();
}

/// A script's `newWorkspace({ agent })` is not the user's choice: the New
/// Workspace dialog still opens on the agent the user last picked (here,
/// none yet), not on the script's `bash` (#3804).
#[test]
fn a_scripts_agent_is_not_the_dialogs_next_default() {
    if portable_pty::native_pty_system()
        .openpty(portable_pty::PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_err()
    {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let (_tmp, mut h) = harness();
    let plain = h.editor().working_dir().join("plain");
    fs::create_dir(&plain).unwrap();

    run_command(&mut h, "Probe Script Agent");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_AGENT_"))
        .unwrap();
    h.assert_screen_contains("PROBE_AGENT_OK");

    run_command(&mut h, "Orchestrator: New Workspace");
    h.wait_until(|h| {
        h.screen_to_string()
            .contains(crate::common::launch_form::FORM_TITLE)
    })
    .unwrap();
    h.assert_screen_contains("Choose an agent");
}

/// The same holds for `runAgent`, which launches through the dialog's own
/// current-workspace path: that path used to save the command as the
/// dialog's next default, so a script's agent became the user's.
#[test]
fn a_scripts_run_agent_is_not_the_dialogs_next_default() {
    if portable_pty::native_pty_system()
        .openpty(portable_pty::PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_err()
    {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let (_tmp, mut h) = harness();

    run_command(&mut h, "Probe Script Run Agent");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_RUN_"))
        .unwrap();
    h.assert_screen_contains("PROBE_RUN_OK");

    run_command(&mut h, "Orchestrator: New Workspace");
    h.wait_until(|h| {
        h.screen_to_string()
            .contains(crate::common::launch_form::FORM_TITLE)
    })
    .unwrap();
    h.assert_screen_contains("Choose an agent");
}

// =============================================================================
// "Teach Fresh CLI" is not injected into an agent that runs on another machine
// (fresh#4057)
// =============================================================================

/// A stand-in `claude` on `$PATH` that writes each of its arguments on its own
/// line and then parks, so the argv it was launched with can be read back from
/// the terminal's transcript. One argument per line because the Fresh CLI
/// contract is two thousand characters and would otherwise wrap the flag that
/// carries it across a line boundary.
///
/// Returns the directory to put first on `$PATH`.
#[cfg(unix)]
fn claude_shim(dir: &std::path::Path) -> PathBuf {
    let bin = dir.join("bin");
    fs::create_dir_all(&bin).unwrap();
    let shim = bin.join("claude");
    fs::write(
        &shim,
        "#!/bin/sh\nfor a in \"$@\"; do echo \"ARG[$a]\"; done\necho READY\nexec cat\n",
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(&shim, fs::Permissions::from_mode(0o755)).unwrap();
    bin
}

/// Install an authority whose integrated terminal is relayed to another machine
/// the way a remote workspace's `ssh -t …` wrapper relays it (`manages_cwd`),
/// while an explicit argv still runs here so the shim can be read back. See
/// `open_form_on_relayed` in `orchestrator_new_dialog.rs` for why it carries a
/// label.
#[cfg(unix)]
fn attach_relaying_authority(h: &mut EditorTestHarness) {
    let authority = fresh::services::authority::Authority::from_plugin_payload(
        fresh::services::authority::AuthorityPayload {
            filesystem: fresh::services::authority::FilesystemSpec::Local,
            spawner: fresh::services::authority::SpawnerSpec::Local,
            terminal_wrapper: fresh::services::authority::TerminalWrapperSpec::Explicit {
                command: "sh".to_string(),
                args: vec!["-l".to_string()],
                manages_cwd: true,
            },
            display_label: "Host: build-01".to_string(),
            place_name: None,
            path_translation: None,
        },
        std::sync::Arc::new(fresh::services::workspace_trust::WorkspaceTrust::permissive()),
        std::sync::Arc::new(fresh::services::env_provider::EnvProvider::inactive()),
    )
    .unwrap();
    h.editor_mut().set_boot_authority(std::sync::Arc::new(
        fresh::services::authority::Connection::plain(authority),
    ));
}

/// Block until the launched agent has announced its whole argv, then return
/// the transcript. Semantic wait, no deadline: the PTY reader thread writes
/// this file on its own, and the shim prints `READY` once it is done.
#[cfg(unix)]
fn launched_argv(h: &EditorTestHarness) -> String {
    let path = {
        let window = h.editor().active_window();
        let terminal_id = window
            .last_focused_terminal()
            .expect("runAgent opens a terminal");
        window
            .terminal_log_files
            .get(&terminal_id)
            .cloned()
            .expect("a spawned terminal records its log file")
    };
    loop {
        let transcript = fs::read_to_string(&path).unwrap_or_default();
        if transcript.contains("READY") {
            return transcript;
        }
        std::thread::yield_now();
    }
}

/// `runAgent({ teach: true })` must not inject the Fresh CLI contract when the
/// agent will run on another machine.
///
/// The contract tells the agent to drive this editor through
/// `"$FRESH_BIN" --cmd …`, and the host hands those variables only to a
/// terminal that runs where the editor does — so on a remote host the agent is
/// briefed to use a socket and a binary that are not on its machine. The
/// dialogue hides its toggle, but a script reaches this launch directly, which
/// is why the gate is on the launch rather than on the control.
#[test]
#[cfg(unix)]
fn run_agent_does_not_teach_the_cli_to_an_agent_that_runs_elsewhere() {
    use portable_pty::{native_pty_system, PtySize};
    if native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_err()
    {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let shims = tempfile::TempDir::new().unwrap();
    let _path = crate::common::global_state::pin_path_with_dir_first(&claude_shim(shims.path()));

    let (_tmp, mut h) = harness();
    attach_relaying_authority(&mut h);

    run_command(&mut h, "Probe Run Agent Teach");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_TEACH_"))
        .unwrap();
    h.assert_screen_contains("PROBE_TEACH_OK");

    let argv = launched_argv(&h);
    assert!(
        !argv.contains("--append-system-prompt"),
        "an agent that runs on another machine must not be taught a CLI it \
         cannot reach from there. Launched as:\n{argv}"
    );
}

/// The other half: an agent that does run here is still taught, so the fix is
/// not "stop teaching".
#[test]
#[cfg(unix)]
fn run_agent_still_teaches_the_cli_to_an_agent_that_runs_here() {
    use portable_pty::{native_pty_system, PtySize};
    if native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_err()
    {
        eprintln!("Skipping: PTY not available");
        return;
    }
    let shims = tempfile::TempDir::new().unwrap();
    let _path = crate::common::global_state::pin_path_with_dir_first(&claude_shim(shims.path()));

    let (_tmp, mut h) = harness();

    run_command(&mut h, "Probe Run Agent Teach");
    h.wait_until(|h| h.screen_to_string().contains("PROBE_TEACH_"))
        .unwrap();
    h.assert_screen_contains("PROBE_TEACH_OK");

    let argv = launched_argv(&h);
    assert!(
        argv.contains("ARG[--append-system-prompt]"),
        "a local agent must still be taught the Fresh CLI. Launched as:\n{argv}"
    );
}
