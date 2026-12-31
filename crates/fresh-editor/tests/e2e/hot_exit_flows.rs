// End-to-end tests for hot exit UX flows from the hot-exit-improvements-plan.
//
// These tests cover the behavioral flows described in the PRD:
//   Flow A: Launch with no arguments, no session (#1231)
//   Flow B: Launch with file arguments, no session (#1232)
//   Flow C: Session-scoped recovery isolation (#1233)
//   Flow D: CLI files in restored session (#1237)
//   Flow E: Tab order preserved across restart (#1234)
//   Flow F: File changed on disk since hot exit (mtime mismatch)

use crate::common::harness::{layout, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use tempfile::TempDir;

// =========================================================================
// Flow A: Launch with no arguments, no session
// Issue #1231 — workspace restore should NOT leave an extra unnamed buffer
// =========================================================================

/// After workspace restore with no CLI files, there should be no extra
/// "[No Name]" tab alongside the restored file tabs.
#[test]
fn test_flow_a_no_extra_unnamed_buffer_on_workspace_restore() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("main.rs");
    std::fs::write(&file1, "fn main() {}").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open a file, then shut down cleanly
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();
        harness.assert_screen_contains("main.rs");

        harness.shutdown(true).unwrap();
    }

    // Session 2: restore with no CLI files
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Workspace should be restored");
        harness.render().unwrap();

        // The restored file should be present
        harness.assert_screen_contains("main.rs");

        // There should be NO extra unnamed buffer tab
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            !tab_bar.contains("[No Name]"),
            "Workspace restore with no CLI files should not create extra unnamed buffer.\nTab bar: {tab_bar}"
        );
    }
}

/// When workspace restore succeeds, the content of the active buffer
/// should be visible — not an empty unnamed buffer.
#[test]
fn test_flow_a_restored_buffer_content_visible() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("greeting.txt");
    std::fs::write(&file1, "Hello from workspace restore").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open file, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();
        harness.shutdown(true).unwrap();
    }

    // Session 2: verify content is shown
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.startup(true, &[]).unwrap();
        harness.assert_screen_contains("Hello from workspace restore");
    }
}

// =========================================================================
// Flow B: Launch with file arguments + workspace restore
// Issue #1232 — CLI files should be additive, not replace workspace
// =========================================================================

/// When launching with CLI file args and a prior workspace exists,
/// the workspace tabs should be restored AND the CLI file should be opened.
#[test]
fn test_flow_b_cli_files_additive_to_workspace() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file_ws = project_dir.join("workspace_file.txt");
    let file_cli = project_dir.join("cli_file.txt");
    std::fs::write(&file_ws, "I was open in the workspace").unwrap();
    std::fs::write(&file_cli, "I was specified on the CLI").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open workspace_file, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file_ws).unwrap();
        harness.render().unwrap();
        harness.assert_screen_contains("workspace_file.txt");

        harness.shutdown(true).unwrap();
    }

    // Session 2: restore workspace, but also pass cli_file on command line
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness
            .startup(true, std::slice::from_ref(&file_cli))
            .unwrap();
        assert!(restored, "Workspace should be restored");
        harness.render().unwrap();

        // Both tabs should be visible: the workspace file AND the CLI file
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("workspace_file.txt"),
            "Workspace tab should still be present after CLI file open.\nTab bar: {tab_bar}"
        );
        assert!(
            tab_bar.contains("cli_file.txt"),
            "CLI file should be added to tab bar.\nTab bar: {tab_bar}"
        );
    }
}

/// CLI file that is already in the workspace should not create a duplicate tab.
#[test]
fn test_flow_b_cli_file_already_in_workspace_no_duplicate() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("shared.txt");
    std::fs::write(&file1, "Content of shared file").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open the file, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();
        harness.shutdown(true).unwrap();
    }

    // Session 2: restore workspace AND pass same file as CLI arg
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.startup(true, std::slice::from_ref(&file1)).unwrap();
        harness.render().unwrap();

        // There should be exactly one tab for shared.txt, no duplicates.
        // Duplicate tabs would show "shared.txt 1" and "shared.txt 2".
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("shared.txt"),
            "shared.txt should be in tab bar.\nTab bar: {tab_bar}"
        );
        assert!(
            !tab_bar.contains("shared.txt 2"),
            "File already in workspace should not create a duplicate tab.\nTab bar: {tab_bar}"
        );
    }
}

/// Hot exit recovery of unsaved changes should still work when CLI files are specified.
#[test]
fn test_flow_b_hot_exit_recovery_with_cli_files() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file_modified = project_dir.join("modified.txt");
    let file_cli = project_dir.join("extra.txt");
    std::fs::write(&file_modified, "original").unwrap();
    std::fs::write(&file_cli, "extra file content").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: modify a file, shut down (hot exit saves the changes)
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file_modified).unwrap();
        harness.render().unwrap();

        // Modify the buffer
        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        harness.type_text(" UNSAVED").unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Verify original file on disk is unchanged
    assert_eq!(std::fs::read_to_string(&file_modified).unwrap(), "original");

    // Session 2: restore with CLI file — unsaved changes should still be recovered
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness
            .startup(true, std::slice::from_ref(&file_cli))
            .unwrap();
        harness.render().unwrap();

        // The unsaved change should have been recovered
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("modified.txt"),
            "Modified file should be restored from workspace.\nTab bar: {tab_bar}"
        );
        assert!(
            tab_bar.contains("extra.txt"),
            "CLI file should also be present.\nTab bar: {tab_bar}"
        );
    }
}

// =========================================================================
// Flow C: Session-scoped recovery isolation
// Issue #1233 — different sessions should have independent recovery state
// =========================================================================

/// Two separate sessions should not interfere with each other's hot exit state.
/// Session A's dirty buffers should not appear in session B, and vice versa.
///
/// Currently fails because recovery storage is global, not session-scoped (#1233).
/// Will pass after implementing session-scoped recovery (Phase 2 of the plan).
///
/// Both sessions run with `editor.restore_previous_session = false` so this
/// isolates *recovery*, which is what it is about. Workspaces are one shared set
/// — a daemon is a host for them, not the owner of a private copy — so two
/// daemons over one project directory legitimately restore the same layout, and
/// asserting recovery isolation through the workspace layout would just be
/// re-testing the old partitioned store. Hot-exit content is still restored with
/// session restore off (the documented `--no-restore` behaviour), which is
/// exactly the state under test.
#[test]
fn test_flow_c_session_scoped_recovery_isolation() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file_a = project_dir.join("session_a_file.txt");
    let file_b = project_dir.join("session_b_file.txt");
    std::fs::write(&file_a, "Session A content").unwrap();
    std::fs::write(&file_b, "Session B content").unwrap();

    // Use separate dir contexts to simulate separate sessions. No plugins:
    // this is about recovery storage, and the embedded set would start ~60
    // plugins in each of the four editors below, each one more source of
    // async work for every key press and every teardown to wait out.
    let dir_context_a = DirectoryContext::for_testing(&temp_dir.path().join("session_a"));
    let dir_context_b = DirectoryContext::for_testing(&temp_dir.path().join("session_b"));

    // Session A: open and modify a file, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context_a.clone())
                .with_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness
            .editor_mut()
            .set_session_name(Some("session_a".into()));
        harness.open_file(&file_a).unwrap();
        harness.render().unwrap();

        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        harness.type_text(" MODIFIED_A").unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Session B: open a different file, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context_b.clone())
                .with_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness
            .editor_mut()
            .set_session_name(Some("session_b".into()));
        harness.open_file(&file_b).unwrap();
        harness.render().unwrap();

        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        harness.type_text(" MODIFIED_B").unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Restore session A: should see A's file, NOT B's
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context_a.clone())
                .with_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness
            .editor_mut()
            .set_session_name(Some("session_a".into()));
        harness.startup(false, &[]).unwrap();
        harness.render().unwrap();

        harness.assert_screen_contains("MODIFIED_A");
        harness.assert_screen_not_contains("MODIFIED_B");
        harness.assert_screen_not_contains("session_b_file.txt");
    }

    // Restore session B: should see B's file, NOT A's
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context_b.clone())
                .with_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness
            .editor_mut()
            .set_session_name(Some("session_b".into()));
        harness.startup(false, &[]).unwrap();
        harness.render().unwrap();

        harness.assert_screen_contains("MODIFIED_B");
        harness.assert_screen_not_contains("MODIFIED_A");
        harness.assert_screen_not_contains("session_a_file.txt");
    }
}

// =========================================================================
// Flow D: CLI files in a restored session
// Issue #1237 — `fresh -a session file.txt` should add to restored session
// =========================================================================

/// When a named session is restored with CLI file args, the session workspace
/// tabs should remain and the CLI file should be added and focused.
#[test]
fn test_flow_d_cli_files_added_to_restored_session() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file_session = project_dir.join("session_file.txt");
    let file_cli = project_dir.join("cli_opened.txt");
    std::fs::write(&file_session, "Part of the session").unwrap();
    std::fs::write(&file_cli, "Opened via CLI").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open file in session, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file_session).unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Session 2: restore session but also open a CLI file (simulates `fresh -a mysession file.txt`)
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        let restored = harness
            .startup(true, std::slice::from_ref(&file_cli))
            .unwrap();
        assert!(restored, "Session workspace should be restored");
        harness.render().unwrap();

        // Both tabs should exist
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("session_file.txt"),
            "Session file should be present after restore.\nTab bar: {tab_bar}"
        );
        assert!(
            tab_bar.contains("cli_opened.txt"),
            "CLI file should be opened in the session.\nTab bar: {tab_bar}"
        );

        // The CLI file content should be visible (it should be the active buffer)
        harness.assert_screen_contains("Opened via CLI");
    }
}

// =========================================================================
// Flow E: Tab order preserved across restart
// Issue #1234 — tabs should appear in the same order after restore
// =========================================================================

/// Open multiple files, verify their order in the tab bar survives a
/// shutdown → restore cycle.
#[test]
fn test_flow_e_tab_order_preserved_across_restart() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    // Create files with alphabetically-unrelated names so we can detect ordering
    let file_alpha = project_dir.join("alpha.txt");
    let file_beta = project_dir.join("beta.txt");
    let file_gamma = project_dir.join("gamma.txt");
    std::fs::write(&file_alpha, "A").unwrap();
    std::fs::write(&file_beta, "B").unwrap();
    std::fs::write(&file_gamma, "C").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open files in a specific order: beta, gamma, alpha
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);

        harness.open_file(&file_beta).unwrap();
        harness.open_file(&file_gamma).unwrap();
        harness.open_file(&file_alpha).unwrap();
        harness.render().unwrap();

        // Verify initial order
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        let pos_beta = tab_bar
            .find("beta.txt")
            .expect("beta.txt should be in tab bar");
        let pos_gamma = tab_bar
            .find("gamma.txt")
            .expect("gamma.txt should be in tab bar");
        let pos_alpha = tab_bar
            .find("alpha.txt")
            .expect("alpha.txt should be in tab bar");
        assert!(
            pos_beta < pos_gamma && pos_gamma < pos_alpha,
            "Initial order should be beta, gamma, alpha.\nTab bar: {tab_bar}"
        );

        harness.shutdown(true).unwrap();
    }

    // Session 2: verify the same order is restored
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Workspace should be restored");
        harness.render().unwrap();

        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        let pos_beta = tab_bar
            .find("beta.txt")
            .expect("beta.txt should be in restored tab bar");
        let pos_gamma = tab_bar
            .find("gamma.txt")
            .expect("gamma.txt should be in restored tab bar");
        let pos_alpha = tab_bar
            .find("alpha.txt")
            .expect("alpha.txt should be in restored tab bar");
        assert!(
            pos_beta < pos_gamma && pos_gamma < pos_alpha,
            "Restored tab order should match original: beta, gamma, alpha.\nTab bar: {tab_bar}"
        );
    }
}

/// Active tab should be preserved across restart.
#[test]
fn test_flow_e_active_tab_preserved_across_restart() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("first.txt");
    let file2 = project_dir.join("second.txt");
    std::fs::write(&file1, "First file content").unwrap();
    std::fs::write(&file2, "Second file content").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open two files, switch to the first one, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file1).unwrap();
        harness.open_file(&file2).unwrap();

        // Switch back to first tab (Ctrl+Shift+Tab or similar)
        // Use direct open_file to focus it
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();

        // Verify first file is active (its content should be visible)
        harness.assert_screen_contains("First file content");

        harness.shutdown(true).unwrap();
    }

    // Session 2: the first file should still be active
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Workspace should be restored");
        harness.render().unwrap();

        // The active buffer should be the first file
        harness.assert_screen_contains("First file content");
    }
}

// =========================================================================
// Flow F: File changed on disk since hot exit (mtime mismatch)
// =========================================================================

/// When a file is modified on disk between shutdown and restore, the unsaved
/// version must neither overwrite the newer file nor be dropped: the file
/// shows what is on disk, and the unsaved version comes back beside it as an
/// unsaved copy.
#[test]
fn test_flow_f_mtime_mismatch_skips_recovery() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("changing.txt");
    std::fs::write(&file1, "original on disk").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open file, make unsaved edits, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();

        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        harness.type_text(" UNSAVED_EDIT").unwrap();
        harness.render().unwrap();
        harness.assert_screen_contains("UNSAVED_EDIT");

        harness.shutdown(true).unwrap();
    }

    // Modify the file on disk AFTER shutdown (simulate external edit)
    // Sleep >1s to ensure mtime (stored as whole seconds) changes
    std::thread::sleep(std::time::Duration::from_millis(1100));
    std::fs::write(&file1, "externally modified on disk").unwrap();

    // Session 2: restore — the unsaved edit should NOT be applied
    // because the file changed on disk
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.startup(true, &[]).unwrap();
        harness.render().unwrap();

        // The unsaved version is back, as a copy beside the file
        harness.assert_screen_contains("changing.txt (unsaved copy)");
        harness.assert_screen_contains("original on disk UNSAVED_EDIT");

        // The file itself shows the new on-disk content, not the stale recovery
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();
        harness.assert_screen_contains("externally modified on disk");
        harness.assert_screen_not_contains("UNSAVED_EDIT");
    }
}

/// The same file opened by itself (`fresh FILE`), from another folder: the
/// file is in front, its unsaved version in a tab beside it, that time and
/// the next.
#[test]
fn a_file_changed_on_disk_opens_with_its_unsaved_copy_beside_it() {
    let sandbox = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(sandbox.path());
    let (project, other) = (sandbox.path().join("project"), sandbox.path().join("other"));
    for dir in [&project, &other] {
        std::fs::create_dir(dir).unwrap();
    }
    let file = project.join("changing.txt");
    std::fs::write(&file, "original on disk").unwrap();
    let start = |dir: &std::path::Path| {
        let mut config = Config::default();
        config.editor.hot_exit = true;
        config.editor.animations = false;
        EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(dir.to_path_buf())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap()
    };
    let launch = |dir: &std::path::Path| {
        let mut harness = start(dir);
        harness.open_file(&file).unwrap();
        harness.render().unwrap();
        harness
    };

    let mut harness = launch(&project);
    harness.type_text("UNSAVED_EDIT ").unwrap();
    harness.shutdown(true).unwrap();
    drop(harness);

    // Dated a while on: a change is told by the modification time, in whole
    // seconds
    std::fs::write(&file, "externally modified on disk").unwrap();
    let later = std::time::SystemTime::now() + std::time::Duration::from_secs(5);
    let written = std::fs::File::options().write(true).open(&file).unwrap();
    written.set_modified(later).unwrap();

    for _ in 0..2 {
        let mut harness = launch(&other);
        harness.assert_screen_contains("changing.txt (unsaved copy)");
        harness.assert_screen_contains("externally modified on disk");
        harness
            .send_key(KeyCode::PageDown, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
        harness.assert_screen_contains("UNSAVED_EDIT original on disk");
        harness.shutdown(true).unwrap();
    }

    // And with no file named and nothing else restored (`--no-restore`), in
    // the folder whose workspace opened it last: it is that one's work now
    for _ in 0..2 {
        let mut harness = start(&other);
        harness.startup(false, &[]).unwrap();
        harness.render().unwrap();
        harness.assert_screen_contains("changing.txt (unsaved copy)");
        harness.assert_screen_contains("UNSAVED_EDIT original on disk");
        harness.shutdown(true).unwrap();
    }
}

// =========================================================================
// Additional edge case tests
// =========================================================================

/// Multiple unnamed buffers should all be preserved across hot exit.
#[test]
fn test_multiple_unnamed_buffers_preserved() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: create two unnamed buffers with content
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);

        // First unnamed buffer
        harness.new_buffer().unwrap();
        harness.type_text("Scratch buffer one").unwrap();
        harness.render().unwrap();

        // Second unnamed buffer
        harness.new_buffer().unwrap();
        harness.type_text("Scratch buffer two").unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Session 2: both unnamed buffers should be restored
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Workspace should be restored");
        harness.render().unwrap();

        // At least one unnamed buffer should be visible
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("[No Name]"),
            "Unnamed buffers should be restored.\nTab bar: {tab_bar}"
        );

        // Check one of the buffer contents is visible
        let screen = harness.screen_to_string();
        let has_one = screen.contains("Scratch buffer one");
        let has_two = screen.contains("Scratch buffer two");
        assert!(
            has_one || has_two,
            "At least one unnamed buffer's content should be visible.\nScreen:\n{screen}"
        );
    }
}

/// Hot exit disabled: modified buffers the user discards at the quit prompt
/// are not recovered. Discarding is the user's choice to make; an exit that
/// asks nothing keeps the work (see `recovery_across_launch_modes`).
#[test]
fn test_hot_exit_disabled_no_recovery() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("no_recover.txt");
    std::fs::write(&file1, "original").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: modify file with hot_exit DISABLED, shut down
    {
        let mut config = Config::default();
        config.editor.hot_exit = false;
        // hot_exit = false also disables unnamed buffer persistence

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        // Not a daemon session: there Ctrl+Q first asks Detach or Quit
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();

        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        harness.type_text(" SHOULD_NOT_RECOVER").unwrap();
        harness.render().unwrap();

        harness
            .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
        harness
            .send_key(KeyCode::Char('d'), KeyModifiers::NONE)
            .unwrap();
        harness.render().unwrap();
        assert!(harness.should_quit(), "Discard and Quit quits");

        harness.shutdown(true).unwrap();
    }

    // Session 2: restore — the discarded edit left no recovery data
    {
        let mut config = Config::default();
        config.editor.hot_exit = false;
        // hot_exit = false also disables unnamed buffer persistence

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.startup(true, &[]).unwrap();
        harness.render().unwrap();

        // The unsaved edit should NOT have been recovered
        harness.assert_screen_not_contains("SHOULD_NOT_RECOVER");
    }
}

// =========================================================================
// Undo after hot exit recovery should not clear modified flag
// =========================================================================

/// After hot exit recovery, the buffer's modified flag must remain set even
/// after pressing undo. Previously, the event log's saved_at_index was left
/// at 0 after recovery, causing undo to incorrectly clear the modified flag.
#[test]
fn test_undo_after_hot_exit_recovery_keeps_modified_flag() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();

    let file1 = project_dir.join("test.txt");
    std::fs::write(&file1, "original content").unwrap();

    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Session 1: open file, make an edit, then hot-exit
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.editor_mut().set_session_mode(true);
        harness.open_file(&file1).unwrap();
        harness.render().unwrap();

        // Type some text to create a modification
        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        harness.type_text(" EDITED").unwrap();
        harness.render().unwrap();

        // Tab bar should show modified indicator
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains('*'),
            "Tab should show modified indicator after editing.\nTab bar: {tab_bar}"
        );

        // Shutdown with hot exit (preserves unsaved changes)
        harness.shutdown(true).unwrap();
    }

    // Session 2: restore workspace, then press undo
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Workspace should be restored");
        harness.render().unwrap();

        // Tab bar should show modified indicator after recovery
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains('*'),
            "Tab should show modified indicator after hot exit recovery.\nTab bar: {tab_bar}"
        );

        // Verify recovered content is present
        harness.assert_screen_contains("EDITED");

        // Press undo — this should NOT clear the modified indicator,
        // because the recovered content still differs from the on-disk file
        harness
            .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        // The tab bar should STILL show the modified indicator
        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains('*'),
            "Tab should still show modified indicator after undo following hot exit recovery.\nTab bar: {tab_bar}"
        );

        // The recovered content should still be visible (undo had nothing to undo)
        harness.assert_screen_contains("EDITED");
    }
}

// =========================================================================
// Issue #1550 — Hot exit data must not be lost when fresh is also used in
// another folder.
//
// Standalone (non-session) Fresh launches share a single user data dir, but
// each working directory has its own workspace file. Before the fix, all
// folders also shared a single flat recovery directory, so when folder B's
// editor exited it deleted the unnamed-buffer recovery files belonging to
// folder A. Folder A's saved files were still listed in its workspace, but
// the unnamed buffer they referenced was gone — exactly the symptom in the
// bug report.
//
// The fix scopes the standalone-mode recovery directory by working_dir
// (`recovery/default/{cwd_hash}/`), so each folder's exit only touches its
// own recovery files.
// =========================================================================

/// After exiting Fresh in folder A and then opening / closing it in folder B,
/// the unsaved unnamed buffer from folder A must still be restorable.
#[test]
fn test_unnamed_buffer_survives_use_in_another_folder() {
    let temp_dir = TempDir::new().unwrap();
    let folder_a = temp_dir.path().join("folder_a");
    let folder_b = temp_dir.path().join("folder_b");
    std::fs::create_dir(&folder_a).unwrap();
    std::fs::create_dir(&folder_b).unwrap();

    // Single shared dir context — represents the same user/installation
    // running Fresh in two different working directories.
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Folder A: full startup → unnamed buffer with content → shutdown.
    // Calling `startup` is what arms the recovery session lock so that the
    // matching `shutdown` actually performs the cleanup that historically
    // deleted other folders' recovery files.
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(folder_a.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.startup(true, &[]).unwrap();
        harness.new_buffer().unwrap();
        harness.type_text("FOLDER_A_UNSAVED").unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Folder B: same dance with different content. With a global recovery
    // directory, this shutdown wipes folder A's unnamed-buffer recovery file.
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(folder_b.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        harness.startup(true, &[]).unwrap();
        harness.new_buffer().unwrap();
        harness.type_text("FOLDER_B_UNSAVED").unwrap();
        harness.render().unwrap();

        harness.shutdown(true).unwrap();
    }

    // Re-open folder A: the unnamed buffer should still be there with its
    // unsaved content. Without the per-CWD recovery scope this fails because
    // folder B's shutdown wiped folder A's recovery files.
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(folder_a.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Folder A workspace should be restored");
        harness.render().unwrap();

        harness.assert_screen_contains("FOLDER_A_UNSAVED");
        harness.assert_screen_not_contains("FOLDER_B_UNSAVED");
    }

    // Sanity-check the symmetric case too: folder B's unnamed buffer must
    // also still be intact.
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;

        let mut harness = EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(folder_b.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap();

        let restored = harness.startup(true, &[]).unwrap();
        assert!(restored, "Folder B workspace should be restored");
        harness.render().unwrap();

        harness.assert_screen_contains("FOLDER_B_UNSAVED");
        harness.assert_screen_not_contains("FOLDER_A_UNSAVED");
    }
}

/// **Restoring hot-exit content without the session adds no empty tab**
/// (issue #3401). After "Quit (recoverable)" with an unnamed buffer,
/// `fresh a.txt` skips the session restore but brings the buffer back — into
/// a new buffer beside the launch's own empty scratch buffer, leaving an
/// extra, empty "[No Name] 1".
#[test]
fn test_hot_exit_restore_without_session_reuses_the_scratch_buffer() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let file = project_dir.join("a.txt");
    std::fs::write(&file, "original\n").unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());
    let harness_for = |config: Config| {
        EditorTestHarness::create(
            120,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap()
    };

    // Session 1: an unnamed buffer with text; quit keeping it for hot exit.
    // (An edited file restored *before* it would take over the scratch buffer
    // itself and hide the bug, and the restore order is the recovery
    // directory's, so the file is left unedited to keep this deterministic.)
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;
        let mut harness = harness_for(config);
        harness.editor_mut().set_session_mode(true);
        harness.new_buffer().unwrap();
        harness.type_text("scratch notes").unwrap();
        harness.open_file(&file).unwrap();
        harness.render().unwrap();
        harness.shutdown(true).unwrap();
    }

    // Session 2: `fresh a.txt` — file arguments skip the session restore
    // (`skip_session_restore_when_files_passed`), which is the same branch
    // `restore_previous_session = false` takes; hot-exit content still
    // comes back.
    {
        let mut config = Config::default();
        config.editor.hot_exit = true;
        config.editor.restore_previous_session = false;
        let mut harness = harness_for(config);
        harness.startup(true, std::slice::from_ref(&file)).unwrap();
        harness.render().unwrap();

        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("a.txt"),
            "the file argument is open.\nTab bar: {tab_bar}"
        );
        assert_eq!(
            tab_bar.matches("[No Name]").count(),
            1,
            "only the restored unnamed buffer, no empty one beside it.\nTab bar: {tab_bar}"
        );
        assert!(
            tab_bar.contains("[No Name] 1*") || tab_bar.contains("[No Name]*"),
            "and that one is the restored, modified buffer.\nTab bar: {tab_bar}"
        );
    }
}

/// **A restored unnamed buffer follows the `editor.*` display settings**
/// (issue #3426). A file buffer is stamped with them as `open_file_internal`
/// opens it, but an unnamed (hot-exit) buffer never passes that way: the
/// workspace restore seeds its view state itself, and used to leave it on
/// `BufferViewState::new`'s hard-coded defaults — so a restored `[No Name]`
/// buffer highlighted the current line and drew a line-number gutter whatever
/// the config said.
#[test]
fn test_restored_unnamed_buffer_follows_display_config() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Every display default flipped away from the value
    // `BufferViewState::new` hard-codes, so a view state that missed the
    // stamp is unmistakable rather than accidentally right.
    let config = || {
        let mut config = Config::default();
        config.editor.hot_exit = true;
        config.editor.highlight_current_line = false;
        config.editor.line_numbers = false;
        config.editor.rulers = vec![80];
        // This test reads a single settled frame; a mid-slide open frame could
        // still carry a current-line background (see
        // `rendering::test_current_line_highlight_spans_full_width`).
        config.editor.animations = false;
        config
    };
    let harness_for = |config: Config| {
        EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap()
    };

    // Session 1: an unnamed buffer with content, kept for hot exit.
    {
        let mut harness = harness_for(config());
        harness.editor_mut().set_session_mode(true);
        harness.new_buffer().unwrap();
        harness.type_text("scratch notes").unwrap();
        harness.render().unwrap();
        harness.shutdown(true).unwrap();
    }

    // Session 2: the restored buffer's view state carries the config.
    {
        let mut harness = harness_for(config());
        assert!(
            harness.startup(true, &[]).unwrap(),
            "the saved workspace should restore"
        );
        harness.render().unwrap();

        let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
        assert!(
            tab_bar.contains("[No Name]*"),
            "the restored, modified unnamed buffer is the tab.\nTab bar: {tab_bar}"
        );

        let window = harness.editor().active_window();
        let (mgr, view_states) = window.buffers.splits().unwrap();
        let view = view_states
            .get(&mgr.active_split())
            .unwrap()
            .buffer_tab_state();
        assert!(
            !view.highlight_current_line,
            "highlight_current_line: false must survive the restore"
        );
        assert!(
            !view.show_line_numbers,
            "line_numbers: false must survive the restore"
        );
        assert_eq!(
            view.rulers,
            vec![80],
            "the configured rulers must survive the restore"
        );

        // …and the frame agrees: the flag is what the renderer reads, so prove
        // the paint rather than only the state it paints from. Compared row to
        // row at one column, which needs no theme colour: with the highlight
        // off the cursor's row has the same background as any other.
        let (content_row, _) = harness.content_area_rows();
        let cursor_row_bg = harness
            .get_cell_style(2, content_row as u16)
            .expect("cursor row cell")
            .bg;
        let other_row_bg = harness
            .get_cell_style(2, content_row as u16 + 1)
            .expect("next row cell")
            .bg;
        assert_eq!(
            cursor_row_bg, other_row_bg,
            "with the highlight off the cursor's row must paint like the rest"
        );
    }
}

/// **A per-buffer pin still wins over the config after a restore** — the other
/// half of the seeding the test above covers (#3426). `apply_config_defaults`
/// keeps a field whose override is set, so stamping the config onto a restored
/// view state must not undo "Toggle Current Line Highlight (Current Buffer)".
#[test]
fn test_restored_unnamed_buffer_keeps_its_per_buffer_pin() {
    let temp_dir = TempDir::new().unwrap();
    let project_dir = temp_dir.path().join("project");
    std::fs::create_dir(&project_dir).unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    let config = || {
        let mut config = Config::default();
        config.editor.hot_exit = true;
        // Off globally, so a pin that survives is the only way the restored
        // buffer can come back highlighting its current line.
        config.editor.highlight_current_line = false;
        config
    };
    let harness_for = |config: Config| {
        EditorTestHarness::create(
            100,
            24,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(project_dir.clone())
                .with_shared_dir_context(dir_context.clone())
                .without_empty_plugins_dir(),
        )
        .unwrap()
    };

    // Session 1: an unnamed buffer, pinned to highlight against the global
    // default, kept for hot exit.
    {
        let mut harness = harness_for(config());
        harness.editor_mut().set_session_mode(true);
        harness.new_buffer().unwrap();
        harness.type_text("scratch notes").unwrap();
        harness
            .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
        harness
            .type_text("Toggle Current Line Highlight (Current Buffer)")
            .unwrap();
        harness.render().unwrap();
        harness
            .send_key(KeyCode::Enter, KeyModifiers::NONE)
            .unwrap();
        harness.render().unwrap();

        let window = harness.editor().active_window();
        let (mgr, view_states) = window.buffers.splits().unwrap();
        let view = view_states
            .get(&mgr.active_split())
            .unwrap()
            .buffer_tab_state();
        assert_eq!(
            view.highlight_current_line_override,
            Some(true),
            "the palette command should pin the highlight on for this buffer"
        );

        harness.shutdown(true).unwrap();
    }

    // Session 2: the pin comes back, and the config stamp leaves it alone.
    {
        let mut harness = harness_for(config());
        assert!(
            harness.startup(true, &[]).unwrap(),
            "the saved workspace should restore"
        );
        harness.render().unwrap();

        let window = harness.editor().active_window();
        let (mgr, view_states) = window.buffers.splits().unwrap();
        let view = view_states
            .get(&mgr.active_split())
            .unwrap()
            .buffer_tab_state();
        assert_eq!(
            view.highlight_current_line_override,
            Some(true),
            "the per-buffer pin must survive the restore"
        );
        assert!(
            view.highlight_current_line,
            "and must win over the global default the restore stamps"
        );
    }
}
