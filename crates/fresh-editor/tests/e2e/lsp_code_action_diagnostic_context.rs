//! Regression test for sinelaw/fresh#2212.
//!
//! When the user invokes "Code Actions" at a cursor position covered by an
//! LSP diagnostic, the `textDocument/codeAction` request must carry the
//! matching diagnostic in `context.diagnostics`. Many servers (clangd,
//! eslint, ...) gate quickfix actions on this — sending an empty context
//! produces zero actions and the user sees a misleading "No code actions
//! available".
//!
//! This test wires up a fake LSP server that:
//!   * publishes a diagnostic at line 0, cols 4..5 on `didOpen`, and
//!   * returns a quickfix only when `context.diagnostics` is non-empty.
//!
//! Without the fix the popup never materializes (the server returns `[]`
//! because Fresh sent `"diagnostics": []`). With the fix the popup shows
//! "Remove unused variable".

use crate::common::fake_lsp::FakeLspServer;
use crate::common::harness::EditorTestHarness;
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};

/// An editor on `let x = 5;` with the server's diagnostic on the `x` in.
/// The server and the folder live as long as the returned guards.
fn editor_on_a_diagnostic() -> anyhow::Result<(EditorTestHarness, FakeLspServer, tempfile::TempDir)>
{
    init_tracing_from_env();
    fresh::services::signal_handler::install_signal_handlers();

    let temp_dir = tempfile::tempdir()?;
    let fake_server = FakeLspServer::spawn_with_diagnostic_gated_code_actions(temp_dir.path())?;

    let test_file = temp_dir.path().join("test.rs");
    // "let x = 5;" — the fake LSP flags the `x` at col 4..5.
    std::fs::write(&test_file, "let x = 5;\nfn main() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::diagnostic_gated_code_actions_script_path(temp_dir.path())
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::create(
        120,
        24,
        crate::common::harness::HarnessOptions::new()
            .with_config(config)
            .with_working_dir(temp_dir.path().to_path_buf()),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // Wait for the LSP handshake to complete.
    harness.wait_until(|h| h.editor().active_window().is_lsp_server_ready("rust"))?;

    // Wait for the diagnostic round-trip — the fake server publishes
    // diagnostics on `didOpen`, but it arrives asynchronously.
    harness.wait_until(|h| {
        h.editor()
            .get_stored_diagnostics()
            .values()
            .any(|v| !v.is_empty())
    })?;
    Ok((harness, fake_server, temp_dir))
}

#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn test_code_action_request_includes_overlapping_diagnostic() -> anyhow::Result<()> {
    let (mut harness, _fake_server, _temp_dir) = editor_on_a_diagnostic()?;

    // Cursor starts at (0, 0). Move it to (0, 4) — on the diagnostic.
    for _ in 0..4 {
        harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    }
    harness.render()?;

    // Trigger code actions via the command palette (Alt+. is unreliable on
    // macOS CI terminals — see sibling tests).
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.type_text("Code Actions")?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;

    // With the fix, the diagnostic-gated quickfix appears.
    harness.wait_for_screen_contains("Remove unused variable")?;

    Ok(())
}

/// A right-click on text a server marked opens the code actions for it,
/// from wherever the caret was; one on unmarked text, in the gutter or past
/// the line's end does nothing.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn right_click_on_a_diagnostic_offers_its_code_actions() -> anyhow::Result<()> {
    let (mut harness, _fake_server, _temp_dir) = editor_on_a_diagnostic()?;
    harness.render()?;
    let (col, row) = harness
        .find_text_on_screen("let x")
        .expect("the file is on screen");

    // The `l` of `let`, the gutter, and well past `5;`.
    for elsewhere in [col, 0, col + 40] {
        harness.mouse_right_click(elsewhere, row)?;
        // The caret goes where actions are asked for.
        harness.assert_screen_contains("Ln 1, Col 1 ");
    }

    // Nor from under a prompt, which would keep the keyboard from the menu.
    harness.send_key(KeyCode::Char('f'), KeyModifiers::CONTROL)?;
    harness.mouse_right_click(col + 4, row)?;
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE)?;
    harness.assert_screen_contains("Ln 1, Col 1 ");

    // What is asked about is the marked text, not a selection it is in.
    harness.send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)?;
    harness.mouse_right_click(col + 4, row)?;
    harness.wait_for_screen_contains("Remove unused variable")?;
    harness.assert_screen_contains("Ln 1, Col 5 ");
    Ok(())
}

/// The rows stay under the pointer when the marked text is on an edge row,
/// as they do for a left-click (#3407).
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn right_click_on_a_diagnostic_at_an_edge_row_keeps_the_rows() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let _fake_server = FakeLspServer::spawn_many_diagnostics(temp_dir.path(), 60)?;
    let script = FakeLspServer::many_diagnostics_script_path(temp_dir.path());
    let test_file = temp_dir.path().join("test.rs");
    let text: String = (1..=60).map(|n| format!("item{n:02} here\n")).collect();
    std::fs::write(&test_file, text)?;
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script.to_string_lossy().to_string(),
            enabled: true,
            auto_start: true,
            ..Default::default()
        }]),
    );
    let mut harness = EditorTestHarness::create(
        100,
        24,
        crate::common::harness::HarnessOptions::new()
            .with_config(config)
            .with_working_dir(temp_dir.path().to_path_buf()),
    )?;
    harness.open_file(&test_file)?;
    harness.wait_for_screen_contains("E:60")?;
    let last = (1..=60)
        .rev()
        .find(|n| {
            harness
                .find_text_on_screen(&format!("item{n:02}"))
                .is_some()
        })
        .expect("the file is on screen");
    let at = harness.find_text_on_screen(&format!("item{last:02}"));
    let (col, row) = at.unwrap();
    harness.mouse_right_click(col, row)?;
    harness.assert_screen_contains(&format!("Ln {last}, Col 1 "));
    assert_eq!(harness.find_text_on_screen(&format!("item{last:02}")), at);
    Ok(())
}
