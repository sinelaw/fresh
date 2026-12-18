//! A link in a popup only goes to the system's opener when it is a web page
//! or a mail address. A hover's markdown is the project's doc comments, not
//! the user's: a `file:` link, a path into the project or a custom URI
//! handler would otherwise run a program on one click.

use crate::common::fake_lsp::FakeLspServer;
use crate::common::harness::EditorTestHarness;

/// The editor with a fake LSP server whose hover links to `url`, the hover
/// showing; with where its link text ("OpenMeLink") is on screen, and the
/// server, kept for the test's length.
fn hover_with_link(
    temp_dir: &tempfile::TempDir,
    url: &str,
) -> anyhow::Result<(EditorTestHarness, (u16, u16), FakeLspServer)> {
    let server = FakeLspServer::spawn_hover_link(temp_dir.path(), url)?;
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "fn example_function() {}\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::hover_link_script_path(temp_dir.path())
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
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;
    harness.open_file(&test_file)?;
    harness.render()?;

    harness.mouse_move(10, 2)?;
    harness.render()?;
    harness.editor_mut().force_check_mouse_hover();
    harness.wait_for_screen_contains("OpenMeLink")?;

    let screen = harness.screen_to_string();
    let at = screen
        .lines()
        .enumerate()
        .find_map(|(row, line)| {
            let byte = line.find("OpenMeLink")?;
            Some((line[..byte].chars().count() as u16 + 2, row as u16))
        })
        .expect("the hover shows its link");
    Ok((harness, at, server))
}

#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn clicking_a_file_link_in_a_hover_does_not_open_it() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let url = "file:///etc/passwd";
    let (mut harness, (col, row), _server) = hover_with_link(&temp_dir, url)?;

    harness.mouse_click(col, row)?;
    harness.render()?;

    let status = harness.get_status_bar();
    assert!(
        status.contains("Not opening") && status.contains(url),
        "the click is refused, and says so: {status:?}"
    );
    assert!(
        !status.contains("Opening:") && !status.contains("Failed to open URL"),
        "the link must not reach the system's opener: {status:?}"
    );
    Ok(())
}

#[test]
#[cfg_attr(
    windows,
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn clicking_a_custom_scheme_link_in_a_hover_does_not_open_it() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let url = "ms-msdt:/id";
    let (mut harness, (col, row), _server) = hover_with_link(&temp_dir, url)?;

    harness.mouse_click(col, row)?;
    harness.render()?;

    let status = harness.get_status_bar();
    assert!(
        status.contains("Not opening") && status.contains(url),
        "the click is refused, and says so: {status:?}"
    );
    Ok(())
}
