//! Regression tests for issue #3929: the pane control cluster at the right
//! end of a split's tab strip drew its maximize and close buttons in
//! adjacent cells (`□×`), and neither glyph could be changed by a theme —
//! `chrome` had a key for the *tab* close button but none for these two.
//!
//! Both halves are observed on the rendered tab strip row: the cluster now
//! reads `□ ×`, and a theme naming `split_maximize` / `split_restore` /
//! `split_close` is what the row draws.

use crate::common::harness::{layout, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;

/// Split the pane vertically through the command palette, as a user does.
fn split_vertically(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("split vert").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Split pane vertically");
}

/// Maximize the active pane through the command palette.
fn maximize(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("maximize").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Maximized split"))
        .unwrap();
}

/// The tab strip row, where both panes' control clusters are drawn.
fn tab_strip(harness: &EditorTestHarness) -> String {
    harness.screen_row_text(layout::TAB_BAR_ROW as u16)
}

/// A harness whose theme is a user theme file naming `chrome` glyphs, the
/// way the issue reproduces it: `~/.config/fresh/themes/<name>.json` plus a
/// top-level `theme` in the config.
fn harness_with_chrome(
    width: u16,
    height: u16,
    chrome: &str,
) -> (EditorTestHarness, tempfile::TempDir) {
    let temp = tempfile::TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp.path());
    std::fs::create_dir_all(dir_context.themes_dir()).unwrap();
    std::fs::write(
        dir_context.themes_dir().join("probe.json"),
        format!(r#"{{ "name": "probe", "extends": "dark", "chrome": {chrome} }}"#),
    )
    .unwrap();
    let working_dir = temp.path().join("work");
    std::fs::create_dir_all(&working_dir).unwrap();

    // A config of our own opts out of the harness's test defaults, so the
    // one that matters here — animations off, or a render catches a
    // mid-slide frame — is set explicitly.
    let mut config = Config {
        theme: "probe".to_string().into(),
        ..Config::default()
    };
    config.editor.animations = false;
    let harness = EditorTestHarness::create(
        width,
        height,
        HarnessOptions::new()
            .with_config(config)
            .with_shared_dir_context(dir_context)
            .with_working_dir(working_dir),
    )
    .unwrap();
    (harness, temp)
}

/// The two buttons are separated on screen: `□ ×`, not `□×`.
#[test]
fn pane_controls_have_a_gap_between_maximize_and_close() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    split_vertically(&mut harness);

    let row = tab_strip(&harness);
    assert!(
        row.contains("□ ×"),
        "the maximize and close buttons need a cell between them, got {row:?}"
    );
    assert!(
        !row.contains("□×"),
        "the two buttons are still adjacent, got {row:?}"
    );
}

/// A theme's `split_maximize` / `split_close` are what the cluster draws.
#[test]
fn a_theme_changes_the_pane_control_glyphs() {
    let (mut harness, _temp) =
        harness_with_chrome(100, 24, r#"{ "split_maximize": "M", "split_close": "C" }"#);
    split_vertically(&mut harness);

    let row = tab_strip(&harness);
    assert!(
        row.contains("M C"),
        "the theme's split_maximize and split_close should be drawn, got {row:?}"
    );
    assert!(
        !row.contains('□'),
        "the default maximize glyph should be gone, got {row:?}"
    );
}

/// A maximized pane draws the theme's `split_restore`, the second state of
/// the maximize button.
#[test]
fn a_theme_changes_the_restore_glyph_of_a_maximized_pane() {
    let (mut harness, _temp) = harness_with_chrome(
        100,
        24,
        r#"{ "split_maximize": "M", "split_restore": "R", "split_close": "C" }"#,
    );
    split_vertically(&mut harness);
    assert!(
        tab_strip(&harness).contains('M'),
        "an unmaximized pane draws split_maximize"
    );

    maximize(&mut harness);
    let row = tab_strip(&harness);
    assert!(
        row.contains('R'),
        "a maximized pane draws the theme's split_restore, got {row:?}"
    );
    assert!(
        !row.contains('⧉'),
        "the default restore glyph should be gone, got {row:?}"
    );
}
