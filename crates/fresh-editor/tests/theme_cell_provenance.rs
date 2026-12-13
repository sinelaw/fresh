//! The per-cell theme-key map, over cells the inspector cannot be pointed at.
//!
//! **Why this is not an e2e test.** These assertions used to live in
//! `tests/e2e/status_bar_config.rs` and `tests/e2e/issue_2362_replace_toolbar_theme.rs`,
//! where a Ctrl+Right-Click opened the theme inspector on a chrome cell and
//! the test read the key names off the screen. That gesture is gone (#3932)
//! so that a Ctrl+Right-Click reaches the `mouse_click` plugin hook, and the
//! inspector reads the caret's cell now — which can never be a status-bar or
//! toolbar cell. The invariant is therefore no longer visible on screen, and
//! CONTRIBUTING's "E2E Tests Observe, Not Inspect" says that is exactly when
//! it belongs in a test on the component instead of an e2e test with an
//! accessor. So it moved here, out of `tests/e2e/`, rather than staying there
//! and reading editor state.
//!
//! **What it still guards.** `ProvenanceSink` exists because a described
//! surface has no painter, so the inspector went blank over the menu bar, the
//! status bar, the explorer, settings, the popups and the dock as each one
//! crossed (#2362) — "silently, because no test asks the inspector about
//! chrome", as `view::shell::fold` puts it. Nothing user-facing asks about
//! these cells any more, which makes this the only thing keeping the fold
//! honest about them.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, StatusBarConfig, StatusBarElement};
use std::fs;

/// The theme keys the last frame recorded for a cell on the status bar.
fn status_cell_theme_keys(
    harness: &EditorTestHarness,
    col: u16,
) -> (Option<String>, Option<String>) {
    let row = crate::common::harness::layout::status_bar_row(harness.terminal_height()) as u16;
    harness.editor().recorded_theme_keys_at(col, row)
}

/// A status bar showing just the filename on the left and the line-ending and
/// encoding on the right, with a `|` separator so the separator's own cells
/// can be found.
fn status_bar_config() -> Config {
    let mut config = Config::default();
    config.editor.status_bar = StatusBarConfig {
        left: vec![StatusBarElement::Filename],
        right: vec![StatusBarElement::LineEnding, StatusBarElement::Encoding],
        separator: "|".to_string(),
    };
    config
}

/// An element's cells are filed under the bar's own keys, the separator's
/// under the separator's. Both come from the fold's provenance, read off the
/// described runs' theme names.
#[test]
fn the_status_bar_files_its_cells_under_its_own_theme_keys() {
    let mut harness = EditorTestHarness::with_temp_project_and_config(100, 24, status_bar_config())
        .expect("harness");
    let dir = harness.project_dir().unwrap();
    let file = dir.join("named.txt");
    fs::write(&file, "hello\n").unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    let status = harness.get_status_bar();
    let col = |needle: &str| {
        status
            .find(needle)
            .unwrap_or_else(|| panic!("{needle:?} on the bar: {status}")) as u16
    };
    let (name_col, sep_col) = (col("named.txt"), col("LF |") + 3);

    let (fg, bg) = status_cell_theme_keys(&harness, name_col);
    assert_eq!(
        (fg.as_deref(), bg.as_deref()),
        (Some("ui.status_bar_fg"), Some("ui.status_bar_bg")),
        "the filename is painted in the bar's keys"
    );

    let (fg, bg) = status_cell_theme_keys(&harness, sep_col);
    assert_eq!(
        (fg.as_deref(), bg.as_deref()),
        (
            Some("ui.status_separator_fg"),
            Some("ui.status_separator_bg")
        ),
        "the separator is painted in its own keys"
    );
}

/// The search-options toolbar files its cells too — the regression #2362 was
/// filed for. A checked option is painted from the `menu_active_*` pair (the
/// e2e test beside it pins that the pair is what reaches the screen), so that
/// is the pair the cell must be filed under; recording nothing is what made
/// the inspector show a blank `Region:` and a dead button over this toolbar.
#[test]
fn the_search_options_toolbar_files_its_cells_under_its_own_theme_keys() {
    // The Case toggle is preset on, because what this needs is a *checked*
    // option to read the provenance of and the shipped default is off. The
    // theme is irrelevant here — these are key names, not colours; which
    // colours they resolve to is what the e2e test beside it pins.
    let mut config = Config::default();
    config.editor.search.case_sensitive = true;
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(120, 30, config).expect("harness");
    harness.type_text("hello").unwrap();
    harness.render().unwrap();

    // Ctrl+R opens the (non-interactive) Replace command, which shows the
    // toolbar with the Case Sensitive / Whole Word / Regex / Confirm boxes.
    harness
        .send_key(KeyCode::Char('r'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    let (label_col, label_row) = harness
        .find_text_on_screen("Case Sensitive")
        .expect("Case Sensitive label should be on the toolbar");

    let (fg, bg) = harness
        .editor()
        .recorded_theme_keys_at(label_col, label_row);
    assert_eq!(
        (fg.as_deref(), bg.as_deref()),
        (Some("ui.menu_active_fg"), Some("ui.menu_active_bg")),
        "the checked option's cell is filed under the pair that paints it"
    );
}
