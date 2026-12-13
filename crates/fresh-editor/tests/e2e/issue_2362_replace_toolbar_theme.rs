//! Regression tests for issue #2362.
//!
//! Two distinct toolbar/theme-inspector bugs surfaced from the Replace
//! command's search-options toolbar:
//!
//! 1. **Checked checkbox invisible in Dracula.** The "active" (checked)
//!    option style painted `menu_highlight_fg` on `menu_dropdown_bg`. In
//!    themes where those two colors are equal (Dracula: both `[40,42,54]`)
//!    the checked checkbox label rendered fg-on-same-bg and vanished. The
//!    fix uses the `menu_active_fg`/`menu_active_bg` designed pair (the same
//!    `menu_*` family the toolbar already uses for its base and hover states),
//!    which contrasts on every theme.
//!
//! 2. **Theme inspector popup is empty + has a dead button on the toolbar.**
//!    The search-options toolbar didn't record per-cell theme keys, so
//!    inspecting it produced a popup with a blank `Region:` and a
//!    "▶ Open in Theme Editor" button that did nothing. The inspector grew a
//!    fallback for that — an explanatory message, and no button — and this
//!    file asserted it here, on the toolbar.
//!
//!    **The toolbar is no longer that case.** It is a described surface now,
//!    and `FoldProvenance` files every described item's resolved key pair as
//!    the display list is folded (`app/render.rs`), so the cell answers with
//!    the very keys test 1 pins: `ui.menu_active_fg` on `ui.menu_active_bg`.
//!    That assertion lives in `tests/theme_cell_provenance.rs` now, not here:
//!    the inspector stopped being a click (#3932) and reads the caret's cell,
//!    which can never be a toolbar cell, so the keys are no longer visible on
//!    screen and an e2e test is the wrong home for them. What stays here is
//!    the part that *is* on screen — test 1, the rendered colours.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;

/// Open the (non-interactive) Replace command, which shows the search-options
/// toolbar with the Case Sensitive / Whole Word / Regex / Confirm checkboxes.
fn open_replace(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('r'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    // The toolbar should now be on screen with Case Sensitive checked —
    // `dracula_config` presets it on, because what both tests below need
    // is a *checked* option to read the style of, and the shipped default
    // for `editor.search.case_sensitive` is off.
    harness.assert_screen_contains("Case Sensitive");
}

/// Dracula, with the Case toggle preset on so the toolbar shows a checked
/// option the moment Replace opens.
fn dracula_config() -> Config {
    let mut config = Config {
        theme: "dracula".into(),
        ..Default::default()
    };
    config.editor.search.case_sensitive = true;
    config
}

#[test]
fn test_dracula_checked_option_is_visible() {
    let mut harness = EditorTestHarness::with_config(120, 30, dracula_config()).unwrap();

    let (active_fg, active_bg) = {
        let theme = harness.editor().theme();
        (theme.menu_active_fg, theme.menu_active_bg)
    };

    harness.type_text("hello").unwrap();
    harness.render().unwrap();

    open_replace(&mut harness);

    // Case Sensitive is checked by default, so its label is drawn with the
    // "active" style. Locate the label and inspect a cell within it.
    harness.assert_screen_contains("[x] Case Sensitive");
    let (label_col, label_row) = harness
        .find_text_on_screen("Case Sensitive")
        .expect("Case Sensitive label should be on the toolbar");

    let style = harness
        .get_cell_style(label_col, label_row)
        .expect("checked option label cell should have a style");

    // The core regression: a checked option must not be invisible
    // (foreground identical to background).
    assert_ne!(
        style.fg, style.bg,
        "checked Case Sensitive option must not render fg-on-same-bg (invisible); got fg={:?} bg={:?}",
        style.fg, style.bg
    );

    // The checked state uses the theme-designed `menu_active_*` pair.
    assert_eq!(
        style.fg,
        Some(active_fg),
        "checked option fg should be theme.menu_active_fg"
    );
    assert_eq!(
        style.bg,
        Some(active_bg),
        "checked option bg should be theme.menu_active_bg"
    );
}
