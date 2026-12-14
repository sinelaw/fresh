//! The frame's first row keeps columns free for the GUI's integrated title
//! bar (Windows): the logo at the left end, the caption buttons at the right.
//! Whatever is on that row — the menu bar, or with it hidden the corner
//! panes' tab strips — lays out between them, and the editor reports what it
//! kept so the window can fall back to its system frame.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::view::shell::title_bar::TitleBarInsets;

const WANT: TitleBarInsets = TitleBarInsets { left: 4, right: 15 };

fn row0(h: &EditorTestHarness) -> Vec<String> {
    let width = h.buffer().area.width;
    (0..width)
        .map(|x| h.get_cell(x, 0).unwrap_or_default())
        .collect()
}

fn blank(cells: &[String]) -> bool {
    cells.iter().all(|c| c.trim().is_empty())
}

fn assert_ends_free(h: &EditorTestHarness, left: usize, right: usize) {
    let row = row0(h);
    let n = row.len();
    assert!(
        blank(&row[..left]) && blank(&row[n - right..]),
        "row 0 should keep {left} | {right} columns free: {:?}",
        row.concat()
    );
    assert!(
        !blank(&row[left..n - right]),
        "row 0 should still show its content: {:?}",
        row.concat()
    );
}

#[test]
fn nothing_asked_nothing_changes() {
    let mut h = EditorTestHarness::new(100, 24).unwrap();
    h.render().unwrap();
    let before = h.screen_row_text(0);
    h.editor_mut().set_title_bar_want(None);
    h.render().unwrap();
    assert_eq!(h.screen_row_text(0), before);
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), None);
    assert!(before.trim_start().starts_with("File"), "{before:?}");
}

#[test]
fn the_menu_bar_starts_after_the_logo_and_ends_before_the_buttons() {
    let mut h = EditorTestHarness::new(100, 24).unwrap();
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), Some(WANT));
    assert_ends_free(&h, 4, 15);
    // The labels moved right by the logo's columns.
    let row = h.screen_row_text(0);
    assert_eq!(row.find("File"), Some(4 + 1), "{row:?}");
}

#[test]
fn with_the_menu_hidden_the_tab_strip_takes_the_title_bar() {
    let mut h = EditorTestHarness::new(100, 24).unwrap();
    h.editor_mut().toggle_menu_bar();
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), Some(WANT));
    assert_ends_free(&h, 4, 15);
    // Row 0 is the tab strip now, not the menu.
    assert!(!h.screen_row_text(0).contains("Edit"));

    // Side by side: the left pane's strip keeps the logo's columns, the
    // right pane's the buttons'.
    h.editor_mut().split_pane_vertical();
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), Some(WANT));
    assert_ends_free(&h, 4, 15);

    // Alt shows the menu transiently: it takes the notch over, so the
    // window keeps its integrated caption throughout.
    h.send_key(KeyCode::Char('f'), KeyModifiers::ALT).unwrap();
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), Some(WANT));
    assert_ends_free(&h, 4, 15);
    assert!(h.screen_row_text(0).contains("Edit"));
}

#[test]
fn with_neither_menu_nor_tabs_the_window_keeps_its_caption() {
    let mut h = EditorTestHarness::new(100, 24).unwrap();
    h.editor_mut().toggle_menu_bar();
    h.editor_mut().toggle_tab_bar();
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), None);
}

#[test]
fn a_left_sidebar_gives_up_the_logo_columns() {
    let mut h = EditorTestHarness::with_temp_project(100, 24).unwrap();
    h.editor_mut().toggle_menu_bar();
    h.editor_mut().toggle_file_explorer();
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), Some(WANT));
    // The header's box border still runs under the logo's columns (the
    // window blanks them before it draws the logo), but its title moved
    // clear of them, and the right end is free.
    let row = row0(&h);
    let before = EditorTestHarness::with_temp_project(100, 24)
        .ok()
        .map(|mut b| {
            b.editor_mut().toggle_menu_bar();
            b.editor_mut().toggle_file_explorer();
            b.render().unwrap();
            b.screen_row_text(0)
        });
    let title_at = |s: &str| s.find("File Explorer").map(|b| s[..b].chars().count());
    let now = row.concat();
    assert_eq!(
        title_at(&now),
        before.as_deref().and_then(title_at).map(|x| x + 4),
        "{now:?}"
    );
    assert!(blank(&row[row.len() - 15..]), "{now:?}");
}

#[test]
fn a_corner_pane_too_narrow_for_the_buttons_keeps_the_system_caption() {
    // Four panes side by side in 100 columns leave the right one far
    // narrower than the caption buttons plus its own □ ×: reporting the
    // inset kept would put the window's buttons over the pane's.
    let mut h = EditorTestHarness::new(100, 24).unwrap();
    h.editor_mut().toggle_menu_bar();
    for _ in 0..3 {
        h.editor_mut().split_pane_vertical();
    }
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), None);
}

#[test]
fn a_menu_opened_with_both_bars_hidden_does_not_switch_the_frame() {
    let mut h = EditorTestHarness::new(100, 24).unwrap();
    h.editor_mut().toggle_menu_bar();
    h.editor_mut().toggle_tab_bar();
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), None);
    h.send_key(KeyCode::Char('f'), KeyModifiers::ALT).unwrap();
    h.render().unwrap();
    assert!(h.screen_row_text(0).contains("Edit"), "the menu is shown");
    assert_eq!(h.editor().title_bar_kept().map(|k| k.insets), None);
}

#[test]
fn the_sidebar_header_and_the_dock_never_drag_the_window() {
    let mut h = EditorTestHarness::with_temp_project(100, 24).unwrap();
    h.editor_mut().toggle_menu_bar();
    h.editor_mut().toggle_file_explorer();
    h.editor_mut().set_title_bar_want(Some(WANT));
    h.render().unwrap();
    let spans = h.editor().title_bar_kept().unwrap().no_drag.clone();
    assert_eq!(spans.len(), 1, "{spans:?}");
    assert_eq!(spans[0].0, 0, "the left sidebar starts at column 0");
    assert!(spans[0].1 > 10, "{spans:?}");
}
