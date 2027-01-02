//! A line with no strong letter of its own reads as the line above it.
//!
//! In the usability study a writer continuing a Hebrew list saw the new
//! bullet's `- ` appear at the left edge, then jump to the right at its
//! first Hebrew letter. A line with nothing to decide its direction (a fresh
//! bullet, a number, a blank line) now takes the direction of the nearest
//! line above that has one.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};

/// The screen column of the first `-` on the row showing buffer line `n`
/// (1-based), found by its gutter number.
fn dash_column(screen: &str, n: usize) -> usize {
    let row = screen
        .lines()
        .find(|l| l.trim_start().starts_with(&format!("{n} │")))
        .unwrap_or_else(|| panic!("no line {n}:\n{screen}"));
    row.chars()
        .position(|c| c == '-')
        .unwrap_or_else(|| panic!("no dash on line {n}: {row:?}"))
}

#[test]
fn a_fresh_bullet_under_a_hebrew_item_is_drawn_on_the_right() {
    let mut h = EditorTestHarness::with_temp_project(80, 20).unwrap();
    let path = h.project_dir().unwrap().join("list.md");
    std::fs::write(
        &path,
        "- \u{05e9}\u{05dc}\u{05d5}\u{05dd}\n- \n\nhello\n- \n",
    )
    .unwrap();
    h.open_file(&path).unwrap();
    h.render().unwrap();
    let screen = h.screen_to_string();
    let hebrew = dash_column(&screen, 1);
    assert!(hebrew > 60, "the Hebrew item is on the right:\n{screen}");
    assert_eq!(
        dash_column(&screen, 2),
        hebrew,
        "the fresh bullet beside it:\n{screen}"
    );
    // Under an English line, the left.
    assert!(dash_column(&screen, 5) < 20, "{screen}");

    // The arrows agree: on the fresh bullet's line, as on any right-to-left
    // line, Left moves toward its end.
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    assert_eq!(
        h.cursor_position(),
        "- \u{05e9}\u{05dc}\u{05d5}\u{05dd}\n".len() + 1
    );
}

/// "Bidi: Cycle Document Direction" turns the whole document, English lines
/// too; and its action keeps its older ID, which users' keys are bound to.
#[test]
fn the_document_direction_command_turns_every_line() {
    let mut config = fresh::config::Config::default();
    config.keybindings.push(fresh::config::Keybinding {
        key: "F9".to_string(),
        modifiers: vec![],
        keys: vec![],
        chord: String::new(),
        action: "bidi_cycle_paragraph_direction".to_string(),
        args: Default::default(),
        when: None,
    });
    let options = HarnessOptions::new()
        .with_project_root()
        .with_config(config);
    let mut h = EditorTestHarness::create(80, 20, options).unwrap();
    let path = h.project_dir().unwrap().join("list.md");
    std::fs::write(&path, "- one\n\n- two\n").unwrap();
    h.open_file(&path).unwrap();
    h.render().unwrap();
    let on_the_right = |h: &EditorTestHarness| {
        let screen = h.screen_to_string();
        [1, 3].map(|n| dash_column(&screen, n) > 60)
    };
    assert_eq!(on_the_right(&h), [false, false]);

    h.run_palette_command("Bidi: Cycle Document Direction")
        .unwrap();
    h.wait_for_prompt_closed().unwrap();
    h.wait_until(|h| on_the_right(h) == [true, true]).unwrap();

    // Right to left, then left to right.
    h.send_key(KeyCode::F(9), KeyModifiers::NONE).unwrap();
    h.wait_until(|h| on_the_right(h) == [false, false]).unwrap();
}
