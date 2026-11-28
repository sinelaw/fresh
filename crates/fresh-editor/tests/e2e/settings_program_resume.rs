//! Both sides of OSC 7577 ("Program Resume") can be turned on and off from
//! the Settings UI: `editor.resume_in_terminal` (Fresh telling the terminal
//! it runs in how to bring it back) and `terminal.resume_programs` (Fresh's
//! own terminals bringing back the programs that ran in them). Each is found
//! by searching, shown on (`[v]`) by default, and toggled off with Space.
//! What turning each off does is covered with the side it belongs to
//! (`program_resume_report.rs`, `terminal_program_resume.rs`).

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

/// The settings row for `label`: the line naming it with its checkbox.
fn row<'a>(screen: &'a str, label: &str) -> Option<&'a str> {
    screen
        .lines()
        .find(|l| l.contains(label) && l.contains(": ["))
}

/// Search the settings for `label`, check the result names `path`, jump to
/// it, and check it is on; then toggle it and check it is off.
fn find_and_toggle(label: &str, path: &str) {
    let mut harness = EditorTestHarness::new(160, 45).unwrap();
    harness.open_settings().unwrap();
    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::NONE)
        .unwrap();
    harness.type_text(&label.to_lowercase()).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains(label);
    harness.assert_screen_contains(path);

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    let on = row(&screen, label).unwrap_or_else(|| panic!("no {label} row:\n{screen}"));
    assert!(on.contains("[v]"), "{label} should default to on: {on}");

    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    let off = row(&screen, label).unwrap_or_else(|| panic!("no {label} row:\n{screen}"));
    assert!(off.contains("[ ]"), "Space should turn {label} off: {off}");
}

/// Fresh as a program: whether it tells its terminal how to resume it.
#[test]
fn resume_in_terminal_is_in_the_settings_ui() {
    find_and_toggle("Resume In Terminal", "/editor/resume_in_terminal");
}

/// Fresh as a terminal: whether its terminals resume their programs.
#[test]
fn resume_programs_is_in_the_settings_ui() {
    find_and_toggle("Resume Programs", "/terminal/resume_programs");
}
