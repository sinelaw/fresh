//! Both OSC 7577 switches are in the Settings UI, on by default. What turning
//! each off does is tested with its side (`program_resume_report.rs`,
//! `terminal_program_resume.rs`).

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

fn row<'a>(screen: &'a str, label: &str) -> Option<&'a str> {
    screen
        .lines()
        .find(|l| l.contains(label) && l.contains(": ["))
}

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

#[test]
fn resume_in_terminal_is_in_the_settings_ui() {
    find_and_toggle("Resume In Terminal", "/editor/resume_in_terminal");
}

#[test]
fn resume_programs_is_in_the_settings_ui() {
    find_and_toggle("Resume Programs", "/terminal/resume_programs");
}
