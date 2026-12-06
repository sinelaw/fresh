//! Issue #3926 — a new virtual buffer ignored the Show Whitespace setting.
//!
//! `EditorState::new` leaves `BufferSettings::default()` (tab arrows on), and
//! the virtual-buffer constructors never resolved the user's config onto it,
//! so with `whitespace_show: false` a plugin's freshly created buffer still
//! drew `→` for every tab. Only a later config change re-resolved it.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use fresh::config::Config;
use fresh::primitives::text_property::TextPropertyEntry;

fn harness_with_whitespace_off() -> EditorTestHarness {
    let mut config = Config::default();
    config.editor.whitespace_show = false;
    let mut harness =
        EditorTestHarness::create(80, 24, HarnessOptions::new().with_config(config)).unwrap();
    harness.render().unwrap();
    harness
}

fn show_virtual_buffer(harness: &mut EditorTestHarness, detached: bool) {
    let window = harness.editor_mut().active_window_mut();
    let id = if detached {
        window.create_virtual_buffer_detached("*Tabs*".into(), "tabs".into(), true)
    } else {
        window.create_virtual_buffer("*Tabs*".into(), "tabs".into(), true)
    };
    harness
        .editor_mut()
        .set_virtual_buffer_content(
            id,
            vec![TextPropertyEntry::text("\tTABBED_LINE\n\t\tDEEPER_LINE\n")],
        )
        .unwrap();
    harness.editor_mut().switch_buffer(id);
    harness.render().unwrap();
}

#[test]
fn new_virtual_buffer_honors_whitespace_show_off() {
    let mut harness = harness_with_whitespace_off();
    show_virtual_buffer(&mut harness, false);

    harness.assert_screen_contains("TABBED_LINE");
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains('→'),
        "tabs in a new virtual buffer drew arrows with Show Whitespace off\n{screen}"
    );
    assert!(
        !harness
            .editor()
            .active_state()
            .buffer_settings
            .whitespace
            .any_visible(),
        "the new virtual buffer should carry the configured whitespace settings"
    );
}

#[test]
fn detached_virtual_buffer_honors_whitespace_show_off() {
    let mut harness = harness_with_whitespace_off();
    show_virtual_buffer(&mut harness, true);

    assert!(
        !harness
            .editor()
            .active_state()
            .buffer_settings
            .whitespace
            .any_visible(),
        "a detached virtual buffer should carry the configured whitespace settings"
    );
}
