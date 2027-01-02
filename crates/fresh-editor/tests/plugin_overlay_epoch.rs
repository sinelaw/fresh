//! A plugin's overlay commands carry the `lines_changed` epoch their byte
//! ranges were computed against, and the editor remaps them forward before
//! applying them, as it does a conceal's.
//!
//! `lines_changed` reaches a plugin fire-and-forget: by the time the handler's
//! commands arrive, the user may have typed more. Markdown compose restyles a
//! line by clearing its `md-emphasis` overlays and adding them again; applied
//! at the stale offsets, the bold and italic landed a few characters off and
//! stayed there (the clear missed the old ones too), while the conceals beside
//! them, which were already remapped, hid the right markup.
//!
//! These drive that lag deterministically: the "plugin" computes a range,
//! another edit lands, and only then does its command arrive.
#![cfg(feature = "plugins")]  // the plugin command dispatcher is behind `plugins`

use crate::common::harness::EditorTestHarness;
use fresh::model::event::Event;
use fresh_core::api::{OverlayOptions, PluginCommand};
use fresh_core::overlay::OverlayNamespace;

const NS: &str = "md-emphasis";

fn bold() -> OverlayOptions {
    OverlayOptions {
        bold: true,
        ..Default::default()
    }
}

fn insert_at_start(harness: &mut EditorTestHarness, text: &str) {
    let cursor_id = harness.editor().active_cursors().primary_id();
    harness
        .apply_event(Event::Insert {
            position: 0,
            text: text.to_string().into(),
            cursor_id,
        })
        .unwrap();
}

fn version(harness: &EditorTestHarness) -> u64 {
    harness.editor().active_state().buffer.version()
}

/// Whether every cell of `word`'s first occurrence on screen is bold, and the
/// cell before it is not.
fn word_is_bold(harness: &EditorTestHarness, word: &str) -> (bool, bool) {
    let (x, y) = harness
        .find_text_on_screen(word)
        .unwrap_or_else(|| panic!("{word:?} not on screen:\n{}", harness.screen_to_string()));
    let is_bold = |x: u16| {
        harness
            .get_cell_style(x, y)
            .is_some_and(|s| s.add_modifier.contains(ratatui::style::Modifier::BOLD))
    };
    let all = (0..word.len() as u16).all(|i| is_bold(x + i));
    (all, x > 0 && is_bold(x - 1))
}

#[test]
fn overlay_from_a_lagged_hook_lands_on_the_bytes_it_meant() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    insert_at_start(&mut harness, "alpha WORD omega\n");
    let buffer_id = harness.editor().active_buffer();

    // The plugin reads the line at this version: WORD is bytes 6..10.
    let epoch = version(&harness);
    // The user types before its command arrives.
    insert_at_start(&mut harness, "XYZ ");

    harness
        .editor_mut()
        .handle_plugin_command(PluginCommand::AddOverlay {
            buffer_id,
            namespace: Some(OverlayNamespace::from_string(NS.to_string())),
            range: 6..10,
            options: bold(),
            compose_only: false,
            epoch: Some(epoch),
        })
        .unwrap();
    harness.render().unwrap();

    let (word_bold, before_bold) = word_is_bold(&harness, "WORD");
    assert!(
        word_bold && !before_bold,
        "the overlay should style WORD, where the plugin meant it, not the \
         stale bytes 6..10 (\"pha \").\nScreen:\n{}",
        harness.screen_to_string()
    );
}

#[test]
fn clear_from_a_lagged_hook_removes_the_overlay_it_meant() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    insert_at_start(&mut harness, "alpha WORD omega\n");
    let buffer_id = harness.editor().active_buffer();
    let ns = || OverlayNamespace::from_string(NS.to_string());

    // An overlay already on WORD, applied in step with the buffer.
    harness
        .editor_mut()
        .handle_plugin_command(PluginCommand::AddOverlay {
            buffer_id,
            namespace: Some(ns()),
            range: 6..10,
            options: bold(),
            compose_only: false,
            epoch: None,
        })
        .unwrap();
    // The plugin reads the line again to rebuild it (WORD still 6..10)...
    let epoch = version(&harness);
    // ...an edit lands, and the overlay rides it to 10..14...
    insert_at_start(&mut harness, "XYZ ");
    // ...then the plugin's clear for that line arrives, in old coordinates.
    harness
        .editor_mut()
        .handle_plugin_command(PluginCommand::ClearOverlaysInRangeForNamespace {
            buffer_id,
            namespace: ns(),
            start: 6,
            end: 10,
            epoch: Some(epoch),
        })
        .unwrap();
    harness.render().unwrap();

    let (word_bold, _) = word_is_bold(&harness, "WORD");
    assert!(
        !word_bold,
        "the clear should remove the overlay that moved with WORD; a stale \
         clear misses it and the old styling stays.\nScreen:\n{}",
        harness.screen_to_string()
    );
}
