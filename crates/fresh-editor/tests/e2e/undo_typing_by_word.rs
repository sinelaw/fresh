//! Typing is undone a word at a time.
//!
//! In the usability study a writer slipped while adding `<sup>1</sup>` in
//! the middle of a sentence and pressed Ctrl+Z six times: it took away
//! `</sup>`, one character each, and recovering the sentence was tedious.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

#[test]
fn ctrl_z_takes_back_the_last_word_typed() {
    let mut h = EditorTestHarness::new(80, 24).unwrap();
    h.type_text("Results were clear<sup>1</sup>").unwrap();
    h.send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(h.get_buffer_content().unwrap(), "Results were");
    h.send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(h.get_buffer_content().unwrap(), "Results");

    // Redo puts the words back the same way.
    h.send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(h.get_buffer_content().unwrap(), "Results were");

    // Typing after moving the cursor is a step of its own.
    h.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    h.type_text("Our").unwrap();
    assert_eq!(h.get_buffer_content().unwrap(), "OurResults were");
    h.send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(h.get_buffer_content().unwrap(), "Results were");
}
