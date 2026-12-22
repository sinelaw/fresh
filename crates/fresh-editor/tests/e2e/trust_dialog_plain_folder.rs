//! The workspace-trust dialog opened on a folder of documents.
//!
//! In the usability study a writer opened it from the palette on a folder
//! holding one Markdown file and a picture, and was met with "⚠ SECURITY
//! WARNING: This project folder can execute arbitrary code". Then, thinking
//! it had closed, they typed their next command: the `o` of "export" was a
//! shortcut for OK shown nowhere, so it trusted the folder, closed the
//! dialog, and sent the rest of the word into the document.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

#[test]
fn the_trust_dialog_on_a_folder_of_documents_is_no_warning_and_letters_do_not_leak() {
    let mut h = EditorTestHarness::with_temp_project(120, 40).unwrap();
    let dir = h.editor().working_dir().to_path_buf();
    let doc = dir.join("letter.md");
    std::fs::write(&doc, "# Title\n\nText.\n").unwrap();
    h.open_file(&doc).unwrap();
    h.render().unwrap();

    h.run_palette_command("Workspace Trust").unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Choose what Fresh may run"))
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        !screen.contains("SECURITY WARNING") && !screen.contains("arbitrary code"),
        "nothing here was found that would run:\n{screen}"
    );

    // Letters the dialog does not answer stay in it: it is still open, and
    // nothing reached the document.
    h.type_text("export").unwrap();
    h.render().unwrap();
    assert!(h.screen_to_string().contains("Choose what Fresh may run"));
    assert_eq!(h.get_buffer_content().unwrap(), "# Title\n\nText.\n");

    // Enter confirms, and closes it.
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Choose what Fresh may run"))
        .unwrap();
    assert_eq!(h.get_buffer_content().unwrap(), "# Title\n\nText.\n");
}
