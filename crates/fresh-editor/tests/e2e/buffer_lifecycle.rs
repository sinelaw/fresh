// End-to-end tests for buffer lifecycle: save, close, quit with modifications

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;

/// Test that saving an unnamed buffer triggers SaveAs prompt (fix for issue #154)
#[test]
fn test_save_unnamed_buffer_shows_save_as_prompt() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Create a new empty buffer
    harness.new_buffer().unwrap();

    // Type some text
    harness.type_text("Hello world").unwrap();
    harness.render().unwrap();

    // Verify buffer shows modified indicator (*) in tab
    harness.assert_screen_contains("*");

    // Try to save with Ctrl+S
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should show SaveAs prompt (not crash)
    harness.assert_screen_contains("Save as:");
}

/// Regression: Alt+W must not toggle "whole word" search while the
/// save/discard/cancel close confirmation is up.
///
/// Alt+W is `close_tab` in the normal context. When closing a *modified*
/// buffer it raises the Save/Discard/Cancel confirmation dialog — at which
/// point a second Alt+W used to leak into the search-options toggle (the binding lived
/// in the broad `prompt` context). The toggles now live in the narrower
/// `searchPrompt` context, active only for find/replace prompts, so Alt+W is
/// inert here and the close prompt stays put.
#[test]
fn test_alt_w_does_not_toggle_whole_word_in_close_prompt() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_config(100, 24, config).unwrap();

    // Modify the buffer so closing it requires confirmation.
    harness.type_text("Modified content").unwrap();
    harness.render().unwrap();

    // Alt+W = close_tab → save/discard/cancel confirmation for the dirty buffer.
    harness
        .send_key(KeyCode::Char('w'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Discard");

    // A second Alt+W must be inert here — not flip whole-word match mode.
    harness
        .send_key(KeyCode::Char('w'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Whole word");
    // The close confirmation is still the active prompt.
    harness.assert_screen_contains("Discard");
}

/// Counterpart to the regression above: inside an actual search prompt Alt+W
/// still toggles whole-word match mode (its `searchPrompt`-context binding).
#[test]
fn test_alt_w_toggles_whole_word_in_search_prompt() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.render().unwrap();

    // Open the find prompt; the search-options bar shows the toggles.
    harness
        .send_key(KeyCode::Char('f'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Whole Word");

    // Alt+W flips whole-word match mode here.
    harness
        .send_key(KeyCode::Char('w'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Whole word search enabled");
}

/// Test that quitting with modified buffers shows confirmation and doesn't quit immediately
#[test]
fn test_quit_with_modified_buffers_shows_confirmation() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_config(100, 24, config).unwrap();

    // Type some text to modify the buffer
    harness.type_text("Modified content").unwrap();
    harness.render().unwrap();

    // Try to quit with Ctrl+Q
    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should NOT quit immediately - there's a confirmation prompt
    assert!(
        !harness.should_quit(),
        "Editor should not quit immediately with unsaved changes"
    );
}

/// Test that quitting without modified buffers works immediately
#[test]
fn test_quit_without_modified_buffers() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Don't type anything - buffer is not modified

    // Quit should work immediately
    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Editor should signal quit
    assert!(
        harness.should_quit(),
        "Editor should quit when no modified buffers"
    );
}

/// Test that quitting with confirmation (discard) works
#[test]
fn test_quit_with_confirmation_discard() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_config(100, 24, config).unwrap();

    // Modify buffer
    harness.type_text("Modified").unwrap();
    harness.render().unwrap();

    // Try to quit
    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Confirm with 'd' (discard) and Enter
    harness
        .send_key(KeyCode::Char('d'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Editor should quit
    assert!(harness.should_quit(), "Editor should quit after confirming");
}

/// Issue #1839: with hot_exit enabled, the unsaved-changes quit prompt should
/// offer a "discard and quit" option in addition to the recoverable quit, so
/// users can throw away accidental changes without flipping the global setting.
#[test]
fn test_quit_prompt_offers_discard_when_hot_exit_enabled() {
    let mut config = Config::default();
    config.editor.hot_exit = true;
    let mut harness = EditorTestHarness::with_temp_project_and_config(120, 24, config).unwrap();
    let project_dir = harness.project_dir().unwrap();

    let file_path = project_dir.join("notes.txt");
    std::fs::write(&file_path, "initial\n").unwrap();
    harness.open_file(&file_path).unwrap();

    harness.type_text("oops").unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // The prompt must list both the discard ("d") and recoverable-quit ("q")
    // options; previously only the latter appeared in hot_exit mode.
    harness.assert_screen_contains("Discard and Quit");
    harness.assert_screen_contains("Quit (recoverable)");
}

/// Issue #1839: pressing the discard key in the hot_exit quit prompt must
/// actually quit the editor (rather than silently being treated as cancel).
#[test]
fn test_quit_with_discard_key_works_with_hot_exit() {
    let mut config = Config::default();
    config.editor.hot_exit = true;
    let mut harness = EditorTestHarness::with_temp_project_and_config(120, 24, config).unwrap();
    let project_dir = harness.project_dir().unwrap();

    let file_path = project_dir.join("notes.txt");
    std::fs::write(&file_path, "initial\n").unwrap();
    harness.open_file(&file_path).unwrap();

    harness.type_text("changes to throw away").unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('d'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        harness.should_quit(),
        "Editor should quit after pressing 'd' (discard) in hot_exit prompt"
    );
}

/// Picking 'save' from the quit prompt while an unnamed buffer is dirty must
/// not silently drop the buffer. It should walk the user through Save As,
/// then quit only after the file is named and written.
#[test]
fn test_quit_save_chains_save_as_for_unnamed_buffer() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_temp_project_and_config(120, 24, config).unwrap();
    let project_dir = harness.project_dir().unwrap();

    harness.new_buffer().unwrap();
    harness.type_text("scratch content").unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // We should now be sitting on the Save As prompt, not quitting.
    harness.assert_screen_contains("Save as:");
    assert!(
        !harness.should_quit(),
        "Editor should keep running until the unnamed buffer is named"
    );

    let target = project_dir.join("scratch.txt");
    harness.type_text(target.to_str().unwrap()).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        harness.should_quit(),
        "Editor should quit after the chained Save As completes"
    );
    let written = std::fs::read_to_string(&target).unwrap();
    assert_eq!(written, "scratch content");
}

/// Multiple dirty unnamed buffers must each get their own Save As prompt
/// before the editor quits — the queue should not collapse them or skip any.
#[test]
fn test_quit_save_chains_save_as_for_multiple_unnamed_buffers() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_temp_project_and_config(120, 24, config).unwrap();
    let project_dir = harness.project_dir().unwrap();

    harness.new_buffer().unwrap();
    harness.type_text("first scratch").unwrap();
    harness.render().unwrap();

    harness.new_buffer().unwrap();
    harness.type_text("second scratch").unwrap();
    harness.render().unwrap();

    // Initiate save-and-quit.
    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // First Save-As prompt — name the active buffer.
    harness.assert_screen_contains("Save as:");
    assert!(!harness.should_quit());
    let first = project_dir.join("first.txt");
    harness.type_text(first.to_str().unwrap()).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // The chain should now advance to the second unnamed buffer rather than
    // quitting.
    harness.assert_screen_contains("Save as:");
    assert!(
        !harness.should_quit(),
        "Editor should keep prompting until every unnamed buffer is named"
    );
    let second = project_dir.join("second.txt");
    harness.type_text(second.to_str().unwrap()).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        harness.should_quit(),
        "Editor should finally quit once both unnamed buffers are saved"
    );
    let first_written = std::fs::read_to_string(&first).unwrap();
    let second_written = std::fs::read_to_string(&second).unwrap();
    let combined = format!("{first_written}|{second_written}");
    // The harness order between buffers is not guaranteed, so accept either
    // ordering as long as both contents reached disk under their own name.
    assert!(
        combined == "first scratch|second scratch" || combined == "second scratch|first scratch",
        "Both unnamed buffers should be saved with distinct content. Got: {combined}"
    );
}

/// Cancelling the chained Save As should abort the quit so the user doesn't
/// lose their unnamed buffer to a stray Escape.
#[test]
fn test_quit_save_chain_cancel_aborts_quit() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_temp_project_and_config(120, 24, config).unwrap();

    harness.new_buffer().unwrap();
    harness.type_text("draft").unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Save as:");

    // Dismiss the Save As prompt.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    assert!(
        !harness.should_quit(),
        "Cancelling the Save As during save-and-quit must keep the editor open"
    );
}

/// Test that quitting with confirmation (cancel) cancels quit
#[test]
fn test_quit_with_confirmation_cancel() {
    let mut config = Config::default();
    config.editor.hot_exit = false;
    let mut harness = EditorTestHarness::with_config(100, 24, config).unwrap();

    // Modify buffer
    harness.type_text("Modified").unwrap();
    harness.render().unwrap();

    // Try to quit
    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Cancel with 'c' and Enter (or any non-'d' key, default is cancel)
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Editor should NOT quit
    assert!(
        !harness.should_quit(),
        "Editor should not quit after canceling"
    );
}

/// Test that undo restores non-dirty status when undoing all changes
#[test]
fn test_undo_restores_non_dirty_status() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Buffer should not show modified indicator initially
    harness.render().unwrap();
    let screen_before = harness.screen_to_string();
    // New buffer shouldn't have * in tab (check tab area, row 1)
    let tab_row: String = screen_before.lines().nth(1).unwrap_or("").to_string();
    assert!(
        !tab_row.contains('*'),
        "New buffer should not show modified indicator"
    );

    // Type some text
    harness.type_text("abc").unwrap();
    harness.render().unwrap();

    // Buffer should show modified indicator
    harness.assert_screen_contains("*");

    // Undo three times to remove all characters
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Buffer should be back to non-modified state (no * in tab)
    let screen_after = harness.screen_to_string();
    let tab_row_after: String = screen_after.lines().nth(1).unwrap_or("").to_string();
    assert!(
        !tab_row_after.contains('*'),
        "Buffer should not show modified indicator after undoing all changes"
    );
}

/// Test that save then undo correctly tracks modified status
#[test]
fn test_undo_after_save_modified_status() {
    let mut harness = EditorTestHarness::with_temp_project(100, 24).unwrap();
    let project_dir = harness.project_dir().unwrap();

    // Create a file and open it
    let file_path = project_dir.join("test.txt");
    std::fs::write(&file_path, "initial").unwrap();
    harness.open_file(&file_path).unwrap();

    // Buffer should not be modified after opening
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    let tab_row: String = screen.lines().nth(1).unwrap_or("").to_string();
    assert!(
        !tab_row.contains('*'),
        "Buffer should not be modified after opening"
    );

    // Type some text
    harness.type_text("X").unwrap();
    harness.render().unwrap();

    // Buffer should be modified
    harness.assert_screen_contains("*");

    // Save the file
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Buffer should NOT be modified after save (check for "Saved" message too)
    harness.assert_screen_contains("Saved");
    let screen_after_save = harness.screen_to_string();
    let tab_row_after_save: String = screen_after_save.lines().nth(1).unwrap_or("").to_string();
    assert!(
        !tab_row_after_save.contains('*'),
        "Buffer should not be modified after save"
    );

    // Type more text
    harness.type_text("Y").unwrap();
    harness.render().unwrap();

    // Buffer should be modified again
    harness.assert_screen_contains("*");

    // Undo the 'Y'
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Buffer should be back to saved state (not modified)
    let screen_after_undo = harness.screen_to_string();
    let tab_row_after_undo: String = screen_after_undo.lines().nth(1).unwrap_or("").to_string();
    assert!(
        !tab_row_after_undo.contains('*'),
        "Buffer should not be modified after undoing to saved state"
    );
}

/// Test that tabs show the X close button
#[test]
fn test_tabs_show_close_button() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Render
    harness.render().unwrap();

    // Get the screen content
    let screen = harness.screen_to_string();

    // The tab bar should contain the × character for close button
    // Tab format is " {name}{modified} × "
    assert!(screen.contains('×'), "Tab bar should show close button (×)");
}

/// Test clicking the X button on a tab closes the buffer
#[test]
fn test_click_tab_close_button() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Create two temp files
    let temp_dir = tempfile::TempDir::new().unwrap();
    let file1_path = temp_dir.path().join("first.txt");
    let file2_path = temp_dir.path().join("to_close.txt");
    std::fs::write(&file1_path, "First file content").unwrap();
    std::fs::write(&file2_path, "UNIQUE_CONTENT_TO_CLOSE").unwrap();

    // Open first file
    harness.open_file(&file1_path).unwrap();
    harness.render().unwrap();

    // Open second file as a new tab
    harness.open_file(&file2_path).unwrap();
    harness.render().unwrap();

    // Verify the content is visible before closing
    harness.assert_screen_contains("UNIQUE_CONTENT_TO_CLOSE");

    // Find the × character position in the tab bar (row 1)
    let screen = harness.screen_to_string();
    let tab_row: String = screen
        .lines()
        .nth(layout::TAB_BAR_ROW)
        .unwrap_or("")
        .to_string();

    // Count tabs before close (count × characters)
    let tabs_before = tab_row.matches('×').count();
    assert_eq!(tabs_before, 2, "Should have 2 tabs before close");

    // Find the position of the second × in the tab bar (active tab's close button)
    // The active tab is the one we just opened with content
    let x_positions: Vec<usize> = tab_row.match_indices('×').map(|(i, _)| i).collect();
    let x_pos = x_positions[1]; // Second tab (the one with content)

    // Click on the × button
    harness
        .mouse_click(x_pos as u16, layout::TAB_BAR_ROW as u16)
        .unwrap();
    harness.render().unwrap();

    // Verify the content is no longer visible
    let screen_after = harness.screen_to_string();
    assert!(
        !screen_after.contains("UNIQUE_CONTENT_TO_CLOSE"),
        "Content should no longer be visible after closing tab"
    );

    // Verify there's only one tab now
    let tab_row_after: String = screen_after
        .lines()
        .nth(layout::TAB_BAR_ROW)
        .unwrap_or("")
        .to_string();
    let tabs_after = tab_row_after.matches('×').count();
    assert_eq!(tabs_after, 1, "Should have 1 tab after close");
}

/// Middle-clicking a tab's name closes that tab (issue #3284).
#[test]
fn test_middle_click_tab_name_closes_tab() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    let temp_dir = tempfile::TempDir::new().unwrap();
    let file1_path = temp_dir.path().join("first.txt");
    let file2_path = temp_dir.path().join("to_close.txt");
    std::fs::write(&file1_path, "First file content").unwrap();
    std::fs::write(&file2_path, "UNIQUE_CONTENT_TO_CLOSE").unwrap();

    harness.open_file(&file1_path).unwrap();
    harness.render().unwrap();
    harness.open_file(&file2_path).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("UNIQUE_CONTENT_TO_CLOSE");

    let tab_row = harness.get_screen_row(layout::TAB_BAR_ROW);
    assert_eq!(
        tab_row.matches('×').count(),
        2,
        "two tabs before: {tab_row}"
    );
    let name_col = tab_row
        .find("to_close.txt")
        .map(|byte| tab_row[..byte].chars().count())
        .expect("to_close.txt tab should be on the tab bar");

    // Middle-click the middle of the tab's name, away from its `×`.
    harness
        .mouse_middle_click((name_col + 3) as u16, layout::TAB_BAR_ROW as u16)
        .unwrap();

    harness.assert_screen_not_contains("UNIQUE_CONTENT_TO_CLOSE");
    harness.assert_screen_contains("First file content");
    let tab_row_after = harness.get_screen_row(layout::TAB_BAR_ROW);
    assert!(
        !tab_row_after.contains("to_close.txt"),
        "the middle-clicked tab should be gone: {tab_row_after}"
    );
    assert_eq!(
        tab_row_after.matches('×').count(),
        1,
        "one tab after: {tab_row_after}"
    );
}

/// Middle-clicking a tab's `×` closes it too, rather than doing nothing.
#[test]
fn test_middle_click_tab_close_button_closes_tab() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    let temp_dir = tempfile::TempDir::new().unwrap();
    let file1_path = temp_dir.path().join("first.txt");
    let file2_path = temp_dir.path().join("to_close.txt");
    std::fs::write(&file1_path, "First file content").unwrap();
    std::fs::write(&file2_path, "UNIQUE_CONTENT_TO_CLOSE").unwrap();

    harness.open_file(&file1_path).unwrap();
    harness.render().unwrap();
    harness.open_file(&file2_path).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("UNIQUE_CONTENT_TO_CLOSE");

    // The `×` after the to_close.txt tab's name, as a screen column.
    let tab_row = harness.get_screen_row(layout::TAB_BAR_ROW);
    let name_byte = tab_row
        .find("to_close.txt")
        .expect("to_close.txt tab should be on the tab bar");
    let close_byte = name_byte
        + tab_row[name_byte..]
            .find('×')
            .expect("the tab should have a close button");
    let close_col = tab_row[..close_byte].chars().count();

    harness
        .mouse_middle_click(close_col as u16, layout::TAB_BAR_ROW as u16)
        .unwrap();

    harness.assert_screen_not_contains("UNIQUE_CONTENT_TO_CLOSE");
    let tab_row_after = harness.get_screen_row(layout::TAB_BAR_ROW);
    assert!(
        !tab_row_after.contains("to_close.txt"),
        "the tab whose close button was middle-clicked should be gone: {tab_row_after}"
    );
}

/// Middle-clicking a modified tab's name asks before closing, as the `×` does.
#[test]
fn test_middle_click_modified_tab_name_prompts() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    let temp_dir = tempfile::TempDir::new().unwrap();
    let file_path = temp_dir.path().join("dirty.txt");
    std::fs::write(&file_path, "saved text").unwrap();
    harness.open_file(&file_path).unwrap();
    harness.type_text("UNSAVED_EDIT").unwrap();
    harness.render().unwrap();

    let tab_row = harness.get_screen_row(layout::TAB_BAR_ROW);
    let name_col = tab_row
        .find("dirty.txt")
        .map(|byte| tab_row[..byte].chars().count())
        .expect("dirty.txt tab should be on the tab bar");
    harness
        .mouse_middle_click((name_col + 2) as u16, layout::TAB_BAR_ROW as u16)
        .unwrap();

    harness.assert_screen_contains("Unsaved Changes");
    // The prompt is pending: the buffer and its edit are still there.
    harness.assert_screen_contains("UNSAVED_EDIT");
    assert_eq!(
        std::fs::read_to_string(&file_path).unwrap(),
        "saved text",
        "nothing should be saved by the prompt appearing"
    );
}

/// Test clicking X on modified buffer shows confirmation prompt
#[test]
fn test_click_tab_close_button_modified_buffer() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Create a second buffer
    harness.new_buffer().unwrap();

    // Type some text to modify it
    harness.type_text("Modified content").unwrap();
    harness.render().unwrap();

    // Verify buffer is modified (shows *)
    harness.assert_screen_contains("*");

    // Find the × character position in the tab bar for the active (modified) tab
    let screen = harness.screen_to_string();
    let tab_row: String = screen
        .lines()
        .nth(layout::TAB_BAR_ROW)
        .unwrap_or("")
        .to_string();

    // The active tab should have * before × - find the × that has * before it
    // Tab format: " [No Name]* × "
    if let Some(star_pos) = tab_row.find('*') {
        // The × should be after the * (with a space in between)
        if let Some(x_pos) = tab_row[star_pos..].find('×') {
            let actual_x_pos = star_pos + x_pos;
            // Click on the × button
            harness
                .mouse_click(actual_x_pos as u16, layout::TAB_BAR_ROW as u16)
                .unwrap();
            harness.render().unwrap();

            // Should show confirmation prompt for modified buffer
            harness.assert_screen_contains("Unsaved Changes");
        } else {
            panic!("Could not find × close button after * in tab bar");
        }
    } else {
        panic!("Could not find * modified indicator in tab bar");
    }
}

/// Test clicking X on modified buffer and choosing discard
#[test]
fn test_click_tab_close_modified_discard() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Create a second buffer
    harness.new_buffer().unwrap();

    // Type some text to modify it
    harness.type_text("Will discard").unwrap();
    harness.render().unwrap();

    // Find and click the × button for the modified tab
    let screen = harness.screen_to_string();
    let tab_row: String = screen
        .lines()
        .nth(layout::TAB_BAR_ROW)
        .unwrap_or("")
        .to_string();

    if let Some(star_pos) = tab_row.find('*') {
        if let Some(x_pos) = tab_row[star_pos..].find('×') {
            let actual_x_pos = star_pos + x_pos;
            harness
                .mouse_click(actual_x_pos as u16, layout::TAB_BAR_ROW as u16)
                .unwrap();
            harness.render().unwrap();

            // Should show prompt
            harness.assert_screen_contains("Unsaved Changes");

            // Press 'd' to discard and Enter to confirm
            harness
                .send_key(KeyCode::Char('d'), KeyModifiers::NONE)
                .unwrap();
            harness.render().unwrap();

            // Should show discarded message (use shorter match due to status bar truncation)
            harness.assert_screen_contains("Buffer closed");
        } else {
            panic!("Could not find × close button after * in tab bar");
        }
    } else {
        panic!("Could not find * modified indicator in tab bar");
    }
}

/// Test clicking X on modified buffer and choosing cancel
#[test]
fn test_click_tab_close_modified_cancel() {
    use crate::common::harness::layout;

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Create a second buffer
    harness.new_buffer().unwrap();

    // Type some text to modify it
    harness.type_text("Keep this").unwrap();
    harness.render().unwrap();

    // Find and click the × button for the modified tab
    let screen = harness.screen_to_string();
    let tab_row: String = screen
        .lines()
        .nth(layout::TAB_BAR_ROW)
        .unwrap_or("")
        .to_string();

    if let Some(star_pos) = tab_row.find('*') {
        if let Some(x_pos) = tab_row[star_pos..].find('×') {
            let actual_x_pos = star_pos + x_pos;
            harness
                .mouse_click(actual_x_pos as u16, layout::TAB_BAR_ROW as u16)
                .unwrap();
            harness.render().unwrap();

            // Should show prompt
            harness.assert_screen_contains("Unsaved Changes");

            // Press 'c' to cancel and Enter to confirm
            harness
                .send_key(KeyCode::Char('c'), KeyModifiers::NONE)
                .unwrap();
            harness.render().unwrap();

            // Should show cancelled message
            harness.assert_screen_contains("Close cancelled");
            // Buffer content should still be there
            harness.assert_screen_contains("Keep this");
        } else {
            panic!("Could not find × close button after * in tab bar");
        }
    } else {
        panic!("Could not find * modified indicator in tab bar");
    }
}

/// Test that next/previous buffer commands skip hidden buffers
/// Bug: When cycling through buffers with next_buffer/prev_buffer,
/// the editor would focus hidden buffers instead of skipping them
#[test]
fn test_next_buffer_skips_hidden_buffers() {
    use fresh::primitives::text_property::TextPropertyEntry;
    use fresh::services::plugins::api::PluginCommand;
    use std::collections::HashMap;

    let mut harness = EditorTestHarness::with_temp_project(100, 24).unwrap();
    let project_dir = harness.project_dir().unwrap();

    // Create two visible files
    let file1_path = project_dir.join("visible1.txt");
    let file2_path = project_dir.join("visible2.txt");
    std::fs::write(&file1_path, "VISIBLE_BUFFER_1_CONTENT").unwrap();
    std::fs::write(&file2_path, "VISIBLE_BUFFER_2_CONTENT").unwrap();

    // Open first visible file
    harness.open_file(&file1_path).unwrap();
    harness.render().unwrap();

    // Create a hidden buffer using the plugin API
    let hidden_cmd = PluginCommand::CreateVirtualBufferWithContent {
        name: "*Hidden*".to_string(),
        mode: "hidden-test".to_string(),
        read_only: true,
        entries: vec![TextPropertyEntry {
            text: "HIDDEN_BUFFER_CONTENT".to_string(),
            properties: HashMap::new(),
            style: None,
            inline_overlays: Vec::new(),
            segments: Vec::new(),
            pad_to_chars: None,
            truncate_to_chars: None,
            trailing: Vec::new(),
        }],
        show_line_numbers: true,
        show_cursors: true,
        editing_disabled: true,
        hidden_from_tabs: true, // <-- This makes it hidden
        background: false,
        highlight_current_line: None,
        initial_cursor_line: None,
        indentation_guide: None,
        scrollable: None,
        request_id: None,
    };
    harness
        .editor_mut()
        .handle_plugin_command(hidden_cmd)
        .unwrap();
    harness.render().unwrap();

    // Open second visible file
    harness.open_file(&file2_path).unwrap();
    harness.render().unwrap();

    // Verify we're on visible2
    harness.assert_screen_contains("VISIBLE_BUFFER_2_CONTENT");

    // Now we have 3 buffers in open_buffers:
    // - visible1.txt (VISIBLE_BUFFER_1_CONTENT)
    // - *Hidden* (hidden_from_tabs=true, HIDDEN_BUFFER_CONTENT)
    // - visible2.txt (VISIBLE_BUFFER_2_CONTENT) - currently active

    // Cycle through buffers using next_buffer (Ctrl+PageDown)
    // We should only ever see visible1.txt or visible2.txt content, never the hidden buffer
    for i in 0..6 {
        harness
            .send_key(KeyCode::PageDown, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        let screen = harness.screen_to_string();
        println!("After next_buffer #{}: screen:\n{}", i + 1, screen);

        // Should NEVER show the hidden buffer content
        assert!(
            !screen.contains("HIDDEN_BUFFER_CONTENT"),
            "next_buffer should skip hidden buffer. Iteration {}. Screen:\n{}",
            i + 1,
            screen
        );

        // Should always show one of the visible buffer contents
        assert!(
            screen.contains("VISIBLE_BUFFER_1_CONTENT")
                || screen.contains("VISIBLE_BUFFER_2_CONTENT"),
            "Should be on a visible buffer. Iteration {}. Screen:\n{}",
            i + 1,
            screen
        );
    }

    // Also test prev_buffer (Ctrl+PageUp)
    for i in 0..6 {
        harness
            .send_key(KeyCode::PageUp, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        let screen = harness.screen_to_string();
        println!("After prev_buffer #{}: screen:\n{}", i + 1, screen);

        // Should NEVER show the hidden buffer content
        assert!(
            !screen.contains("HIDDEN_BUFFER_CONTENT"),
            "prev_buffer should skip hidden buffer. Iteration {}. Screen:\n{}",
            i + 1,
            screen
        );

        // Should always show one of the visible buffer contents
        assert!(
            screen.contains("VISIBLE_BUFFER_1_CONTENT")
                || screen.contains("VISIBLE_BUFFER_2_CONTENT"),
            "Should be on a visible buffer. Iteration {}. Screen:\n{}",
            i + 1,
            screen
        );
    }
}

/// Test that closing a buffer returns to the previously focused buffer (not just adjacent tab)
#[test]
fn test_close_returns_to_previous_focused() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Create temp files with identifiable content
    let temp_dir = tempfile::TempDir::new().unwrap();
    let file_a = temp_dir.path().join("file_a.txt");
    let file_b = temp_dir.path().join("file_b.txt");
    let file_c = temp_dir.path().join("file_c.txt");
    std::fs::write(&file_a, "CONTENT_A").unwrap();
    std::fs::write(&file_b, "CONTENT_B").unwrap();
    std::fs::write(&file_c, "CONTENT_C").unwrap();

    // Open A, B, C in that order
    harness.open_file(&file_a).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("CONTENT_A");

    harness.open_file(&file_b).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("CONTENT_B");

    harness.open_file(&file_c).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("CONTENT_C");

    // Focus order: A -> B -> C
    // Now switch to A
    // Find file_a tab and click it - but that's complex, let's use the switch command
    // Actually, let's use Ctrl+Tab or similar to switch tabs
    // For simplicity, let's re-open A to make it active (it won't duplicate)

    // Switch to file A by opening it again (it will just switch to it)
    harness.open_file(&file_a).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("CONTENT_A");

    // Focus order is now: B -> C -> A
    // Switch to B
    harness.open_file(&file_b).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("CONTENT_B");

    // Focus order is now: C -> A -> B
    // Now B is active
    // Close B - should return to A (the previously focused buffer), not C (adjacent)
    // Note: Default keybinding for close_tab is Alt+W
    harness
        .send_key(KeyCode::Char('w'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Should now be on A
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("CONTENT_A"),
        "After closing B, should return to previously focused A. Screen:\n{}",
        screen
    );
}

/// Build a harness with a real temp project root but plugin loading disabled,
/// so plugin-driven UI (e.g. the welcome plugin's Dashboard) doesn't race
/// with the editor-core close behavior we want to assert on.
fn isolated_project_harness(config: Config) -> EditorTestHarness {
    EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new()
            .with_project_root()
            .with_empty_plugins_dir()
            .with_config(config),
    )
    .unwrap()
}

/// Row that the tab bar is rendered on (just below the menu bar).
const TAB_BAR_ROW: u16 = 1;

/// Default: closing the last buffer auto-opens the file explorer and
/// auto-creates a fresh `[No Name]` tab. This is the baseline the two
/// new config flags below opt out of (issue #1753).
#[test]
fn test_close_last_buffer_default_opens_explorer_and_empty_tab() {
    let mut harness = isolated_project_harness(Config::default());
    let project_root = harness.project_dir().unwrap();
    let file = project_root.join("only.txt");
    std::fs::write(&file, "only content").unwrap();

    harness.open_file(&file).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("only content");

    // Close the only buffer.
    harness.editor_mut().close_tab();
    // File explorer init is async — wait for the panel to appear.
    harness
        .wait_until(|h| h.screen_to_string().contains("File Explorer"))
        .unwrap();

    // A fresh empty tab is also auto-created in the tab bar.
    assert!(
        harness.screen_row_text(TAB_BAR_ROW).contains("[No Name]"),
        "Expected `[No Name]` tab in tab bar. Tab bar:\n{}",
        harness.screen_row_text(TAB_BAR_ROW)
    );
}

/// `file_explorer.auto_open_on_last_buffer_close = false` keeps the
/// explorer hidden when the last buffer is closed. The empty `[No Name]`
/// buffer still appears because that toggle is independent.
#[test]
fn test_close_last_buffer_does_not_open_explorer_when_disabled() {
    let mut config = Config::default();
    config.file_explorer.auto_open_on_last_buffer_close = false;
    let mut harness = isolated_project_harness(config);
    let project_root = harness.project_dir().unwrap();
    let file = project_root.join("only.txt");
    std::fs::write(&file, "only content").unwrap();

    harness.open_file(&file).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("only content");

    harness.editor_mut().close_tab();
    // The `[No Name]` tab appearing is the semantic signal that the close
    // has fully propagated.
    harness
        .wait_until(|h| h.screen_row_text(TAB_BAR_ROW).contains("[No Name]"))
        .unwrap();

    // Explorer panel is NOT shown.
    harness.assert_screen_not_contains("File Explorer");
}

/// `editor.auto_create_empty_buffer_on_last_buffer_close = false` hides
/// the synthesized `[No Name]` buffer from the tab bar so the workspace
/// looks blank — the file explorer still opens, which gives us a
/// semantic wait point.
#[test]
fn test_close_last_buffer_hides_empty_tab_when_disabled() {
    let mut config = Config::default();
    config.editor.auto_create_empty_buffer_on_last_buffer_close = false;
    let mut harness = isolated_project_harness(config);
    let project_root = harness.project_dir().unwrap();
    let file = project_root.join("only.txt");
    std::fs::write(&file, "only content").unwrap();

    harness.open_file(&file).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("only content");

    harness.editor_mut().close_tab();
    // Wait until the explorer (which is still allowed to auto-open here) is
    // on screen, then assert the `[No Name]` tab is absent from the tab bar.
    harness
        .wait_until(|h| h.screen_to_string().contains("File Explorer"))
        .unwrap();

    let tab_bar = harness.screen_row_text(TAB_BAR_ROW);
    assert!(
        !tab_bar.contains("[No Name]"),
        "Expected no `[No Name]` tab. Tab bar:\n{}",
        tab_bar
    );
}

/// Both options off → fully blank workspace: no file explorer, no
/// `[No Name]` tab. This is the workflow requested in issue #1753.
#[test]
fn test_close_last_buffer_blank_workspace_when_both_disabled() {
    let mut config = Config::default();
    config.file_explorer.auto_open_on_last_buffer_close = false;
    config.editor.auto_create_empty_buffer_on_last_buffer_close = false;
    let mut harness = isolated_project_harness(config);
    let project_root = harness.project_dir().unwrap();
    let file = project_root.join("only.txt");
    std::fs::write(&file, "only content").unwrap();

    harness.open_file(&file).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("only content");

    harness.editor_mut().close_tab();
    // Stable-screen wait: the original buffer's contents are gone and
    // nothing replaces them in the editor pane.
    harness
        .wait_until_stable(|h| !h.screen_to_string().contains("only content"))
        .unwrap();

    harness.assert_screen_not_contains("File Explorer");
    let tab_bar = harness.screen_row_text(TAB_BAR_ROW);
    assert!(
        !tab_bar.contains("[No Name]"),
        "Expected no `[No Name]` tab. Tab bar:\n{}",
        tab_bar
    );
}

/// Editor with `left.txt` active in the left pane (beside an unnamed buffer
/// holding `left_draft`, when given) and a vertical split whose right pane's
/// only tab is the modified buffer `open_right_tab` opens there, which is
/// active. Returns the project root.
fn split_with_sole_modified_tab(
    harness: &mut EditorTestHarness,
    left_draft: Option<&str>,
    open_right_tab: impl FnOnce(&mut EditorTestHarness),
) -> std::path::PathBuf {
    let root = harness.project_dir().unwrap();
    let left = root.join("left.txt");
    std::fs::write(&left, "left content").unwrap();
    harness.open_file(&left).unwrap();
    if let Some(draft) = left_draft {
        type_in_new_buffer(harness, draft);
        harness.open_file(&left).unwrap();
    }

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("split vert").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    open_right_tab(harness);
    // The new pane starts with `left.txt` too: drop it from this pane only,
    // so the modified buffer is the pane's sole tab.
    harness
        .send_key(KeyCode::PageUp, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('w'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    assert!(
        split_layout_shown(harness),
        "setup must leave two panes:\n{}",
        harness.screen_to_string()
    );
    root
}

fn type_in_new_buffer(harness: &mut EditorTestHarness, text: &str) {
    harness.new_buffer().unwrap();
    harness.type_text(text).unwrap();
}

/// Close the active (modified) tab with Alt+W and answer the
/// unsaved-changes dialog with `key`.
fn close_modified_tab_answering(harness: &mut EditorTestHarness, key: char) {
    harness
        .send_key(KeyCode::Char('w'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Unsaved Changes");
    harness
        .send_key(KeyCode::Char(key), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
}

/// A vertical split draws its separator through the tab-bar row, between
/// the two panes' tab bars.
fn split_layout_shown(harness: &EditorTestHarness) -> bool {
    use crate::common::harness::layout;
    harness
        .screen_row_text(layout::TAB_BAR_ROW as u16)
        .contains('│')
}

/// The left pane, alone on screen, still shows `left.txt` with its tabs
/// `expected_tabs`, and nothing of the closed pane is left.
fn assert_only_left_pane(harness: &EditorTestHarness, expected_tabs: &[&str], gone: &str) {
    use crate::common::harness::layout;
    let screen = harness.screen_to_string();
    assert!(
        !split_layout_shown(harness),
        "the emptied split must close:\n{screen}"
    );
    let tab_bar = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
    let tabs: Vec<&str> = tab_bar
        .split('×')
        .map(str::trim)
        .filter(|t| !t.is_empty() && *t != "+")
        .collect();
    assert_eq!(tabs, expected_tabs, "left pane tabs:\n{screen}");
    harness.assert_screen_contains("left content");
    harness.assert_screen_not_contains(gone);
}

/// Discarding the only tab of a split closes the split, leaving the other
/// pane's tabs and active buffer as they were.
#[test]
fn test_confirmed_close_collapses_split_on_discard() {
    let mut harness = EditorTestHarness::with_temp_project(120, 20).unwrap();
    split_with_sole_modified_tab(&mut harness, None, |h| type_in_new_buffer(h, "right draft"));

    close_modified_tab_answering(&mut harness, 'd');

    assert_only_left_pane(&harness, &["left.txt"], "right draft");
}

/// Same, when the other pane also holds an unsaved unnamed buffer: that
/// buffer must not take over the emptied pane, nor be lost.
#[test]
fn test_confirmed_close_collapses_split_on_discard_beside_unnamed_buffer() {
    let mut harness = EditorTestHarness::with_temp_project(120, 20).unwrap();
    split_with_sole_modified_tab(&mut harness, Some("left draft"), |h| {
        type_in_new_buffer(h, "right draft")
    });

    close_modified_tab_answering(&mut harness, 'd');

    assert_only_left_pane(&harness, &["left.txt", "[No Name]*"], "right draft");
}

/// Save on a file-backed buffer writes it, then closes its split.
#[test]
fn test_confirmed_close_collapses_split_on_save() {
    let mut harness = EditorTestHarness::with_temp_project(120, 20).unwrap();
    let mut right = std::path::PathBuf::new();
    split_with_sole_modified_tab(&mut harness, None, |h| {
        right = h.project_dir().unwrap().join("right.txt");
        std::fs::write(&right, "right content").unwrap();
        h.open_file(&right).unwrap();
        h.type_text("edited ").unwrap();
    });

    close_modified_tab_answering(&mut harness, 's');

    assert_eq!(
        std::fs::read_to_string(&right).unwrap(),
        "edited right content"
    );
    assert_only_left_pane(&harness, &["left.txt"], "right.txt");
}

/// Same, when the tab is closed from its menu while the other pane is
/// focused: saving must not leave the buffer behind as a tab of the focused
/// pane, which would keep the emptied split open.
#[test]
fn test_confirmed_close_collapses_split_on_save_from_inactive_pane() {
    let mut harness = EditorTestHarness::with_temp_project(120, 20).unwrap();
    let mut right = std::path::PathBuf::new();
    split_with_sole_modified_tab(&mut harness, None, |h| {
        right = h.project_dir().unwrap().join("right.txt");
        std::fs::write(&right, "right content").unwrap();
        h.open_file(&right).unwrap();
        h.type_text("edited ").unwrap();
    });
    // Focus the left pane by clicking into its text.
    let (col, row) = harness.find_text_on_screen("left content").unwrap();
    harness.mouse_click(col, row).unwrap();
    harness.render().unwrap();

    let (col, row) = harness.find_text_on_screen("right.txt").unwrap();
    harness.mouse_right_click(col, row).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Close Others");
    // The menu's first item is "Close"; its other entries read "Close …".
    let (col, row) = harness.find_text_on_screen("Close").unwrap();
    harness.mouse_click(col, row).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Unsaved Changes");
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        std::fs::read_to_string(&right).unwrap(),
        "edited right content"
    );
    assert_only_left_pane(&harness, &["left.txt"], "right.txt");
}

/// Save on an unnamed buffer asks for a name, writes the file, then closes
/// its split.
#[test]
fn test_confirmed_close_collapses_split_on_save_as() {
    let mut harness = EditorTestHarness::with_temp_project(120, 20).unwrap();
    let root =
        split_with_sole_modified_tab(&mut harness, None, |h| type_in_new_buffer(h, "right draft"));

    close_modified_tab_answering(&mut harness, 's');
    harness.assert_screen_contains("Save as:");
    let target = root.join("saved.txt");
    harness.type_text(target.to_str().unwrap()).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(std::fs::read_to_string(&target).unwrap(), "right draft");
    assert_only_left_pane(&harness, &["left.txt"], "right draft");
}

/// Cancel keeps the split and its modified tab.
#[test]
fn test_confirmed_close_collapses_split_not_on_cancel() {
    let mut harness = EditorTestHarness::with_temp_project(120, 20).unwrap();
    split_with_sole_modified_tab(&mut harness, None, |h| type_in_new_buffer(h, "right draft"));

    close_modified_tab_answering(&mut harness, 'c');

    harness.assert_screen_contains("Close cancelled");
    assert!(
        split_layout_shown(&harness),
        "cancel must keep the split:\n{}",
        harness.screen_to_string()
    );
    harness.assert_screen_contains("[No Name]*");
    harness.assert_screen_contains("right draft");
}
