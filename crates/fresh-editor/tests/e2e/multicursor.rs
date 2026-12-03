use crate::common::harness::EditorTestHarness;

/// Test that Ctrl+D with backward selection (Shift+Left) creates properly synced cursors
/// Issue #210: When selecting with Shift+Left and then creating a multiple cursor with Ctrl+D,
/// the cursors use unsynced offsets - one cursor is at start of selection, one at end.
/// This causes typing to produce incorrect results.
#[test]
fn test_add_cursor_next_match_with_backward_selection() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type some text with repeated words
    harness.type_text("foo bar foo").unwrap();
    harness.assert_buffer_content("foo bar foo");

    // Position cursor after first "foo" (at position 3)
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();

    // Verify cursor position
    let primary = harness.editor().active_cursors().primary();
    assert_eq!(
        primary.position, 3,
        "Cursor should be at position 3 after first 'foo'"
    );

    // Select backward with Shift+Left 3 times to select "foo"
    // This creates a backward selection: cursor at 0, anchor at 3
    harness
        .send_key(KeyCode::Left, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Left, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Left, KeyModifiers::SHIFT)
        .unwrap();

    // Verify backward selection: position=0 (cursor at start), anchor=3 (selection end)
    let primary = harness.editor().active_cursors().primary();
    assert_eq!(
        primary.position, 0,
        "After Shift+Left, cursor should be at start of selection"
    );
    assert_eq!(
        primary.anchor,
        Some(3),
        "After Shift+Left, anchor should be at end of selection"
    );

    // Add cursor at next "foo" match
    harness.editor_mut().add_cursor_at_next_match();
    harness.render().unwrap();

    // Should now have 2 cursors
    assert_eq!(harness.editor().active_cursors().iter().count(), 2);

    // CRITICAL: Both cursors should have the same relative position within their selections
    // The original cursor is at position 0 (start of selection 0..3)
    // The new cursor should also be at the start of its selection (8..11)
    // i.e., new cursor position should be 8, not 11
    for (id, cursor) in harness.editor().active_cursors().iter() {
        let selection = cursor
            .selection_range()
            .expect("Cursor should have selection");
        let is_at_start = cursor.position == selection.start;
        let is_at_end = cursor.position == selection.end;

        // Since original selection was backward (cursor at start), new cursor should also be at start
        assert!(
            is_at_start,
            "Cursor {:?} should be at start of selection. Position: {}, Selection: {:?}",
            id, cursor.position, selection
        );
        assert!(
            !is_at_end || selection.start == selection.end,
            "Cursor {:?} should NOT be at end of selection (unless collapsed). Position: {}, Selection: {:?}",
            id, cursor.position, selection
        );
    }

    // Type "X" to replace both selections - this should result in "X bar X"
    harness.type_text("X").unwrap();
    harness.render().unwrap();

    // Both "foo"s should be replaced with "X"
    harness.assert_buffer_content("X bar X");
}

/// Test that Ctrl+D with forward selection (Shift+Right) creates properly synced cursors
/// and typing replaces both selections correctly
#[test]
fn test_add_cursor_next_match_with_forward_selection() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type some text with repeated words
    harness.type_text("foo bar foo").unwrap();
    harness.assert_buffer_content("foo bar foo");

    // Select the first "foo" with forward selection (Shift+Right from position 0)
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::SHIFT)
        .unwrap();

    // Verify forward selection: position=3 (cursor at end), anchor=0 (selection start)
    let primary = harness.editor().active_cursors().primary();
    assert_eq!(
        primary.position, 3,
        "After Shift+Right, cursor should be at end of selection"
    );
    assert_eq!(
        primary.anchor,
        Some(0),
        "After Shift+Right, anchor should be at start of selection"
    );

    // Add cursor at next "foo" match
    harness.editor_mut().add_cursor_at_next_match();
    harness.render().unwrap();

    // Should now have 2 cursors
    assert_eq!(harness.editor().active_cursors().iter().count(), 2);

    // Type "X" to replace both selections - this should result in "X bar X"
    harness.type_text("X").unwrap();
    harness.render().unwrap();

    // Both "foo"s should be replaced with "X"
    harness.assert_buffer_content("X bar X");
}

/// Test adding cursor at next match with Ctrl+D (no typing, just cursor creation)
#[test]
fn test_add_cursor_next_match() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type some text with repeated words
    harness.type_text("foo bar foo baz foo").unwrap();
    harness.assert_buffer_content("foo bar foo baz foo");

    // Select the first "foo" (positions 0-3)
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::SHIFT)
        .unwrap();

    // Verify selection
    let primary = harness.editor().active_cursors().primary();
    assert_eq!(primary.position, 3);
    assert_eq!(primary.anchor, Some(0));

    // Press Ctrl+D to add cursor at next "foo"
    harness.editor_mut().add_cursor_at_next_match();
    harness.render().unwrap();

    // Should now have 2 cursors
    let cursors = &harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 2);

    // Press Ctrl+D again to add cursor at third "foo"
    harness.editor_mut().add_cursor_at_next_match();
    harness.render().unwrap();

    // Should now have 3 cursors
    let cursors = &harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 3);
}

/// Test adding cursor above with Ctrl+Alt+Up
#[test]
fn test_add_cursor_above() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create multiple lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Position cursor on Line 3
    harness.assert_buffer_content("Line 1\nLine 2\nLine 3");

    // Add cursor above (to Line 2)
    harness.editor_mut().add_cursor_above();
    harness.render().unwrap();

    // Should now have 2 cursors
    let cursors = &harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 2);

    // Add cursor above again (to Line 1)
    harness.editor_mut().add_cursor_above();
    harness.render().unwrap();

    // Should now have 3 cursors
    let cursors = &harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 3);
}

/// Test adding cursor below with Ctrl+Alt+Down
#[test]
fn test_add_cursor_below() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create multiple lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Position cursor on Line 1
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add cursor below (to Line 2)
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should now have 2 cursors
    let cursors = &harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 2);

    // Add cursor below again (to Line 3)
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should now have 3 cursors
    let cursors = &harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 3);
}

/// Test multi-cursor typing
#[test]
fn test_multi_cursor_typing() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create three lines with more content
    harness.type_text("aaa\nbbb\nccc\nddd").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add cursors - each time we add a cursor below, the new cursor becomes primary
    // So we can continue adding cursors below
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1 and 2
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1, 2, and 3

    // Should have 3 cursors
    let cursor_count = harness.editor().active_cursors().iter().count();
    assert_eq!(cursor_count, 3, "Should have 3 cursors");

    // Type "xyz" with all three cursors
    harness.type_text("xyz").unwrap();

    // Verify the complete buffer content
    harness.assert_buffer_content("xyzaaa\nxyzbbb\nxyzccc\nddd");
}

/// Test removing secondary cursors with Esc
#[test]
fn test_remove_secondary_cursors() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create multiple lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Add cursors above
    harness.editor_mut().add_cursor_above();
    harness.editor_mut().add_cursor_above();

    // Should have 3 cursors
    assert_eq!(harness.editor().active_cursors().iter().count(), 3);

    // Remove secondary cursors
    harness.editor_mut().active_cursors_mut().remove_secondary();
    harness.render().unwrap();

    // Should have only 1 cursor now
    assert_eq!(harness.editor().active_cursors().iter().count(), 1);
}

/// Test multi-cursor undo atomicity
/// When using multiple cursors, undo should undo all cursor actions in one step
#[test]
fn test_multi_cursor_undo_atomic() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create three lines with more content (matching the working test)
    harness.type_text("aaa\nbbb\nccc\nddd").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add cursors - each time we add a cursor below, the new cursor becomes primary
    // So we can continue adding cursors below
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1 and 2
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1, 2, and 3

    // Should have 3 cursors
    let cursor_count = harness.editor().active_cursors().iter().count();
    assert_eq!(cursor_count, 3, "Should have 3 cursors");

    // Type "xyz" with all three cursors - this should create a batch event
    harness.type_text("xyz").unwrap();

    // Verify the complete buffer content after typing
    harness.assert_buffer_content("xyzaaa\nxyzbbb\nxyzccc\nddd");

    // Undo 3 times (one for each character typed) - each undo removes one char from all cursors
    for _ in 0..3 {
        harness
            .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
    }

    // All "xyz" should be gone after undoing all 3 character insertions
    harness.assert_buffer_content("aaa\nbbb\nccc\nddd");

    // Redo 3 times - this should restore all characters
    for _ in 0..3 {
        harness
            .send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
    }

    // All "xyz" should be back after redoing all 3
    harness.assert_buffer_content("xyzaaa\nxyzbbb\nxyzccc\nddd");
}

/// Test multi-cursor delete undo atomicity
#[test]
fn test_multi_cursor_delete_undo_atomic() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create three lines
    harness.type_text("aaa\nbbb\nccc").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add two more cursors
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();

    // Should have 3 cursors
    assert_eq!(harness.editor().active_cursors().iter().count(), 3);

    // Delete forward at all three cursors - should delete 'a', 'b', 'c'
    harness
        .send_key(KeyCode::Delete, KeyModifiers::NONE)
        .unwrap();

    // Verify first character deleted from each line
    harness.assert_buffer_content("aa\nbb\ncc");

    // Undo once - should restore all three characters
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // All characters should be restored
    harness.assert_buffer_content("aaa\nbbb\nccc");
}

/// Test that adding cursors can be undone
#[test]
fn test_add_cursor_undo() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create three lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Should start with 1 cursor
    assert_eq!(harness.editor().active_cursors().count(), 1);

    // Add a cursor below
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should now have 2 cursors
    assert_eq!(harness.editor().active_cursors().count(), 2);

    // Add another cursor below
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should now have 3 cursors
    assert_eq!(harness.editor().active_cursors().count(), 3);

    // Undo - should remove the last cursor added
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should be back to 2 cursors
    assert_eq!(harness.editor().active_cursors().count(), 2);

    // Undo again - should remove the second cursor
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should be back to 1 cursor
    assert_eq!(harness.editor().active_cursors().count(), 1);

    // Redo - should add cursor back
    harness
        .send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should be back to 2 cursors
    assert_eq!(harness.editor().active_cursors().count(), 2);
}

/// Test that removing cursors can be undone
/// Note: Ignored - cursor removal undo behavior may not restore cursors
/// depending on how undo history handles cursor state
#[test]
#[ignore]
fn test_remove_cursor_undo() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create three lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add two cursors
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();

    // Should have 3 cursors
    assert_eq!(harness.editor().active_cursors().count(), 3);

    // Remove secondary cursors (using Escape)
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Should be back to 1 cursor
    assert_eq!(harness.editor().active_cursors().count(), 1);

    // Undo - should restore the secondary cursors
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should be back to 3 cursors
    assert_eq!(harness.editor().active_cursors().count(), 3);

    // Redo - should remove them again
    harness
        .send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should be back to 1 cursor
    assert_eq!(harness.editor().active_cursors().count(), 1);
}

/// Test undo beyond cursor add removes the cursor and undoes the edit
#[test]
fn test_undo_beyond_cursor_add() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create three lines
    harness.type_text("aaa\nbbb\nccc").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Should start with 1 cursor
    assert_eq!(harness.editor().active_cursors().count(), 1);

    // Add a cursor below
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should now have 2 cursors
    assert_eq!(harness.editor().active_cursors().count(), 2);

    // Type "xyz" with both cursors
    harness.type_text("xyz").unwrap();

    // Verify the complete buffer content after typing
    harness.assert_buffer_content("xyzaaa\nxyzbbb\nccc");

    // Undo 3 times (one for each character typed) - each undo removes one char from all cursors
    for _ in 0..3 {
        harness
            .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
    }

    // "xyz" should be gone, but we should still have 2 cursors
    harness.assert_buffer_content("aaa\nbbb\nccc");
    assert_eq!(harness.editor().active_cursors().count(), 2);

    // Undo again - should remove the second cursor
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should be back to 1 cursor
    assert_eq!(harness.editor().active_cursors().count(), 1);

    // Redo - should add the cursor back
    harness
        .send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should have 2 cursors again
    assert_eq!(harness.editor().active_cursors().count(), 2);

    // Redo 3 times - should redo all 3 character insertions
    for _ in 0..3 {
        harness
            .send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
    }

    // "xyz" should be back
    harness.assert_buffer_content("xyzaaa\nxyzbbb\nccc");
}

/// Test that status bar shows cursor count when multiple cursors exist
#[test]
fn test_multi_cursor_status_bar_indicator() {
    use crossterm::event::{KeyCode, KeyModifiers};
    // 120×24 instead of 80×24: with the {{remote}} indicator on the
    // default status bar, the trailing Messages element is
    // ellipsis-truncated at 80 cols. The widening keeps the
    // assertions below readable.
    let mut harness = EditorTestHarness::new(120, 24).unwrap();

    // Create three lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Render to capture initial state
    harness.render().unwrap();

    // Status bar should NOT show cursor count when single cursor
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains(" cursors"),
        "Should not show cursor count with single cursor"
    );

    // Add a cursor below
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Status bar should show "2 cursors"
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("2 cursors"),
        "Status bar should show '2 cursors'. Screen:\n{screen}"
    );

    // Add another cursor
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Status bar should show "3 cursors"
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("3 cursors"),
        "Status bar should show '3 cursors'. Screen:\n{screen}"
    );

    // Remove secondary cursors
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Status bar should NOT show cursor count again
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains(" cursors"),
        "Should not show cursor count after removing cursors"
    );
}

/// Test that all cursors are visible in the viewport
#[test]
fn test_all_cursors_visible_in_viewport() {
    use crossterm::event::{KeyCode, KeyModifiers};
    use ratatui::style::Modifier;
    let mut harness = EditorTestHarness::new_no_wrap(80, 24).unwrap();

    // Create three lines
    harness.type_text("Line 1\nLine 2\nLine 3").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add two more cursors
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should have 3 cursors
    assert_eq!(harness.cursor_count(), 3);

    // Now verify that all 3 cursors are visible with some kind of styling
    // (In the viewport, we should see styled characters at cursor positions)
    // Line 1, Line 2, Line 3 all start at column 0, so we should check
    // that there's cursor styling at the 'L' of each line

    // Get the y-coordinates of the three lines (after tab bar)
    // Tab bar is 1 line, content starts at y=1
    // But we also need to account for line numbers (gutter)
    // Line numbers take up some space (e.g., "1 ", "2 ", "3 ")
    // Let's check multiple x positions to find the cursor

    let line_y_positions = vec![1, 2, 3]; // y positions of the three lines

    let mut cursor_indicators_found = 0;

    for y in line_y_positions {
        // Check multiple x positions (accounting for line numbers/gutter)
        // Try x=0 through x=10 to find reversed characters
        for x in 0..10 {
            if let Some(style) = harness.get_cell_style(x, y) {
                // Cursor should have REVERSED modifier
                if style.add_modifier.contains(Modifier::REVERSED) {
                    cursor_indicators_found += 1;
                    break; // Found cursor on this line, move to next line
                }
            }
        }
    }

    assert!(
        cursor_indicators_found >= 2,
        "Expected at least 2 visible cursors (secondary cursors), found {cursor_indicators_found}"
    );
}

/// Test comprehensive multi-cursor editing with multiple 'abc' lines
/// This test uses the exact same pattern as test_multi_cursor_typing but with 'abc' content
#[test]
fn test_multi_cursor_comprehensive_abc_editing() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create multiple lines with 'abc' - matching test_multi_cursor_typing pattern
    // Note: Using varied content to avoid any potential cursor normalization issues
    harness.type_text("abc1\nabc2\nabc3\nabc4").unwrap();

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add cursors - each time we add a cursor below, the new cursor becomes primary
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1 and 2
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1, 2, and 3
    harness.editor_mut().add_cursor_below(); // Now we have cursors on line 1, 2, 3, and 4

    // Should have 4 cursors
    let cursor_count = harness.editor().active_cursors().iter().count();
    assert_eq!(cursor_count, 4, "Should have 4 cursors");

    // Test 1: Type "xyz" with all four cursors
    harness.type_text("xyz").unwrap();

    // Verify the complete buffer content after typing
    harness.assert_buffer_content("xyzabc1\nxyzabc2\nxyzabc3\nxyzabc4");

    // Test 2: Undo 3 times (one per character) should remove all "xyz"
    for _ in 0..3 {
        harness
            .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();
    }

    // Verify content is restored after undo
    harness.assert_buffer_content("abc1\nabc2\nabc3\nabc4");

    // Verify we still have 4 cursors after undo
    assert_eq!(harness.editor().active_cursors().iter().count(), 4);
}

/// Test single cursor visibility - comprehensive test moving through every position
#[test]
fn test_single_cursor_visible() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new_no_wrap(80, 24).unwrap();

    // Create multiple lines with various content
    harness
        .type_text("Hello World\nSecond Line Here\nThird Line\nFourth")
        .unwrap();

    let expected_content = "Hello World\nSecond Line Here\nThird Line\nFourth";
    harness.assert_buffer_content(expected_content);

    // Move to start of document
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Expected positions for "Hello World\nSecond Line Here\nThird Line\nFourth"
    let expected_chars = vec![
        'H', 'e', 'l', 'l', 'o', ' ', 'W', 'o', 'r', 'l', 'd',  // end of line 1
        '\n', // newline is at position 11
    ];

    println!("\nStarting comprehensive cursor visibility test...");
    println!("Testing first line: 'Hello World'");

    // Move through first line character by character
    for (step, expected_char) in expected_chars.iter().enumerate() {
        harness.render().unwrap();

        let cursor_pos = harness.cursor_position();
        println!("\nStep {step}: cursor at buffer position {cursor_pos}");

        // Find cursor on screen using the harness's cursor detection
        let cursors = harness.find_all_cursors();
        assert!(
            !cursors.is_empty(),
            "Step {step}: Cursor not visible at buffer position {cursor_pos}! Expected char: '{expected_char}'"
        );

        let (x, y, char_at_cursor, _is_primary) = &cursors[0];
        println!("  Screen position: ({x}, {y}), char: '{char_at_cursor}'");

        // For newline, we expect to see a space since we add it for visibility
        if *expected_char == '\n' {
            println!("  At newline - expecting space or newline indicator");
        } else {
            // Verify the character matches (accounting for rendered character)
            let expected_str = expected_char.to_string();
            assert_eq!(
                *char_at_cursor, expected_str,
                "Step {step}: Cursor at wrong character. Expected '{expected_str}', got '{char_at_cursor}'"
            );
        }

        // Move right for next iteration
        if step < expected_chars.len() - 1 {
            harness
                .send_key(KeyCode::Right, KeyModifiers::NONE)
                .unwrap();
        }
    }

    println!("\nTesting navigation to second line...");

    // Move to start of second line
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    let after_down = harness.cursor_position();
    println!("After Down: cursor at buffer position {after_down}");

    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    let after_home = harness.cursor_position();
    println!("After Home: cursor at buffer position {after_home}");

    harness.render().unwrap();

    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor should be visible at start of second line"
    );
    let (x, y, char_at_cursor, _is_primary) = &cursors[0];
    println!(
        "At start of line 2: screen ({x}, {y}), char: '{char_at_cursor}', buffer pos: {after_home}"
    );

    // Position 12 should be 'S' (first char of "Second")
    // But we need to be flexible in case the cursor is shown differently
    if after_home == 12 {
        // If we're at the 'S', it should show 'S' with REVERSED
        assert_eq!(*char_at_cursor, "S", "Should be at 'S' of 'Second'");
    } else {
        println!("WARNING: Cursor not at expected position 12, it's at {after_home}");
    }

    // Move through "Second" character by character
    let second_chars = ['S', 'e', 'c', 'o', 'n', 'd'];
    for (i, expected_char) in second_chars.iter().enumerate() {
        harness.render().unwrap();

        let cursors = harness.find_all_cursors();
        assert!(
            !cursors.is_empty(),
            "Cursor not visible at char {i} of 'Second'"
        );

        let (_, _, char_at_cursor, _is_primary) = &cursors[0];
        let expected_str = expected_char.to_string();
        assert_eq!(
            *char_at_cursor, expected_str,
            "At position {i} of 'Second': expected '{expected_str}', got '{char_at_cursor}'"
        );

        if i < second_chars.len() - 1 {
            harness
                .send_key(KeyCode::Right, KeyModifiers::NONE)
                .unwrap();
        }
    }

    println!("\nTesting vertical navigation...");

    // Test moving up and down
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor should be visible after moving down"
    );
    println!("After Down: cursor at {:?}", cursors[0]);

    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor should be visible after moving up"
    );
    println!("After Up: cursor at {:?}", cursors[0]);

    // Move to end of document
    harness
        .send_key(KeyCode::End, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor should be visible at end of document"
    );
    println!("At end of document: cursor at {:?}", cursors[0]);

    println!("\nCursor visibility test completed successfully!");
}

/// Test cursor visibility on empty lines
#[test]
fn test_cursor_visible_on_empty_line() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Start with empty buffer (empty line)
    harness.render().unwrap();

    // Should have exactly 1 cursor
    assert_eq!(harness.cursor_count(), 1);

    // Cursor should be visible on the empty line
    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor should be visible on empty line"
    );
    assert_eq!(cursors.len(), 1, "Should have exactly 1 visible cursor");

    // Type some text, then delete it to create an empty line again
    harness.type_text("Test").unwrap();
    for _ in 0..4 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }
    harness.render().unwrap();

    // Cursor should still be visible on empty line
    let cursors_after_delete = harness.find_all_cursors();
    assert!(
        !cursors_after_delete.is_empty(),
        "Cursor should be visible on empty line after deleting text"
    );

    // Add multiple empty lines and test cursor on different empty lines
    harness.type_text("\n\n\n").unwrap();
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Cursor should be visible on the empty line we moved to
    let cursors_on_middle_empty = harness.find_all_cursors();
    assert!(
        !cursors_on_middle_empty.is_empty(),
        "Cursor should be visible on middle empty line"
    );
}

/// Test cursor visibility when editor first opens with empty buffer
#[test]
fn test_cursor_visible_on_initial_empty_buffer() {
    // Create harness with empty buffer (simulates opening editor)
    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.render().unwrap();

    println!("Testing initial empty buffer cursor visibility...");
    println!(
        "Buffer length: {}",
        harness.editor().active_state().buffer.len()
    );
    println!(
        "Cursor position: {}",
        harness.editor().active_cursors().primary().position
    );

    // Use the harness's cursor detection which handles both hardware cursor and REVERSED cells
    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor must be visible when editor opens with empty buffer"
    );

    let (x, y, char_at_cursor, is_primary) = &cursors[0];
    println!(
        "Found cursor at screen position ({x}, {y}): '{char_at_cursor}' (primary: {is_primary})"
    );
    assert!(*is_primary, "The only cursor should be the primary cursor");

    // CRITICAL: The cursor must NOT be in the gutter area (column 0-7 typically)
    // It should be at the content area, which starts after the gutter
    let gutter_width = harness.editor().active_state().margins.left_total_width();
    println!("Gutter width: {}", gutter_width);
    println!("Cursor screen position: ({}, {})", x, y);
    println!(
        "Margins enabled: {}",
        harness.editor().active_state().margins.left_config.enabled
    );
    assert!(
        *x >= gutter_width as u16,
        "Cursor x position ({}) must be >= gutter width ({}) - cursor should not be in gutter area",
        x,
        gutter_width
    );
}

/// Test cursor position after Ctrl+End in various buffer states
/// This verifies the cursor renders at the correct screen position, not in the gutter
#[test]
fn test_ctrl_end_cursor_position() {
    use crossterm::event::{KeyCode, KeyModifiers};

    // Test 1: Empty buffer - Ctrl+End should keep cursor at (gutter_width, content_start_y)
    {
        let mut harness = EditorTestHarness::new(80, 24).unwrap();
        harness.render().unwrap();

        let gutter_width = harness.editor().active_state().margins.left_total_width();
        println!("Test 1: Empty buffer");
        println!("  Gutter width: {}", gutter_width);

        // Press Ctrl+End to jump to end of buffer
        harness
            .send_key(KeyCode::End, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        let (cursor_x, _cursor_y) = harness.screen_cursor_position();
        println!("  Cursor x after Ctrl+End: {}", cursor_x);
        assert!(
            cursor_x >= gutter_width as u16,
            "Empty buffer: Cursor x ({}) should be >= gutter width ({})",
            cursor_x,
            gutter_width
        );
    }

    // Test 2: Buffer with trailing newline - Ctrl+End should put cursor on empty line after newline
    // The implicit line after the newline should have a line number in the gutter
    {
        let mut harness = EditorTestHarness::new(80, 24).unwrap();
        harness.type_text("hello\n").unwrap();
        harness.render().unwrap();

        let gutter_width = harness.editor().active_state().margins.left_total_width();
        println!("Test 2: Buffer with trailing newline 'hello\\n'");
        println!("  Gutter width: {}", gutter_width);

        // Press Ctrl+End to jump to end of buffer
        harness
            .send_key(KeyCode::End, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        let (cursor_x, cursor_y) = harness.screen_cursor_position();
        println!(
            "  Cursor position after Ctrl+End: ({}, {})",
            cursor_x, cursor_y
        );
        assert!(
            cursor_x >= gutter_width as u16,
            "Trailing newline: Cursor x ({}) should be >= gutter width ({})",
            cursor_x,
            gutter_width
        );

        // Check that the gutter shows a line number for the implicit line after the newline
        // The cursor should be on line 2 (0-indexed y position relative to content area)
        // Get the row text where cursor is positioned and check the gutter
        let row_text = harness.get_row_text(cursor_y);
        println!("  Row text at cursor y={}: '{}'", cursor_y, row_text);

        // The gutter should contain "2" for line 2 (the implicit line after "hello\n")
        // Gutter format is typically: " N │" where N is right-aligned line number
        let gutter_text: String = row_text.chars().take(gutter_width).collect();
        println!("  Gutter text: '{}'", gutter_text);
        assert!(
            gutter_text.contains("2"),
            "Trailing newline: Gutter should show line number 2 for the implicit line, got: '{}'",
            gutter_text
        );
    }

    // Test 3: Buffer ending with empty line (two newlines) - Ctrl+End on last empty line
    {
        let mut harness = EditorTestHarness::new(80, 24).unwrap();
        harness.type_text("hello\n\n").unwrap();
        harness.render().unwrap();

        let gutter_width = harness.editor().active_state().margins.left_total_width();
        println!("Test 3: Buffer with empty line 'hello\\n\\n'");
        println!("  Gutter width: {}", gutter_width);

        // Press Ctrl+End to jump to end of buffer
        harness
            .send_key(KeyCode::End, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        let (cursor_x, _cursor_y) = harness.screen_cursor_position();
        println!("  Cursor x after Ctrl+End: {}", cursor_x);
        assert!(
            cursor_x >= gutter_width as u16,
            "Empty line: Cursor x ({}) should be >= gutter width ({})",
            cursor_x,
            gutter_width
        );
    }

    // Test 4: Buffer without trailing newline - Ctrl+End should put cursor after last char
    {
        let mut harness = EditorTestHarness::new(80, 24).unwrap();
        harness.type_text("hello").unwrap();
        harness.render().unwrap();

        let gutter_width = harness.editor().active_state().margins.left_total_width();
        println!("Test 4: Buffer without trailing newline 'hello'");
        println!("  Gutter width: {}", gutter_width);

        // Press Ctrl+End to jump to end of buffer
        harness
            .send_key(KeyCode::End, KeyModifiers::CONTROL)
            .unwrap();
        harness.render().unwrap();

        let (cursor_x, _cursor_y) = harness.screen_cursor_position();
        println!("  Cursor x after Ctrl+End: {}", cursor_x);
        // Cursor should be at gutter_width + 5 (after "hello")
        let expected_x = gutter_width as u16 + 5;
        assert!(
            cursor_x >= gutter_width as u16,
            "No trailing newline: Cursor x ({}) should be >= gutter width ({})",
            cursor_x,
            gutter_width
        );
        assert_eq!(
            cursor_x, expected_x,
            "No trailing newline: Cursor x ({}) should be at end of 'hello' ({})",
            cursor_x, expected_x
        );
    }
}

/// Test cursor visibility when opening a file
#[test]
fn test_cursor_visible_when_opening_file() {
    use std::fs;
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test.txt");
    fs::write(&file_path, "Hello World\nSecond Line").unwrap();

    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    println!("Testing cursor visibility when opening file...");
    println!(
        "Buffer content: {}",
        harness.editor().active_state().buffer.to_string().unwrap()
    );
    println!(
        "Buffer length: {}",
        harness.editor().active_state().buffer.len()
    );
    println!(
        "Cursor position: {}",
        harness.editor().active_cursors().primary().position
    );

    // Use the harness's cursor detection which handles both hardware cursor and REVERSED cells
    let cursors = harness.find_all_cursors();
    assert!(
        !cursors.is_empty(),
        "Cursor must be visible when opening a file"
    );

    let (x, y, char_at_cursor, is_primary) = &cursors[0];
    println!(
        "Found cursor at screen position ({x}, {y}): '{char_at_cursor}' (primary: {is_primary})"
    );
    assert!(*is_primary, "The only cursor should be the primary cursor");
}

/// Test to investigate cursor behavior with identical line content
#[test]
fn test_identical_lines_cursor_positions() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create multiple lines with IDENTICAL content
    harness.type_text("abc\nabc\nabc\nabc").unwrap();
    harness.assert_buffer_content("abc\nabc\nabc\nabc");

    // Go to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Get initial cursor position
    let initial_pos = harness.cursor_position();
    println!("Initial cursor position: {initial_pos}");

    // Add first cursor below
    harness.editor_mut().add_cursor_below();
    println!("After adding 1st cursor below:");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!(
            "  Cursor {:?}: position={}, anchor={:?}",
            id, cursor.position, cursor.anchor
        );
    }

    // Add second cursor below
    harness.editor_mut().add_cursor_below();
    println!("After adding 2nd cursor below:");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!(
            "  Cursor {:?}: position={}, anchor={:?}",
            id, cursor.position, cursor.anchor
        );
    }

    // Add third cursor below
    harness.editor_mut().add_cursor_below();
    println!("After adding 3rd cursor below:");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!(
            "  Cursor {:?}: position={}, anchor={:?}",
            id, cursor.position, cursor.anchor
        );
    }

    let cursor_count = harness.editor().active_cursors().iter().count();
    println!("Total cursors: {cursor_count}");
    assert_eq!(cursor_count, 4, "Should have 4 cursors");

    // Type "xyz"
    harness.type_text("xyz").unwrap();

    // Verify the complete buffer content
    harness.assert_buffer_content("xyzabc\nxyzabc\nxyzabc\nxyzabc");
}

/// Test multi-cursor End key movement - all cursors should move to end of their respective lines
/// Issue #632: When multiple cursors press End, they should all be at end of their lines
/// and visible at the correct positions (not at start of line)
#[test]
fn test_multi_cursor_end_key_positioning() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new_no_wrap(80, 24).unwrap();

    // Create multiple lines with different content
    harness.type_text("Hello\nWorld\nTest").unwrap();
    harness.assert_buffer_content("Hello\nWorld\nTest");

    // Go to start of document
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Add cursors on all three lines
    harness.editor_mut().add_cursor_below(); // Cursor on line 2
    harness.editor_mut().add_cursor_below(); // Cursor on line 3
    harness.render().unwrap();

    // Should have 3 cursors
    assert_eq!(harness.cursor_count(), 3);

    // Print initial cursor positions
    println!("Before End key:");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!("  Cursor {:?}: position={}", id, cursor.position);
    }

    // Press End key to move all cursors to end of their lines
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Print cursor positions after End key
    println!("\nAfter End key:");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!("  Cursor {:?}: position={}", id, cursor.position);
    }

    // Verify cursor positions:
    // Line 1: "Hello\n" (0-5), cursor should be at 5 (on \n)
    // Line 2: "World\n" (6-11), cursor should be at 11 (on \n)
    // Line 3: "Test" (12-15), cursor should be at 16 (after last char, no newline)
    let positions: Vec<usize> = harness
        .editor()
        .active_cursors()
        .iter()
        .map(|(_, c)| c.position)
        .collect();

    // Each cursor should be at the end of its respective line
    assert!(
        positions.contains(&5),
        "Should have cursor at position 5 (end of 'Hello')"
    );
    assert!(
        positions.contains(&11),
        "Should have cursor at position 11 (end of 'World')"
    );
    assert!(
        positions.contains(&16),
        "Should have cursor at position 16 (end of 'Test')"
    );

    // Find all visible cursors
    let visible_cursors = harness.find_all_cursors();
    println!("\nVisible cursors on screen:");
    for (x, y, char_at, is_primary) in &visible_cursors {
        println!(
            "  Screen ({}, {}): char='{}', primary={}",
            x, y, char_at, is_primary
        );
    }

    // Should have 3 visible cursors (1 primary + 2 secondary)
    assert!(
        visible_cursors.len() >= 3,
        "Should have 3 visible cursors, found {}. Screen:\n{}",
        visible_cursors.len(),
        harness.screen_to_string()
    );

    // Verify cursors are at different y positions (different lines)
    let y_positions: Vec<u16> = visible_cursors.iter().map(|(_, y, _, _)| *y).collect();
    let unique_y_positions: std::collections::HashSet<_> = y_positions.iter().collect();
    assert_eq!(
        unique_y_positions.len(),
        3,
        "Cursors should be on 3 different lines. Y positions: {:?}",
        y_positions
    );

    // Verify cursors are NOT at the start of lines (x should be > gutter width)
    let gutter_width = harness.editor().active_state().margins.left_total_width() as u16;
    for (x, y, char_at, _) in &visible_cursors {
        // Cursor at end of line should have x > gutter_width + 0 (i.e., not at column 0 of content)
        // "Hello" is 5 chars, "World" is 5 chars, "Test" is 4 chars
        // So cursors should be at x = gutter_width + 5, gutter_width + 5, gutter_width + 4
        println!(
            "Cursor at ({}, {}): char='{}', gutter_width={}",
            x, y, char_at, gutter_width
        );
        assert!(
            *x > gutter_width,
            "Cursor at y={} should be past column 0 (x={} should be > gutter_width={}). This cursor is at the START of line instead of END!",
            y, x, gutter_width
        );
    }
}

/// Test that pressing Esc returns to original cursor position, not last added cursor
#[test]
fn test_esc_returns_to_original_cursor_position() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Create multiple lines
    harness
        .type_text("Line 1\nLine 2\nLine 3\nLine 4\nLine 5")
        .unwrap();
    harness.assert_buffer_content("Line 1\nLine 2\nLine 3\nLine 4\nLine 5");

    // Go to start of Line 1
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Get the original cursor position (should be at start of Line 1, position 0)
    let original_position = harness.cursor_position();
    println!("Original cursor position: {original_position} (should be at start of Line 1)");
    assert_eq!(original_position, 0, "Should start at position 0");

    // Add cursors to lines below (Line 2, 3, 4)
    harness.editor_mut().add_cursor_below(); // Add to Line 2
    harness.editor_mut().add_cursor_below(); // Add to Line 3
    harness.editor_mut().add_cursor_below(); // Add to Line 4

    // Should have 4 cursors now
    assert_eq!(harness.editor().active_cursors().iter().count(), 4);

    // Print cursor positions for debugging
    println!("After adding cursors:");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!("  Cursor {:?}: position={}", id, cursor.position);
    }

    // The "primary" cursor is now at Line 4 (the last one we added)
    // But when we press Esc, we expect to return to Line 1 (original position)

    // Press Esc to remove secondary cursors
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Should have only 1 cursor now
    assert_eq!(harness.editor().active_cursors().iter().count(), 1);

    // The cursor should be at the ORIGINAL position (Line 1, position 0)
    // NOT at the last added cursor position (Line 4)
    let final_position = harness.cursor_position();
    println!("Final cursor position: {final_position} (should be back at original position 0)");

    assert_eq!(
        final_position, original_position,
        "After pressing Esc, cursor should return to original position {original_position} but is at {final_position}"
    );
}

/// Test auto-close parentheses with multiple cursors on separate lines
/// Repro: Create file, add 3 empty lines, go to first line, add 2 cursors below, type "foo()"
/// Issue: Auto-close parentheses may interfere with multiple cursor editing
#[test]
fn test_auto_close_parens_multiple_cursors() {
    use crate::common::harness::HarnessOptions;
    use crossterm::event::{KeyCode, KeyModifiers};
    use fresh::config::Config;
    use std::fs;
    use tempfile::TempDir;

    // Create harness with auto_indent enabled (required for auto-close)
    let mut config = Config::default();
    config.editor.auto_indent = true;
    let mut harness = EditorTestHarness::create(
        80,
        24,
        HarnessOptions::new()
            .with_config(config)
            .without_empty_plugins_dir(),
    )
    .unwrap();

    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("test.py");
    // Create file with .py extension so it's recognized as Python
    fs::write(&file_path, "").unwrap();

    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Verify language is detected as Python (for auto-close to work)
    let language = harness.editor().active_state().language.clone();
    println!("Detected language: {}", language);
    assert_eq!(language, "python", "File should be detected as Python");

    // =========================================================================
    // STEP 1: First verify auto-close works with SINGLE cursor
    // =========================================================================
    harness.type_text("test(").unwrap();
    harness.render().unwrap();

    let single_cursor_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        single_cursor_content, "test()",
        "BASELINE: Auto-close should work with single cursor. Got: {:?}",
        single_cursor_content
    );
    println!(
        "✓ Single cursor auto-close works: {:?}",
        single_cursor_content
    );

    // Clear and start fresh for multi-cursor test
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap(); // Select all
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap(); // Delete
    harness.render().unwrap();

    // =========================================================================
    // STEP 2: Now test with multiple cursors
    // =========================================================================

    // Create three empty lines by pressing Enter 3 times
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Buffer should be "\n\n\n" (3 newlines)
    harness.assert_buffer_content("\n\n\n");

    // Go to the first line
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Add two cursors below (so we have cursors on lines 1, 2, and 3)
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Should have 3 cursors
    assert_eq!(
        harness.editor().active_cursors().iter().count(),
        3,
        "Should have 3 cursors"
    );

    // Print cursor positions before typing
    println!("\nBefore typing 'foo()':");
    for (id, cursor) in harness.editor().active_cursors().iter() {
        println!("  Cursor {:?}: position={}", id, cursor.position);
    }

    // Type "foo" character by character
    harness.type_text("foo").unwrap();
    harness.render().unwrap();

    println!("\nAfter typing 'foo':");
    println!("Buffer: {:?}", harness.get_buffer_content().unwrap());

    // Now type '(' - this should auto-close to '()'
    harness.type_text("(").unwrap();
    harness.render().unwrap();

    println!("\nAfter typing '(':");
    println!("Buffer: {:?}", harness.get_buffer_content().unwrap());

    // Buffer should now have "foo()" on each of the 3 lines
    // Expected: "foo()\nfoo()\nfoo()\n"
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, "foo()\nfoo()\nfoo()\n",
        "Auto-close should have added closing paren on ALL lines with multiple cursors. Buffer: {:?}",
        buffer_content
    );
    println!("✓ Auto-close works with multiple cursors");

    // Now type ')' - this should skip over the existing ')' on ALL cursors (not add another)
    harness.type_text(")").unwrap();
    harness.render().unwrap();

    println!("\nAfter typing ')':");
    println!("Buffer: {:?}", harness.get_buffer_content().unwrap());

    // Final buffer should be "foo()\nfoo()\nfoo()\n" - no double parens
    // BUG: With multiple cursors, skip-over positions are miscalculated causing
    // `)` to be inserted at wrong positions instead of skipping
    let final_buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        final_buffer, "foo()\nfoo()\nfoo()\n",
        "Skip-over should work with multiple cursors - typing ')' should skip existing ')' on ALL lines. Got: {:?}",
        final_buffer
    );
}

/// Test that cut with multiple cursor selections works correctly
/// Each cursor has a selection, and cut should remove all selected text
#[test]
fn test_multicursor_cut() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type content with repeated words
    harness
        .type_text("hello world\nhello world\nhello world\n")
        .unwrap();
    harness.render().unwrap();

    // Move to beginning
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Add cursors below (should have 3 cursors, one per line)
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Verify 3 cursors
    assert_eq!(
        harness.editor().active_cursors().iter().count(),
        3,
        "Should have 3 cursors"
    );

    // Select "hello" on each line with Shift+End (word at start of each line)
    // First, select the word "hello" by pressing Shift+Right 5 times
    for _ in 0..5 {
        harness
            .send_key(KeyCode::Right, KeyModifiers::SHIFT)
            .unwrap();
    }
    harness.render().unwrap();

    // Verify all cursors have selections
    for (id, cursor) in harness.editor().active_cursors().iter() {
        assert!(
            cursor.selection_range().is_some(),
            "Cursor {:?} should have a selection",
            id
        );
        let range = cursor.selection_range().unwrap();
        assert_eq!(
            range.end - range.start,
            5,
            "Selection should be 5 characters (hello), got {}",
            range.end - range.start
        );
    }

    // Perform cut (Ctrl+X)
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Buffer should now have " world" on each line (hello removed)
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, " world\n world\n world\n",
        "Cut should remove 'hello' from all lines. Got: {:?}",
        buffer_content
    );
}

/// Test that cut with multiple non-overlapping selections preserves correct positions
#[test]
fn test_multicursor_cut_same_line() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type content with two instances of "foo" on same line
    harness.type_text("foo bar foo baz").unwrap();
    harness.render().unwrap();

    // Move cursor to start
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Select first "foo" using Ctrl+D (add cursor at next match)
    // First, select "foo" with Shift+Right 3 times
    for _ in 0..3 {
        harness
            .send_key(KeyCode::Right, KeyModifiers::SHIFT)
            .unwrap();
    }
    harness.render().unwrap();

    // Add cursor at next "foo" match
    harness.editor_mut().add_cursor_at_next_match();
    harness.render().unwrap();

    // Should have 2 cursors
    assert_eq!(
        harness.editor().active_cursors().iter().count(),
        2,
        "Should have 2 cursors"
    );

    // Cut - should remove both "foo"s
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Buffer should now have " bar  baz" (both "foo"s removed)
    let buffer_content = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_content, " bar  baz",
        "Cut should remove both 'foo' instances. Got: {:?}",
        buffer_content
    );
}

/// Test that cut with multiple cursors can be undone in a single undo operation
/// This tests the bug where multiple cursor cut undo was not batched properly
#[test]
fn test_multicursor_cut_undo_batched() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type content with repeated words
    harness
        .type_text("hello world\nhello world\nhello world\n")
        .unwrap();
    harness.render().unwrap();

    // Move to beginning
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Add cursors below (should have 3 cursors, one per line)
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();
    harness.render().unwrap();

    // Verify 3 cursors
    assert_eq!(
        harness.editor().active_cursors().iter().count(),
        3,
        "Should have 3 cursors"
    );

    // Select "hello" on each line with Shift+Right 5 times
    for _ in 0..5 {
        harness
            .send_key(KeyCode::Right, KeyModifiers::SHIFT)
            .unwrap();
    }
    harness.render().unwrap();

    // Perform cut (Ctrl+X)
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Verify cut worked
    let buffer_after_cut = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_after_cut, " world\n world\n world\n",
        "Cut should remove 'hello' from all lines"
    );

    // Undo with a single Ctrl+Z - should restore all "hello"s at once
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Buffer should be restored to original content after single undo
    let buffer_after_undo = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer_after_undo, "hello world\nhello world\nhello world\n",
        "Single undo should restore all 'hello' instances (undo should be batched)"
    );
}

/// Test that pressing Enter with multiple cursors inserts a newline at ALL cursor positions
/// Issue #1140: Enter only adds a newline at the last cursor created
#[test]
fn test_multi_cursor_enter_inserts_newline_at_all_cursors() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type three lines
    harness.type_text("aaa\nbbb\nccc").unwrap();
    harness.assert_buffer_content("aaa\nbbb\nccc");

    // Go to beginning, then right once to be after 'a' on line 1
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();

    // Add a cursor below (Ctrl+Alt+Down) - this places a second cursor on line 2 at same column
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();

    // Press Enter - should insert newline at BOTH cursor positions
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Each cursor was after the first char of its line.
    // After Enter at each cursor, each line should be split after the first character.
    // "aaa" with cursor at 1 -> "a\naa"
    // "bbb" with cursor at 5 (4+1) -> "b\nbb"
    // "ccc" stays unchanged
    harness.assert_buffer_content("a\naa\nb\nbb\nccc");
}

/// Test that pressing Enter with multiple cursors inserts newlines with auto_indent enabled
/// Issue #1140
#[test]
fn test_multi_cursor_enter_with_auto_indent() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut config = fresh::config::Config::default();
    config.editor.auto_indent = true;
    let mut harness = EditorTestHarness::with_config(80, 24, config).unwrap();

    // Type three lines
    harness.type_text("aaa\nbbb\nccc").unwrap();

    // Go to beginning, then right once to be after 'a' on line 1 (position 1)
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();

    // Add a cursor below
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();

    // Press Enter
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness.assert_buffer_content("a\naa\nb\nbb\nccc");

    // Now type a character - it should appear at ALL cursor positions
    harness.type_text("X").unwrap();
    let content_after_type = harness.get_buffer_content().unwrap();
    assert_eq!(
        content_after_type, "a\nXaa\nb\nXbb\nccc",
        "Typing after Enter should insert at ALL cursor positions"
    );

    // Press Enter again
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    let content_after_enter2 = harness.get_buffer_content().unwrap();
    assert_eq!(
        content_after_enter2, "a\nX\naa\nb\nX\nbb\nccc",
        "Second Enter should also insert newline at ALL cursor positions"
    );
}

/// Test that pressing Enter with multiple cursors created via Ctrl+D inserts newlines at all
/// Issue #1140: Enter only adds a newline at the last cursor created
#[test]
fn test_multi_cursor_enter_via_ctrl_d() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    // Type text with repeated word
    harness.type_text("foo bar foo baz").unwrap();
    harness.assert_buffer_content("foo bar foo baz");

    // Go to beginning
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();

    // Ctrl+D to select first "foo"
    harness
        .send_key(KeyCode::Char('d'), KeyModifiers::CONTROL)
        .unwrap();

    // Ctrl+D again to add cursor at second "foo"
    harness
        .send_key(KeyCode::Char('d'), KeyModifiers::CONTROL)
        .unwrap();

    // Press Enter - should replace both selections with newline
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Both "foo"s should be replaced with a newline
    // "foo bar foo baz" -> "\n bar \n baz"
    harness.assert_buffer_content("\n bar \n baz");
}

/// Test that pressing Enter with multiple cursors works correctly when auto_indent is enabled
/// with tree-sitter syntax highlighting active (e.g., editing a .rs file).
/// Issue #1140: Enter only adds a newline to the last cursor created
#[test]
fn test_multi_cursor_enter_with_tree_sitter_auto_indent() {
    use crate::common::fixtures::TestFixture;
    use crate::common::harness::HarnessOptions;
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut config = fresh::config::Config::default();
    config.editor.auto_indent = true;

    let mut harness = EditorTestHarness::create(
        80,
        24,
        HarnessOptions::new()
            .with_config(config)
            .with_full_grammar_registry(),
    )
    .unwrap();

    // Create a .rs file so tree-sitter Rust grammar activates
    let fixture =
        TestFixture::new("test.rs", "let aaa = 1;\nlet bbb = 2;\nlet ccc = 3;\n").unwrap();
    harness.open_file(&fixture.path).unwrap();

    // Verify content loaded
    harness.assert_buffer_content("let aaa = 1;\nlet bbb = 2;\nlet ccc = 3;\n");

    // Go to beginning, then right 4 times to be after "let " on line 1
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    for _ in 0..4 {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
    }

    // Add a cursor below (Ctrl+Alt+Down) - second cursor on line 2 at same column
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();

    // Press Enter - should insert newline at BOTH cursor positions
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    let content = harness.get_buffer_content().unwrap();
    // After Enter at column 4 on both lines:
    // "let aaa = 1;" -> "let \naaa = 1;" (with possible auto-indent)
    // "let bbb = 2;" -> "let \nbbb = 2;" (with possible auto-indent)
    // "let ccc = 3;\n" stays unchanged
    //
    // The key assertion: BOTH lines should be split, not just one
    let line_count = content.lines().count();
    assert!(
        line_count >= 5,
        "After Enter at 2 cursors, should have at least 5 lines (had 4, added 2 newlines), got {}: {:?}",
        line_count,
        content
    );

    // Type a character to confirm both cursors are active via output
    harness.type_text("X").unwrap();
    let content_after_type = harness.get_buffer_content().unwrap();
    let x_count = content_after_type.matches('X').count();
    assert_eq!(
        x_count, 2,
        "Typing after Enter should insert at ALL cursors, found {} X's in: {:?}",
        x_count, content_after_type
    );
}

/// Test that pressing Enter with multiple cursors works correctly in markdown mode.
/// Issue #1140: Enter only adds a newline to the last cursor created - reported in markdown mode.
#[test]
fn test_multi_cursor_enter_in_markdown_mode() {
    use crate::common::fixtures::TestFixture;
    use crate::common::harness::HarnessOptions;
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut config = fresh::config::Config::default();
    config.editor.auto_indent = true;

    let mut harness = EditorTestHarness::create(
        80,
        24,
        HarnessOptions::new()
            .with_config(config)
            .with_full_grammar_registry(),
    )
    .unwrap();

    // Create a .md file so markdown grammar/plugin activates
    let fixture = TestFixture::new("test.md", "aaa\nbbb\nccc\n").unwrap();
    harness.open_file(&fixture.path).unwrap();

    harness.assert_buffer_content("aaa\nbbb\nccc\n");

    // Go to beginning, move right once to be after first char on line 1
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();

    // Add a cursor below (Ctrl+Alt+Down)
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();

    // Press Enter
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    let content = harness.get_buffer_content().unwrap();
    // "aaa" split at pos 1 -> "a\naa"
    // "bbb" split at pos 1 -> "b\nbb"
    // "ccc\n" unchanged
    let line_count = content.lines().count();
    assert!(
        line_count >= 5,
        "After Enter at 2 cursors in markdown mode, should have at least 5 lines, got {}: {:?}",
        line_count,
        content
    );

    // Type a character to confirm both cursors are active via output
    harness.type_text("X").unwrap();
    let content_after = harness.get_buffer_content().unwrap();
    let x_count = content_after.matches('X').count();
    assert_eq!(
        x_count, 2,
        "Typing after Enter in markdown mode should insert at ALL cursors, found {} X's in: {:?}",
        x_count, content_after
    );
}

/// Test multi-cursor Enter in markdown mode with bullet list content.
/// Issue #1140: Markdown plugin may intercept Enter for bullet continuation.
#[test]
fn test_multi_cursor_enter_markdown_bullet_list() {
    use crate::common::fixtures::TestFixture;
    use crate::common::harness::HarnessOptions;
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut config = fresh::config::Config::default();
    config.editor.auto_indent = true;

    let mut harness = EditorTestHarness::create(
        80,
        24,
        HarnessOptions::new()
            .with_config(config)
            .with_full_grammar_registry(),
    )
    .unwrap();

    // Create a markdown file with bullet list items
    let fixture = TestFixture::new("test.md", "- item one\n- item two\n- item three\n").unwrap();
    harness.open_file(&fixture.path).unwrap();

    harness.assert_buffer_content("- item one\n- item two\n- item three\n");

    // Go to end of line 1 ("- item one")
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();

    // Add a cursor on line 2 at end
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();

    // Press Enter - in markdown mode, this may trigger bullet list continuation
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    let content = harness.get_buffer_content().unwrap();
    // Both lines should have been split (with possible bullet continuation)
    let line_count = content.lines().count();
    assert!(
        line_count >= 5,
        "After Enter at 2 cursors in markdown bullet list, should have at least 5 lines, got {}: {:?}",
        line_count,
        content
    );

    // Type to verify both cursors work
    harness.type_text("X").unwrap();
    let content_after = harness.get_buffer_content().unwrap();
    let x_count = content_after.matches('X').count();
    assert_eq!(
        x_count, 2,
        "Typing after Enter in markdown bullet list should insert at ALL cursors, found {} X's in: {:?}",
        x_count, content_after
    );
}

/// Issue #1870: "Add Cursors to Line Ends" (VSCode Shift+Alt+I).
///
/// Selecting across multiple lines and invoking the command should place a
/// cursor at the end of each covered line; typing then appends to every line.
#[test]
fn test_add_cursors_to_line_ends_appends_to_each_line() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    harness.type_text("one").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("two").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("three").unwrap();
    harness.assert_buffer_content("one\ntwo\nthree");

    // Select from the very start of the buffer through to the end ("one\ntwo\nthree").
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::End, KeyModifiers::CONTROL | KeyModifiers::SHIFT)
        .unwrap();

    harness.editor_mut().add_cursors_to_line_ends();
    harness.render().unwrap();

    // Exactly one cursor per line, each collapsed.
    let cursors = harness.editor().active_cursors();
    assert_eq!(
        cursors.iter().count(),
        3,
        "expected 3 cursors (one per line) after add_cursors_to_line_ends"
    );
    for (_id, c) in cursors.iter() {
        assert!(
            c.collapsed(),
            "cursors should be collapsed (no selection) after add_cursors_to_line_ends, got cursor with anchor {:?}",
            c.anchor
        );
    }

    // Typing should append to every line because each cursor sits at end-of-line.
    harness.type_text("!").unwrap();
    harness.render().unwrap();
    harness.assert_buffer_content("one!\ntwo!\nthree!");
}

/// Single-line selection collapses to one cursor at the end of that line.
#[test]
fn test_add_cursors_to_line_ends_single_line() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    harness.type_text("alpha").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("beta").unwrap();
    harness.assert_buffer_content("alpha\nbeta");

    // Position cursor in the middle of "beta" (after 'b').
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();

    harness.editor_mut().add_cursors_to_line_ends();
    harness.render().unwrap();

    let cursors = harness.editor().active_cursors();
    assert_eq!(cursors.iter().count(), 1);
    // Cursor should now be at end of "beta" (position 10: "alpha\nbeta".len()).
    assert_eq!(cursors.primary().position, 10);
    assert!(cursors.primary().collapsed());
}

/// Regression: when the user already has multiple collapsed cursors on
/// different lines, invoking the command must keep every cursor and move each
/// to the end of its own line — not wipe everything down to a single cursor.
///
/// This matches VSCode's "Add Cursor to Line Ends" semantics: every existing
/// cursor contributes, no cursor is silently dropped.
#[test]
fn test_add_cursors_to_line_ends_keeps_existing_multi_cursors() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    harness.type_text("alpha").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("beta").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("gamma").unwrap();
    harness.assert_buffer_content("alpha\nbeta\ngamma");

    // Place the primary cursor at the start of line 1 ("alpha"), then add
    // collapsed cursors on lines 2 and 3 via "add cursor below".
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.editor_mut().add_cursor_below();
    harness.editor_mut().add_cursor_below();

    let before = harness.editor().active_cursors().iter().count();
    assert_eq!(
        before, 3,
        "test setup: expected 3 collapsed cursors before invoking command"
    );

    harness.editor_mut().add_cursors_to_line_ends();
    harness.render().unwrap();

    let cursors = harness.editor().active_cursors();
    assert_eq!(
        cursors.iter().count(),
        3,
        "expected all 3 cursors to survive; pre-fix behaviour collapsed to 1"
    );

    // Every cursor should be collapsed and at end of its respective line:
    // "alpha" ends at 5, "alpha\nbeta" ends at 10, "alpha\nbeta\ngamma" ends at 16.
    let mut positions: Vec<usize> = cursors.iter().map(|(_, c)| c.position).collect();
    positions.sort_unstable();
    assert_eq!(positions, vec![5, 10, 16]);
    for (_id, c) in cursors.iter() {
        assert!(c.collapsed(), "all cursors must be collapsed");
    }

    // Typing appends to every line.
    harness.type_text("!").unwrap();
    harness.render().unwrap();
    harness.assert_buffer_content("alpha!\nbeta!\ngamma!");
}

/// Issue #3125: typing a closing delimiter over an auto-closed one is a
/// *skip-over* — the cursor steps past the `)` that auto-close already put
/// there rather than inserting a second one. That worked with a single cursor
/// but was dropped entirely once a second cursor was live: the keystroke did
/// nothing at all, leaving every cursor inside the parens, so the next
/// character landed there too (`a.open(;)` instead of `a.open();`).
#[test]
fn test_type_over_auto_closed_paren_with_multiple_cursors() {
    use crate::common::harness::HarnessOptions;
    use crossterm::event::{KeyCode, KeyModifiers};
    use fresh::config::Config;

    // The harness disables auto-indent/auto-close unless it is handed a
    // config, and this is a test about what auto-close does.
    let mut config = Config::default();
    config.editor.auto_indent = true;
    config.editor.auto_close = true;
    let mut harness =
        EditorTestHarness::create(100, 24, HarnessOptions::new().with_config(config)).unwrap();
    harness
        .load_buffer_from_text_named("mc.cpp", "a\na\n")
        .unwrap();

    // End of line 1, then a second cursor on line 2 (Ctrl+Alt+Down).
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    // Guard against the test passing vacuously with a single cursor.
    harness.assert_screen_contains("2 cursors");

    // `(` auto-closes at both cursors.
    harness.type_text(".open(").unwrap();
    harness.assert_buffer_content("a.open()\na.open()\n");

    // The `)` is already there, so this must move both cursors past it and
    // leave the text alone — not be ignored.
    harness.type_text(")").unwrap();
    harness.assert_buffer_content("a.open()\na.open()\n");

    // Which is what puts the `;` after the parens rather than inside them.
    harness.type_text(";").unwrap();
    harness.assert_buffer_content("a.open();\na.open();\n");
    harness.assert_screen_contains("a.open();");
}

/// A cursor stepping over an auto-closed `)` must land past it even when
/// another cursor, on an earlier line, has no `)` to step over and inserts
/// one instead (#3166).
///
/// The skip-over's `MoveCursor` was emitted in pre-edit coordinates while
/// the bulk applier took it as post-edit (the cursor owns no `Insert`), so
/// the earlier cursor's inserted byte left the skipping cursor one short:
/// `a(;)`. The reverse ordering — the skipping cursor on the earlier line —
/// already worked and must keep working.
#[test]
fn test_type_over_auto_closed_paren_when_earlier_cursor_inserts() {
    use crate::common::harness::HarnessOptions;
    use crossterm::event::{KeyCode, KeyModifiers};
    use fresh::config::Config;

    // `a()` first: `End` lands after the `)`, so one `Left` puts the cursor
    // between the parens before the second cursor is added below it.
    for (fixture, a_first, expected) in [
        ("xx\na()\n", false, "xx);\na();\n"),
        ("a()\nxx\n", true, "a();\nxx);\n"),
    ] {
        let mut config = Config::default();
        config.editor.auto_indent = true;
        config.editor.auto_close = true;
        let mut harness =
            EditorTestHarness::create(100, 24, HarnessOptions::new().with_config(config)).unwrap();
        harness
            .load_buffer_from_text_named("mix.cpp", fixture)
            .unwrap();

        // Column 3 of line 1 — the end of `xx`, or between `(` and `)` of
        // `a()` — then a second cursor on line 2 at the same column, which
        // is the other of the two.
        harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        if a_first {
            harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
        }
        harness.assert_screen_contains("Ln 1, Col 3");
        harness
            .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
            .unwrap();
        harness.assert_screen_contains("2 cursors");

        // One cursor inserts the `)`, the other steps over its own. The
        // buffer looks the same on master (only the stepping cursor's
        // position differs), so this is a guard on the setup, not the
        // evidence: that is the `;` below.
        harness.type_text(")").unwrap();
        let after_paren = fixture.replacen("xx", "xx)", 1);
        harness.assert_buffer_content(&after_paren);

        // Which only shows once the next character lands: after the parens
        // on both lines, not inside them on one.
        harness.type_text(";").unwrap();
        harness.assert_buffer_content(expected);
        harness.assert_screen_contains("a();");
        harness.assert_screen_contains("xx);");
    }
}

/// A plain click ends multi-cursor editing; a Shift-click, which extends
/// the selection, does not (#3125).
///
/// Before, a click moved only the primary cursor and kept the others —
/// possibly off-screen — so the next keystroke still edited every one of
/// them.
#[test]
fn test_plain_click_collapses_multiple_cursors() {
    use crossterm::event::{KeyCode, KeyModifiers};

    // ≥100 columns so the status bar has room for "N cursors".
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness
        .load_buffer_from_text("foo bar\nfoo baz\nfoo qux\n")
        .unwrap();

    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    harness.assert_screen_contains("2 cursors");

    // Shift-click extends the primary's selection and keeps both cursors.
    let (col, row) = harness.find_text_on_screen("foo baz").unwrap();
    harness.mouse_shift_click(col + 3, row).unwrap();
    harness.assert_screen_contains("2 cursors");
    harness.assert_screen_contains("Ln 2, Col 4");

    // A plain click elsewhere collapses to one cursor, at the click.
    let (col, row) = harness.find_text_on_screen("foo qux").unwrap();
    harness.mouse_click(col + 3, row).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "expected a single cursor after a plain click, got:\n{screen}"
    );
    harness.assert_screen_contains("Ln 3, Col 4");

    // Which is what makes the next keystroke land in exactly one place.
    harness.type_text("Z").unwrap();
    harness.assert_buffer_content("foo bar\nfoo baz\nfooZ qux\n");
    harness.assert_screen_contains("fooZ qux");

    // The survivor is a normal cursor: adding below it works. (It is the
    // lowest id, as after Esc; a kept higher id would be overwritten by
    // the next add, whose id is allocated from the cursor count.)
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    harness.assert_screen_contains("2 cursors");
}

/// Alt-click adds a cursor at the click and keeps the ones already there;
/// Alt-clicking a cursor removes it (discussion #3923).
#[test]
fn test_alt_click_adds_and_removes_cursors() {
    use crossterm::event::{KeyCode, KeyModifiers};

    // ≥100 columns so the status bar has room for "N cursors".
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness
        .load_buffer_from_text("foo bar\nfoo baz\nfoo qux\n")
        .unwrap();

    // Two Alt-clicks at arbitrary places: three cursors in all.
    let (col, row) = harness.find_text_on_screen("foo baz").unwrap();
    harness.mouse_alt_click(col + 4, row).unwrap();
    harness.assert_screen_contains("2 cursors");
    // The added cursor is the primary.
    harness.assert_screen_contains("Ln 2, Col 5");

    let (col, row) = harness.find_text_on_screen("foo qux").unwrap();
    harness.mouse_alt_click(col + 1, row).unwrap();
    harness.assert_screen_contains("3 cursors");
    harness.assert_screen_contains("Ln 3, Col 2");

    harness.type_text("|").unwrap();
    harness.assert_buffer_content("|foo bar\nfoo |baz\nf|oo qux\n");

    // Alt-clicking an existing cursor (now just past the `|` on line 2)
    // removes it and leaves the others.
    let (col, row) = harness.find_text_on_screen("foo |baz").unwrap();
    harness.mouse_alt_click(col + 5, row).unwrap();
    harness.assert_screen_contains("2 cursors");

    harness.type_text("!").unwrap();
    harness.assert_buffer_content("|!foo bar\nfoo |baz\nf|!oo qux\n");

    // Undo takes back the edit, then one Alt-click at a time.
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.assert_buffer_content("|foo bar\nfoo |baz\nf|oo qux\n");
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.assert_screen_contains("3 cursors");
}

/// Alt-clicking the only cursor does nothing: there is always one cursor.
/// And a cursor added after one was removed by Alt-click does not take the
/// id of a cursor still in use (which would silently drop it).
#[test]
fn test_alt_click_last_cursor_and_id_reuse() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness
        .load_buffer_from_text("aaaa\nbbbb\ncccc\ndddd\n")
        .unwrap();

    let (col, row) = harness.find_text_on_screen("aaaa").unwrap();
    // The lone cursor is at the start of the buffer: Alt-clicking it keeps it.
    harness.mouse_alt_click(col, row).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "expected a single cursor, got:\n{screen}"
    );

    // Cursors at b, c, d (ids 1, 2, 3); remove the one at b (id 1).
    let (bc, br) = harness.find_text_on_screen("bbbb").unwrap();
    let (cc, cr) = harness.find_text_on_screen("cccc").unwrap();
    let (dc, dr) = harness.find_text_on_screen("dddd").unwrap();
    harness.mouse_alt_click(bc + 1, br).unwrap();
    harness.mouse_alt_click(cc + 1, cr).unwrap();
    harness.mouse_alt_click(dc + 1, dr).unwrap();
    harness.assert_screen_contains("4 cursors");
    harness.mouse_alt_click(bc + 1, br).unwrap();
    harness.assert_screen_contains("3 cursors");

    // Adding by keyboard now must not overwrite a live cursor. (It used to
    // take its id from the cursor count, 3 — the cursor at d's.)
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    harness.assert_screen_contains("4 cursors");
}

/// Alt-clicking inside a cursor's selection hits that cursor: it does not
/// add a second, overlapping cursor that would double every keystroke.
#[test]
fn test_alt_click_inside_selection_hits_that_cursor() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness
        .load_buffer_from_text("hello world\nsecond\n")
        .unwrap();
    harness.send_key(KeyCode::End, KeyModifiers::SHIFT).unwrap();

    // The only cursor: clicking inside its selection leaves it alone.
    let (col, row) = harness.find_text_on_screen("hello world").unwrap();
    harness.mouse_alt_click(col + 3, row).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "expected a single cursor, got:\n{screen}"
    );

    // With a second cursor, clicking inside the selection removes the
    // selecting cursor.
    let (col2, row2) = harness.find_text_on_screen("second").unwrap();
    harness.mouse_alt_click(col2, row2).unwrap();
    harness.assert_screen_contains("2 cursors");
    harness.mouse_alt_click(col + 3, row).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "expected a single cursor, got:\n{screen}"
    );

    harness.type_text("X").unwrap();
    harness.assert_buffer_content("hello world\nXsecond\n");
}

/// A quick second Alt-click on the same cell toggles the cursor off again
/// rather than counting as a double-click; a plain click right after an
/// Alt-click is a fresh click, not a double-click that selects words.
#[test]
fn test_alt_click_runs_and_following_plain_click() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.load_buffer_from_text("foo bar\nfoo baz\n").unwrap();
    let (col, row) = harness.find_text_on_screen("foo baz").unwrap();

    harness.mouse_alt_click(col + 1, row).unwrap();
    harness.assert_screen_contains("2 cursors");
    harness.mouse_alt_click(col + 1, row).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "a second Alt-click on the cell should remove the cursor:\n{screen}"
    );

    harness.mouse_alt_click(col + 1, row).unwrap();
    harness.assert_screen_contains("2 cursors");
    harness.mouse_click(col + 1, row).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "a plain click should collapse to one cursor:\n{screen}"
    );
    // No word was selected: typing inserts rather than replacing `foo`.
    harness.type_text("X").unwrap();
    harness.assert_buffer_content("foo bar\nfXoo baz\n");
}

/// Undoing an Alt-click removal brings the cursor back without making it
/// the primary — unless it was the primary when removed.
#[test]
fn test_undo_alt_click_removal_keeps_primary() {
    use crossterm::event::{KeyCode, KeyModifiers};

    // ≥100 columns so the status bar has room for "N cursors".
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness
        .load_buffer_from_text("one\ntwo\nthree\nfour\n")
        .unwrap();
    let (c2, r2) = harness.find_text_on_screen("two").unwrap();
    let (c4, r4) = harness.find_text_on_screen("four").unwrap();
    harness.mouse_alt_click(c2, r2).unwrap();
    harness.mouse_alt_click(c4, r4).unwrap();
    harness.assert_screen_contains("3 cursors");
    harness.assert_screen_contains("Ln 4, Col 1");

    // Remove a secondary cursor and undo: the primary stays on line 4.
    harness.mouse_alt_click(c2, r2).unwrap();
    harness.assert_screen_contains("2 cursors");
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.assert_screen_contains("3 cursors");
    harness.assert_screen_contains("Ln 4, Col 1");

    // Remove the primary and undo: it is the primary again.
    harness.mouse_alt_click(c4, r4).unwrap();
    harness.assert_screen_contains("2 cursors");
    harness.assert_screen_contains("Ln 2, Col 1");
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.assert_screen_contains("3 cursors");
    harness.assert_screen_contains("Ln 4, Col 1");
}

/// A block motion with several cursors gives each its own block, and typing
/// edits every line of every block — it used to convert only one block and
/// leave the other cursors selecting across line breaks, so the keystroke
/// replaced whole lines.
#[test]
fn test_block_selection_with_several_cursors() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.load_buffer_from_text("aaaa\nbbbb\ncccc\n").unwrap();
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::Down, KeyModifiers::ALT | KeyModifiers::SHIFT)
        .unwrap();
    harness.type_text("X").unwrap();
    harness.assert_buffer_content("Xaaaa\nXbbbb\nXcccc\n");
}

/// The status bar's line number must follow the primary cursor when cursors
/// are added or removed, not only when one is moved (#3167).
///
/// `primary_cursor_line_number` was a cache that `MoveCursor` refreshed but
/// `AddCursor` / `RemoveCursor` and the multi-cursor bulk-edit path did not,
/// so after `Ctrl+Alt+Down` the bar kept the old cursor's line next to the
/// new cursor's column, and the first arrow key appeared to jump two lines.
#[test]
fn test_status_bar_line_follows_added_and_removed_cursors() {
    use crossterm::event::{KeyCode, KeyModifiers};

    // ≥100 columns so the status bar has room for "N cursors".
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.load_buffer_from_text("abcd\nabcd\nabcd\n").unwrap();
    harness.assert_screen_contains("Ln 1, Col 1");

    // Each added cursor becomes the primary: the bar must report its line
    // before any real cursor movement.
    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    harness.assert_screen_contains("2 cursors");
    harness.assert_screen_contains("Ln 2, Col 1");

    harness
        .send_key(KeyCode::Down, KeyModifiers::CONTROL | KeyModifiers::ALT)
        .unwrap();
    harness.assert_screen_contains("3 cursors");
    harness.assert_screen_contains("Ln 3, Col 1");

    // A real move still tracks.
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness.assert_screen_contains("Ln 3, Col 2");

    // A multi-cursor edit goes through the bulk path, which writes cursor
    // positions directly: Enter at all three cursors puts the primary (the
    // one that was on line 3) on line 6.
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.assert_buffer_content("abcd\n\nabcd\n\nabcd\n\n");
    harness.assert_screen_contains("3 cursors");
    harness.assert_screen_contains("Ln 6, Col 1");

    // Collapsing back to one cursor hands the primary role to the original
    // cursor, which is on line 2 now.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("cursors"),
        "expected a single cursor after Esc, got:\n{screen}"
    );
    harness.assert_screen_contains("Ln 2, Col 1");
}

/// Ctrl+D with nothing selected selects the word under the caret, so the
/// next press goes looking for that whole word. Asking whether the caret
/// is on a word character used to read a single byte out of the buffer: in
/// the middle of a multi-byte word that byte is a UTF-8 lead byte and not a
/// word byte, so the word was ended at the caret and Ctrl+D selected only
/// the letters before it -- the search then matched a fragment.
///
/// Puts the caret inside the first `αβγ` and types over both matches. With
/// the whole word selected the line reads `X x X`; with one letter selected
/// it reads `Xβγ x Xβγ`, which is what this used to render.
#[test]
fn test_ctrl_d_selects_whole_non_ascii_word_under_caret() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    // Keep this test off the host clipboard (CONTRIBUTING: test isolation).
    harness.editor_mut().set_clipboard_for_test(String::new());

    harness.type_text("αβγ x αβγ").unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("αβγ x αβγ");

    // Caret between `α` and `β`: inside the first word, on a character
    // whose leading byte is not a word byte.
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();

    // The first Ctrl+D selects the word under the caret; the second adds a
    // cursor on the next occurrence of whatever that selection holds.
    harness
        .send_key(KeyCode::Char('d'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('d'), KeyModifiers::CONTROL)
        .unwrap();

    // Typing replaces both selections. Both are whole words, so both words go.
    harness.type_text("X").unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("X x X");
    harness.assert_screen_not_contains("βγ");
}
