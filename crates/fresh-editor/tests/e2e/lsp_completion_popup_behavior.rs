//! E2E tests for LSP completion popup behavior issues.
//!
//! These tests reproduce issues where the completion popup incorrectly handles
//! various key inputs: swallowing arrow keys, treating non-word characters as
//! type-to-filter, consuming Ctrl+key combos, etc.
//!
//! These issues have been fixed.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::model::event::{
    Event, PopupContentData, PopupData, PopupKindHint, PopupListItemData, PopupPositionData,
};

/// Helper: set up an editor with a completion popup showing three "calculate_*" items.
/// The buffer will contain the given `prefix` text, and the popup will be configured
/// with the matching LSP completion items for type-to-filter support.
fn setup_completion_popup(prefix: &str) -> anyhow::Result<EditorTestHarness> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type the initial prefix
    harness.type_text(prefix)?;
    harness.render()?;

    // Set up LSP completion items for re-filtering
    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "calculate_difference".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn calculate_difference(a: i32, b: i32) -> i32".to_string()),
            insert_text: Some("calculate_difference".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "calculate_product".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn calculate_product(a: i32, b: i32) -> i32".to_string()),
            insert_text: Some("calculate_product".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "calculate_sum".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn calculate_sum(a: i32, b: i32) -> i32".to_string()),
            insert_text: Some("calculate_sum".to_string()),
            ..Default::default()
        },
    ];
    harness.editor_mut().set_completion_items(completion_items);

    // Show completion popup
    harness
        .apply_event(Event::ShowPopup {
            popup: PopupData {
                kind: PopupKindHint::Completion,
                title: Some("Completion".to_string()),
                description: None,
                transient: false,
                content: PopupContentData::List {
                    items: vec![
                        PopupListItemData {
                            id: "t61_25".into(),
                            text: "calculate_difference".to_string(),
                            detail: Some(
                                "fn calculate_difference(a: i32, b: i32) -> i32".to_string(),
                            ),
                            icon: Some("λ".to_string()),
                            data: Some("calculate_difference".to_string()),
                        },
                        PopupListItemData {
                            id: "t69_25".into(),
                            text: "calculate_product".to_string(),
                            detail: Some("fn calculate_product(a: i32, b: i32) -> i32".to_string()),
                            icon: Some("λ".to_string()),
                            data: Some("calculate_product".to_string()),
                        },
                        PopupListItemData {
                            id: "t75_25".into(),
                            text: "calculate_sum".to_string(),
                            detail: Some("fn calculate_sum(a: i32, b: i32) -> i32".to_string()),
                            icon: Some("λ".to_string()),
                            data: Some("calculate_sum".to_string()),
                        },
                    ],
                    selected: 0,
                },
                position: PopupPositionData::BelowCursor,
                width: 50,
                max_height: 15,
                bordered: true,
            },
        })
        .unwrap();

    harness.render()?;

    // Verify popup is visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Completion popup should be visible after setup"
    );

    Ok(harness)
}

/// textEdit supplies both replacement text and a range, including punctuation
/// and a suffix after the cursor. Typing/backspace must keep that range valid.
#[test]
fn test_completion_accepts_text_edit_range() -> anyhow::Result<()> {
    use lsp_types::{
        CompletionItem, CompletionTextEdit, InsertReplaceEdit, Position, Range, TextEdit,
    };

    for insert_replace in [false, true] {
        let input = "use @calXYZ!";
        let mut h = setup_completion_popup(input)?;
        h.editor_mut().handle_popup_cancel();
        for _ in 0..4 {
            h.send_key(KeyCode::Left, KeyModifiers::NONE)?;
        }
        let range = Range::new(Position::new(0, 4), Position::new(0, 11));
        let edit = if insert_replace {
            CompletionTextEdit::InsertAndReplace(InsertReplaceEdit {
                new_text: "result".into(),
                insert: Range::new(range.start, Position::new(0, 8)),
                replace: range,
            })
        } else {
            CompletionTextEdit::Edit(TextEdit::new(range, "result".into()))
        };
        h.editor_mut().set_completion_items(vec![CompletionItem {
            label: "@calculate".into(),
            insert_text: Some("wrong".into()),
            text_edit: Some(edit),
            ..Default::default()
        }]);
        // Directly invoke the popup handlers to rebuild its actual filtered
        // rows and candidate mapping from these cached server results.
        h.editor_mut().handle_popup_type_char('c');
        h.editor_mut().handle_popup_backspace();
        h.render()?;
        h.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
        assert_eq!(h.get_buffer_content().unwrap(), "use result!");
        assert_eq!(
            h.editor().active_cursors().primary().position,
            "use result".len()
        );
        h.send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)?;
        assert_eq!(h.get_buffer_content().unwrap(), input);
    }
    Ok(())
}

#[test]
fn test_completion_text_edit_snippet_and_plain_text() -> anyhow::Result<()> {
    use lsp_types::{
        CompletionItem, CompletionTextEdit, InsertTextFormat, Position, Range, TextEdit,
    };

    for (text, format, expected, cursor) in [
        ("$1", InsertTextFormat::PLAIN_TEXT, "$1", 2),
        ("call($0)", InsertTextFormat::SNIPPET, "call()", 5),
    ] {
        let mut h = setup_completion_popup("calc")?;
        h.editor_mut().set_completion_items(vec![CompletionItem {
            label: "calculate".into(),
            insert_text_format: Some(format),
            text_edit: Some(CompletionTextEdit::Edit(TextEdit::new(
                Range::new(Position::new(0, 0), Position::new(0, 4)),
                text.into(),
            ))),
            ..Default::default()
        }]);
        h.send_key(KeyCode::Char('u'), KeyModifiers::NONE)?;
        h.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
        assert_eq!(h.get_buffer_content().unwrap(), expected);
        assert_eq!(h.editor().active_cursors().primary().position, cursor);
    }
    Ok(())
}

/// Cache one `textEdit` completion item in the `cal` / `calculate` shape the
/// tests here use, and rebuild the popup's rows — and with them the
/// row -> candidate mapping the accept path reads back.
///
/// `set_completion_items` only stores what the server sent; the rows and the
/// mapping are rebuilt by the popup's own typing handlers, so the item is put
/// through one keystroke and one Backspace. `u` is the next letter of
/// `calculate`, so the item still matches in between, and the round trip
/// leaves the buffer, every cursor and the cached range where they were: both
/// ends of a range that sits before the typed character are left alone, and
/// one that reaches past it is widened and narrowed back.
fn cache_calculate_text_edit(h: &mut EditorTestHarness, range: lsp_types::Range) {
    h.editor_mut()
        .set_completion_items(vec![lsp_types::CompletionItem {
            label: "calculate".into(),
            text_edit: Some(lsp_types::CompletionTextEdit::Edit(
                lsp_types::TextEdit::new(range, "calculate".into()),
            )),
            ..Default::default()
        }]);
    h.editor_mut().handle_popup_type_char('u');
    h.editor_mut().handle_popup_backspace();
}

/// A keystroke that lands between a completion request going out and its
/// response coming back leaves the server's `textEdit` range ending behind the
/// cursor. Accepting must still insert — falling back to the word prefix at
/// the cursor — instead of dismissing the popup and inserting nothing.
#[test]
fn test_completion_accepts_item_with_stale_text_edit_range() -> anyhow::Result<()> {
    use lsp_types::{Position, Range};

    let mut h = setup_completion_popup("cal")?;

    // The keystroke the server never saw: the request went out with the
    // cursor after `cal`, and `c` was typed before the answer arrived.
    h.send_key(KeyCode::Char('c'), KeyModifiers::NONE)?;
    assert_eq!(h.get_buffer_content().unwrap(), "calc");

    // The response, computed against `cal`: its range stops at character 3,
    // one byte behind the cursor, which now sits after `calc`.
    cache_calculate_text_edit(&mut h, Range::new(Position::new(0, 0), Position::new(0, 3)));
    h.render()?;

    h.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    assert_eq!(h.get_buffer_content().unwrap(), "calculate");
    assert_eq!(
        h.editor().active_cursors().primary().position,
        "calculate".len()
    );
    Ok(())
}

/// A cursor the server's range cannot be translated to must not cancel the
/// completion at the other cursors. Here the primary sits mid-buffer and a
/// second cursor sits at the end of the file, where a range that extends past
/// the cursor runs off the end of the buffer. Both cursors still receive the
/// completion, each replacing what it can (#1901, accept path).
#[test]
fn test_completion_accepts_at_every_cursor_when_range_runs_past_buffer_end() -> anyhow::Result<()> {
    use fresh::model::event::CursorId;
    use lsp_types::{Position, Range};

    let mut h = EditorTestHarness::new(80, 24)?;
    h.type_text("calXYZ\ncal")?;
    // The cursor that typed stays at the end of the file; the added one
    // becomes the primary, after `cal` on the first line.
    h.apply_event(Event::AddCursor {
        sticky_column: None,
        cursor_id: CursorId(1),
        position: 3,
        anchor: None,
    })?;
    assert_eq!(
        h.editor().active_cursors().iter().count(),
        2,
        "test precondition: two cursors set up"
    );
    assert_eq!(
        h.editor().active_cursors().primary().position,
        3,
        "test precondition: the added cursor is the primary one"
    );

    // Replace semantics: the range covers `calXYZ`, three bytes past the
    // primary cursor — and three bytes past the end of the buffer at the
    // cursor on the last line.
    cache_calculate_text_edit(&mut h, Range::new(Position::new(0, 0), Position::new(0, 6)));
    h.render()?;

    h.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    assert_eq!(h.get_buffer_content().unwrap(), "calculate\ncalculate");
    Ok(())
}

/// The same abort reached the other way: the translated range lands inside a
/// multi-byte character at the secondary cursor, which happens as soon as the
/// cursors' surroundings differ in byte width.
#[test]
fn test_completion_accepts_at_every_cursor_when_range_splits_a_codepoint() -> anyhow::Result<()> {
    use fresh::model::event::CursorId;
    use lsp_types::{Position, Range};

    let mut h = EditorTestHarness::new(80, 24)?;
    h.type_text("calz\ncal\u{e9}")?;
    // Put the typing cursor between `cal` and the two-byte `\u{e9}`, so the one
    // byte the range reaches past the primary cursor lands mid-codepoint here.
    h.send_key(KeyCode::Left, KeyModifiers::NONE)?;
    h.apply_event(Event::AddCursor {
        sticky_column: None,
        cursor_id: CursorId(1),
        position: 3,
        anchor: None,
    })?;
    assert_eq!(
        h.editor().active_cursors().iter().count(),
        2,
        "test precondition: two cursors set up"
    );
    assert_eq!(
        h.editor().active_cursors().primary().position,
        3,
        "test precondition: the added cursor is the primary one"
    );

    // The range covers `calz`: one byte past the primary cursor.
    cache_calculate_text_edit(&mut h, Range::new(Position::new(0, 0), Position::new(0, 4)));
    h.render()?;

    h.send_key(KeyCode::Tab, KeyModifiers::NONE)?;
    assert_eq!(
        h.get_buffer_content().unwrap(),
        "calculate\ncalculate\u{e9}"
    );
    Ok(())
}

// ============================================================================
// Issue 1: Left/Right arrow keys are swallowed
// ============================================================================

/// Left arrow should close the completion popup and move the cursor left.
/// Currently the key is silently consumed (swallowed).
#[test]
fn test_completion_left_arrow_closes_popup() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    let buffer_before = harness.get_buffer_content().unwrap();
    assert_eq!(buffer_before, "calc");

    // Press Left arrow
    harness.send_key(KeyCode::Left, KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Left arrow should close the completion popup"
    );

    // Buffer should be unchanged
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calc", "Left arrow should not modify the buffer");

    Ok(())
}

/// Right arrow should close the completion popup and move the cursor right.
/// Currently the key is silently consumed (swallowed).
#[test]
fn test_completion_right_arrow_closes_popup() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press Right arrow
    harness.send_key(KeyCode::Right, KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Right arrow should close the completion popup"
    );

    // Buffer should be unchanged
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calc", "Right arrow should not modify the buffer");

    Ok(())
}

// ============================================================================
// Issue 2: Space is treated as type-to-filter instead of closing the popup
// ============================================================================

/// Space should close the completion popup and insert a space character.
/// Currently space is treated as a type-to-filter character, keeping the popup
/// open and resetting the filter prefix.
#[test]
fn test_completion_space_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press Space
    harness.send_key(KeyCode::Char(' '), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Space should close the completion popup"
    );

    // Space should be inserted into the buffer
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "calc ",
        "Space should be inserted after the typed prefix"
    );

    Ok(())
}

// ============================================================================
// Issue 3: Non-word characters treated as type-to-filter
// ============================================================================

/// Semicolon should close the completion popup and insert ';'.
/// Currently it's treated as a type-to-filter character.
#[test]
fn test_completion_semicolon_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press semicolon
    harness.send_key(KeyCode::Char(';'), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Semicolon should close the completion popup"
    );

    // Semicolon should be inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "calc;",
        "Semicolon should be inserted into the buffer"
    );

    Ok(())
}

/// Open parenthesis should close the completion popup and insert '('.
/// Currently it's treated as a type-to-filter character.
/// Note: Ideally '(' should accept the completion and insert '(' (commit character behavior),
/// but at minimum it should not leave the popup open with a corrupted filter state.
#[test]
fn test_completion_open_paren_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press open paren
    harness.send_key(KeyCode::Char('('), KeyModifiers::SHIFT)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Open parenthesis should close the completion popup"
    );

    // The character should be inserted into the buffer
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains('('),
        "Open parenthesis should be inserted into the buffer, got: {buffer}"
    );

    Ok(())
}

/// Equals sign should close the completion popup and insert '='.
/// Currently it's treated as a type-to-filter character.
#[test]
fn test_completion_equals_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press equals
    harness.send_key(KeyCode::Char('='), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Equals sign should close the completion popup"
    );

    // The character should be inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calc=", "Equals should be inserted into the buffer");

    Ok(())
}

/// Close brace should close the completion popup and insert '}'.
/// Currently it's treated as a type-to-filter character.
#[test]
fn test_completion_close_brace_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press close brace
    harness.send_key(KeyCode::Char('}'), KeyModifiers::SHIFT)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Close brace should close the completion popup"
    );

    // The character should be inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains('}'),
        "Close brace should be inserted into the buffer, got: {buffer}"
    );

    Ok(())
}

/// Comma should close the completion popup and insert ','.
/// Currently it's treated as a type-to-filter character.
#[test]
fn test_completion_comma_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press comma
    harness.send_key(KeyCode::Char(','), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Comma should close the completion popup"
    );

    // The character should be inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calc,", "Comma should be inserted into the buffer");

    Ok(())
}

/// Plus sign should close the completion popup and insert '+'.
/// Currently it's treated as a type-to-filter character.
#[test]
fn test_completion_plus_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press plus (requires Shift on most keyboards)
    harness.send_key(KeyCode::Char('+'), KeyModifiers::SHIFT)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Plus sign should close the completion popup"
    );

    // The character should be inserted
    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains('+'),
        "Plus sign should be inserted into the buffer, got: {buffer}"
    );

    Ok(())
}

/// Close parenthesis should close the completion popup and insert ')'.
#[test]
fn test_completion_close_paren_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press close paren
    harness.send_key(KeyCode::Char(')'), KeyModifiers::SHIFT)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Close parenthesis should close the completion popup"
    );

    let buffer = harness.get_buffer_content().unwrap();
    assert!(
        buffer.contains(')'),
        "Close parenthesis should be inserted into the buffer, got: {buffer}"
    );

    Ok(())
}

/// Dot/period should close the completion popup and insert '.'.
#[test]
fn test_completion_dot_closes_popup_and_inserts() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press dot
    harness.send_key(KeyCode::Char('.'), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed (or re-triggered for member access, but not
    // kept open with the old items and a corrupted filter state)
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Dot should close the completion popup (may re-trigger a new one later)"
    );

    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calc.", "Dot should be inserted into the buffer");

    Ok(())
}

// ============================================================================
// Issue 4: Ctrl+key combinations are swallowed
// ============================================================================

/// Ctrl+P (command palette) should close the popup and open the command palette.
/// Currently the key is silently consumed.
#[test]
fn test_completion_ctrl_p_closes_popup() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press Ctrl+P (command palette)
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Ctrl+P should close the completion popup"
    );

    // Buffer should not be modified
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "calc",
        "Ctrl+P should not modify the buffer content"
    );

    Ok(())
}

/// Ctrl+S (save) should close the popup and save the file.
/// Currently the key is silently consumed.
#[test]
fn test_completion_ctrl_s_closes_popup() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press Ctrl+S
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Ctrl+S should close the completion popup"
    );

    // Buffer should not be modified
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "calc",
        "Ctrl+S should not modify the buffer content"
    );

    Ok(())
}

/// Ctrl+F (find) should close the popup and open the search.
/// Currently the key is silently consumed.
#[test]
fn test_completion_ctrl_f_closes_popup() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press Ctrl+F
    harness.send_key(KeyCode::Char('f'), KeyModifiers::CONTROL)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Ctrl+F should close the completion popup"
    );

    // Buffer should not be modified
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(
        buffer, "calc",
        "Ctrl+F should not modify the buffer content"
    );

    Ok(())
}

// ============================================================================
// Issue 5: Delete key is swallowed
// ============================================================================

/// Delete key should close the completion popup.
/// Currently the key is silently consumed.
#[test]
fn test_completion_delete_key_closes_popup() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Press Delete
    harness.send_key(KeyCode::Delete, KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should be closed
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Delete key should close the completion popup"
    );

    Ok(())
}

// ============================================================================
// Issue 6: Shift+Tab is swallowed
// ============================================================================

/// Shift+Tab should not be silently consumed. It should either navigate to the
/// previous item or close the popup.
/// Currently the key is silently consumed (no effect).
#[test]
fn test_completion_shift_tab_not_swallowed() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Move to second item first
    harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    harness.render()?;

    // Press Shift+Tab
    harness.send_key(KeyCode::Tab, KeyModifiers::SHIFT)?;
    harness.render()?;

    // The key should have some effect - either the popup closes or the
    // selection moves. It should NOT be silently consumed.
    // At minimum, the popup should close:
    assert!(
        !harness.editor().active_state().popups.is_visible(),
        "Shift+Tab should not be silently consumed - popup should close"
    );

    Ok(())
}

// ============================================================================
// Verify that word characters still correctly type-to-filter
// (regression guards - these should continue to work)
// ============================================================================

/// Word characters (letters, digits, underscore) should continue to work as
/// type-to-filter while the popup is open.
#[test]
fn test_completion_word_chars_still_filter() -> anyhow::Result<()> {
    let mut harness = setup_completion_popup("calc")?;

    // Type 'u' to filter to "calcu*" items
    harness.send_key(KeyCode::Char('u'), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should still be visible (items match "calcu")
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should remain visible when word chars match completions"
    );

    // Buffer should have the typed char
    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calcu", "Character should be inserted into buffer");

    // The screen should still show matching completions
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("calculate_difference"),
        "Matching completions should still be visible"
    );

    Ok(())
}

/// Underscore should be treated as a word character for type-to-filter.
#[test]
fn test_completion_underscore_filters() -> anyhow::Result<()> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type "calculate" as prefix
    harness.type_text("calculate")?;
    harness.render()?;

    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "calculate_sum".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("calculate_sum".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "calculated".to_string(),
            kind: Some(lsp_types::CompletionItemKind::VARIABLE),
            insert_text: Some("calculated".to_string()),
            ..Default::default()
        },
    ];
    harness.editor_mut().set_completion_items(completion_items);

    harness
        .apply_event(Event::ShowPopup {
            popup: PopupData {
                kind: PopupKindHint::Completion,
                title: Some("Completion".to_string()),
                description: None,
                transient: false,
                content: PopupContentData::List {
                    items: vec![
                        PopupListItemData {
                            id: "t593_25".into(),
                            text: "calculate_sum".to_string(),
                            detail: None,
                            icon: None,
                            data: Some("calculate_sum".to_string()),
                        },
                        PopupListItemData {
                            id: "t599_25".into(),
                            text: "calculated".to_string(),
                            detail: None,
                            icon: None,
                            data: Some("calculated".to_string()),
                        },
                    ],
                    selected: 0,
                },
                position: PopupPositionData::BelowCursor,
                width: 50,
                max_height: 15,
                bordered: true,
            },
        })
        .unwrap();
    harness.render()?;

    // Type underscore - should filter to only "calculate_sum"
    harness.send_key(KeyCode::Char('_'), KeyModifiers::SHIFT)?;
    harness.render()?;

    // Popup should still be visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Underscore should act as type-to-filter (word character)"
    );

    let buffer = harness.get_buffer_content().unwrap();
    assert_eq!(buffer, "calculate_");

    // Only calculate_sum should remain (calculated doesn't match "calculate_")
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("calculate_sum"),
        "calculate_sum should still be visible"
    );
    assert!(
        !screen.contains("calculated"),
        "calculated should be filtered out (doesn't start with 'calculate_')"
    );

    Ok(())
}

// ============================================================================
// Completion popup alignment and formatting consistency
// ============================================================================

/// Helper: set up an editor with a completion popup matching `build_completion_popup()` format.
fn setup_frameless_completion_popup(prefix: &str) -> anyhow::Result<EditorTestHarness> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    harness.type_text(prefix)?;
    harness.render()?;

    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "calculate_difference".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn(a: i32, b: i32) -> i32".to_string()),
            insert_text: Some("calculate_difference".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "calculate_product".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn(a: i32, b: i32) -> i32".to_string()),
            insert_text: Some("calculate_product".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "calculate_sum".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            detail: Some("fn(a: i32, b: i32) -> i32".to_string()),
            insert_text: Some("calculate_sum".to_string()),
            ..Default::default()
        },
    ];
    harness.editor_mut().set_completion_items(completion_items);

    // Show popup matching build_completion_popup() format
    harness
        .apply_event(Event::ShowPopup {
            popup: PopupData {
                kind: PopupKindHint::Completion,
                title: None,
                description: None,
                transient: false,
                content: PopupContentData::List {
                    items: vec![
                        PopupListItemData {
                            id: "t690_25".into(),
                            text: "calculate_difference".to_string(),
                            detail: Some("fn(a: i32, b: i32) -> i32".to_string()),
                            icon: Some("λ".to_string()),
                            data: Some("calculate_difference".to_string()),
                        },
                        PopupListItemData {
                            id: "t696_25".into(),
                            text: "calculate_product".to_string(),
                            detail: Some("fn(a: i32, b: i32) -> i32".to_string()),
                            icon: Some("λ".to_string()),
                            data: Some("calculate_product".to_string()),
                        },
                        PopupListItemData {
                            id: "t702_25".into(),
                            text: "calculate_sum".to_string(),
                            detail: Some("fn(a: i32, b: i32) -> i32".to_string()),
                            icon: Some("λ".to_string()),
                            data: Some("calculate_sum".to_string()),
                        },
                    ],
                    selected: 0,
                },
                position: PopupPositionData::BelowCursor,
                width: 50,
                max_height: 15,
                bordered: true,
            },
        })
        .unwrap();

    harness.render()?;
    Ok(harness)
}

/// After typing a filter character, the re-filtered completion popup format must
/// stay consistent with the initial popup (both use `build_completion_popup`).
#[test]
fn test_completion_popup_format_consistent_after_filter() -> anyhow::Result<()> {
    let mut harness = setup_frameless_completion_popup("calc")?;

    // Verify the initial popup shows completions
    let screen_before = harness.screen_to_string();
    assert!(
        screen_before.contains("calculate_difference"),
        "Initial popup should show completions"
    );

    // Record initial popup properties
    let initial_bordered = harness
        .editor()
        .active_state()
        .popups
        .top()
        .expect("popup should be visible")
        .bordered;

    // Type a filter character — this triggers refilter_completion_popup
    harness.send_key(KeyCode::Char('u'), KeyModifiers::NONE)?;
    harness.render()?;

    // Popup should still be visible
    assert!(
        harness.editor().active_state().popups.is_visible(),
        "Popup should remain visible after typing filter char"
    );

    // The re-filtered popup MUST have the same format as the initial popup
    let popup = harness
        .editor()
        .active_state()
        .popups
        .top()
        .expect("popup should still be visible");
    assert_eq!(
        popup.bordered, initial_bordered,
        "Re-filtered popup border should match initial popup"
    );

    Ok(())
}

/// The completion popup's left edge should align with the start of the word being
/// completed, not with the current cursor position.
///
/// Example: if the user types "foo.calc" and triggers completion at position 8,
/// the popup should be aligned at column 4 (start of "calc"), not column 8 (cursor).
///
/// Bug: The popup x-coordinate is set to cursor_x, which means it's offset to the
/// right by however many characters the user has typed of the word prefix.
#[test]
fn test_completion_popup_aligns_with_word_start() -> anyhow::Result<()> {
    let mut harness = EditorTestHarness::new(80, 24)?;

    // Type "foo.calc" — the completion word starts at column 4 ("calc")
    harness.type_text("foo.calc")?;
    harness.render()?;

    // Before showing the popup, find where "foo" appears to determine gutter width
    let screen_before = harness.screen_to_string();
    let foo_row = screen_before
        .lines()
        .find(|line| line.contains("foo"))
        .expect("Should find 'foo' on screen");
    let foo_col = foo_row.find("foo").unwrap();
    // "calc" starts at foo_col + 4 (after "foo.")
    let word_start_col = foo_col + 4;
    // cursor is at foo_col + 8 (after "foo.calc")
    let cursor_col = foo_col + 8;

    let completion_items = vec![
        lsp_types::CompletionItem {
            label: "calculate".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("calculate".to_string()),
            ..Default::default()
        },
        lsp_types::CompletionItem {
            label: "calibrate".to_string(),
            kind: Some(lsp_types::CompletionItemKind::FUNCTION),
            insert_text: Some("calibrate".to_string()),
            ..Default::default()
        },
    ];
    harness.editor_mut().set_completion_items(completion_items);

    harness
        .apply_event(Event::ShowPopup {
            popup: PopupData {
                kind: PopupKindHint::Completion,
                title: None,
                description: None,
                transient: false,
                content: PopupContentData::List {
                    items: vec![
                        PopupListItemData {
                            id: "t823_25".into(),
                            text: "calculate".to_string(),
                            detail: None,
                            icon: Some("λ".to_string()),
                            data: Some("calculate".to_string()),
                        },
                        PopupListItemData {
                            id: "t829_25".into(),
                            text: "calibrate".to_string(),
                            detail: None,
                            icon: Some("λ".to_string()),
                            data: Some("calibrate".to_string()),
                        },
                    ],
                    selected: 0,
                },
                position: PopupPositionData::BelowCursor,
                width: 50,
                max_height: 15,
                bordered: false,
            },
        })
        .unwrap();

    harness.render()?;

    let screen = harness.screen_to_string();
    eprintln!("[TEST] Screen:\n{}", screen);

    // Find the row where "calculate" appears in the popup
    let popup_row = screen
        .lines()
        .find(|line| line.contains("calculate"))
        .expect("Should find popup row with 'calculate'");
    let popup_text_col = popup_row
        .find("calculate")
        .expect("Should find 'calculate' in popup row");

    eprintln!(
        "[TEST] word_start_col={}, popup_text_col={}, cursor_col={}",
        word_start_col, popup_text_col, cursor_col
    );

    // The popup's suggestion text should start near the word start column,
    // NOT at the cursor column. Allow for icon column (2-3 chars for "λ ").
    // The key assertion: popup_text_col should be closer to word_start_col
    // than to cursor_col.
    assert!(
        popup_text_col <= word_start_col + 3,
        "Popup 'calculate' starts at column {} but word 'calc' starts at column {}. \
         The popup should align with the word start, not the cursor position (col {}).\n\
         Popup row: {:?}",
        popup_text_col,
        word_start_col,
        cursor_col,
        popup_row,
    );

    Ok(())
}
