//! Reproducers for goal-column (sticky column) unit bugs.
//!
//! `Cursor::sticky_column` is defined as a *visual* column (wide-char
//! aware). Mouse click and drag used to store the *byte* column of the
//! clicked position, and bracket expansion stored a byte *position*,
//! sending later vertical moves to the wrong column. (The PageUp/PageDown
//! variant of the same unit bug is covered by unit tests in
//! `input/actions.rs`, since page motion normally routes through viewport
//! scrolling rather than the goal-column code path.)

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

/// A mouse click after wide chars must set a *visual* goal column, so a
/// following ArrowDown lands at the same on-screen column.
#[test]
fn test_click_then_down_keeps_visual_column() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness
        .load_buffer_from_text("你好你好xyz\nabcdefghijkl")
        .unwrap();

    // 你好你好 spans 8 screen cells; "xyz" starts right after it. Clicking
    // on 'x' puts the cursor at byte 12, visual column 8.
    let (x0, y0) = harness
        .find_text_on_screen("xyz")
        .expect("first line visible");
    harness.mouse_click(x0, y0).unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.type_text("X").unwrap();

    // Visual goal column 8 → X lands between 'h' and 'i'. The old byte
    // goal (12) landed it at the end of the line.
    harness.assert_screen_contains("abcdefghXijkl");
}

/// A mouse drag must also record the goal column visually.
#[test]
fn test_drag_then_down_keeps_visual_column() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();
    harness
        .load_buffer_from_text("你好你好xyz\nabcdefghijkl")
        .unwrap();

    let (x0, y0) = harness
        .find_text_on_screen("xyz")
        .expect("first line visible");
    // Drag from the line start (8 cells left of "xyz") up to 'x'.
    harness.mouse_drag(x0 - 8, y0, x0, y0).unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.type_text("X").unwrap();

    harness.assert_screen_contains("abcdefghXijkl");
}

/// Bracket expansion ({| }, Enter) used to store the cursor's byte
/// *position* as the goal column, so later vertical movement jumped to a
/// far-right column instead of staying near the indentation.
#[test]
fn test_bracket_expansion_leaves_no_bogus_goal_column() {
    // Bracket expansion needs auto_indent + auto_close, which the harness
    // disables by default.
    let mut config = fresh::config::Config::default();
    config.editor.auto_indent = true;
    config.editor.auto_close = true;
    let mut harness = EditorTestHarness::with_config(80, 24, config).unwrap();
    // The long first line inflates byte positions so the old bug (goal
    // column = byte position) is far from any real column.
    harness
        .load_buffer_from_text("0123456789012345678901234567\n()\nabcdefghijklmnop")
        .unwrap();

    let (px, py) = harness.find_text_on_screen("()").expect("parens visible");
    // Click on ')' → cursor between the parens.
    harness.mouse_click(px + 1, py).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Mark the indent column so the assertion adapts to whatever
    // auto-indent produced.
    harness.type_text("Y").unwrap();
    let (yx, _) = harness.find_text_on_screen("Y").expect("marker visible");

    let (tx, _) = harness
        .find_text_on_screen("abcdefghijklmnop")
        .expect("target line visible");

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.type_text("X").unwrap();

    // The cursor after typing Y sits one past the marker's column; two
    // ArrowDowns must keep that column on the target line.
    let target = "abcdefghijklmnop";
    let col = (yx - tx) as usize + 1;
    assert!(col < target.len(), "indent unexpectedly wide");
    let expected = format!("{}X{}", &target[..col], &target[col..]);
    harness.assert_screen_contains(&expected);
}

/// Click the cell `click`, check the cursor is drawn there, press `key`, and
/// return where the cursor is drawn then.
fn click_then(harness: &mut EditorTestHarness, click: (u16, u16), key: KeyCode) -> (u16, u16) {
    harness.mouse_click(click.0, click.1).unwrap();
    harness.render().unwrap();
    assert_eq!(
        harness.screen_cursor_position(),
        click,
        "the click should put the cursor where it landed\n{}",
        harness.screen_to_string()
    );
    harness.send_key(key, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.screen_cursor_position()
}

/// A click on a tab-indented line must set the goal column from the column
/// the tabs are drawn to, not from a count that treats each tab as zero
/// columns wide: the following Down landed 2 × `tab_size` columns left of
/// the clicked one.
#[test]
fn test_click_after_tabs_then_down_keeps_screen_column() {
    for tab_size in [4usize, 8] {
        let mut config = fresh::config::Config::default();
        config.editor.tab_size = tab_size;
        let mut harness = EditorTestHarness::with_config(80, 24, config).unwrap();
        let _fixture = harness
            .load_buffer_from_text("\t\tabcdefghijklmnop\nABCDEFGHIJKLMNOPQRSTUVWXYZ\n")
            .unwrap();
        let (x, y) = harness
            .find_text_on_screen("abcdefghijklmnop")
            .expect("first line visible");
        // Click on `f`.
        let click = (x + 5, y);
        let after = click_then(&mut harness, click, KeyCode::Down);
        assert_eq!(
            after,
            (click.0, click.1 + 1),
            "tab_size {tab_size}: Down after the click should keep the clicked \
             screen column\n{}",
            harness.screen_to_string()
        );
        // And Up returns to the clicked character.
        harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
        harness.render().unwrap();
        assert_eq!(harness.screen_cursor_position(), click);
    }
}

/// The same with tabs and double-width characters before the clicked one.
#[test]
fn test_click_after_tabs_and_wide_chars_then_down_keeps_screen_column() {
    let mut config = fresh::config::Config::default();
    config.editor.tab_size = 4;
    let mut harness = EditorTestHarness::with_config(80, 24, config).unwrap();
    let _fixture = harness
        .load_buffer_from_text("\t你好\tabcdef\nABCDEFGHIJKLMNOPQRSTUVWXYZ\n")
        .unwrap();
    let (x, y) = harness
        .find_text_on_screen("abcdef")
        .expect("first line visible");
    let click = (x + 2, y);
    let after = click_then(&mut harness, click, KeyCode::Down);
    assert_eq!(
        after,
        (click.0, click.1 + 1),
        "Down after the click should keep the clicked screen column\n{}",
        harness.screen_to_string()
    );
}

/// With soft wrap on, the goal column is a column of the visual row, so a
/// click on a continuation row of a tab-indented line followed by Down must
/// land straight below it, on the next row.
#[test]
fn test_click_on_wrapped_row_then_down_keeps_screen_column() {
    let mut config = fresh::config::Config::default();
    config.editor.tab_size = 4;
    config.editor.line_wrap = true;
    let mut harness = EditorTestHarness::with_config(40, 24, config).unwrap();
    let words: Vec<String> = (0..40).map(|i| format!("w{i:02}")).collect();
    let _fixture = harness
        .load_buffer_from_text(&format!("\t\t{}\n", words.join(" ")))
        .unwrap();
    let (x, y) = harness.find_text_on_screen("w00").expect("line visible");
    // Second visual row of the line, a few columns into its text.
    let click = (x + 6, y + 1);
    let after = click_then(&mut harness, click, KeyCode::Down);
    assert_eq!(
        after,
        (click.0, click.1 + 1),
        "Down after the click should land on the next visual row, same column\n{}",
        harness.screen_to_string()
    );
}

/// A drag over a tab-indented line records the goal column the same way.
#[test]
fn test_drag_after_tabs_then_down_keeps_screen_column() {
    let mut config = fresh::config::Config::default();
    config.editor.tab_size = 4;
    let mut harness = EditorTestHarness::with_config(80, 24, config).unwrap();
    let _fixture = harness
        .load_buffer_from_text("\t\tabcdefghijklmnop\nABCDEFGHIJKLMNOPQRSTUVWXYZ\n")
        .unwrap();
    let (x, y) = harness
        .find_text_on_screen("abcdefghijklmnop")
        .expect("first line visible");
    // Drag from `a` to `f`.
    harness.mouse_drag(x, y, x + 5, y).unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    assert_eq!(
        harness.screen_cursor_position(),
        (x + 5, y + 1),
        "Down after the drag should keep the head's screen column\n{}",
        harness.screen_to_string()
    );
}
