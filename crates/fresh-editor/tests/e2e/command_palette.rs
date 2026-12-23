use crate::common::fixtures::TestFixture;
use crate::common::harness::EditorTestHarness;
use std::fs;

/// Test command palette trigger and rendering
#[test]
fn test_command_palette_trigger() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger Quick Open with Ctrl+P (defaults to command mode with > prefix)
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Check that the Quick Open hints line is visible
    harness.assert_screen_contains(">command");

    // It lists commands, in alphabetical order (a fresh editor has no
    // history to put first). Which commands the first page shows is not
    // asserted: it changes whenever a command is added that sorts early.
    let screen = harness.screen_to_string();
    let names: Vec<&str> = screen
        .lines()
        .filter_map(|l| l.trim_start().strip_prefix("│  "))
        .filter_map(|row| row.split("  ").next())
        .map(str::trim)
        .filter(|n| !n.is_empty())
        .collect();
    assert!(names.len() >= 5, "the palette lists commands:\n{screen}");
    let mut sorted = names.clone();
    sorted.sort();
    assert_eq!(
        names, sorted,
        "commands are listed alphabetically:\n{screen}"
    );
}

/// Test command palette autocomplete filtering
#[test]
fn test_command_palette_autocomplete() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "open" to filter commands (Quick Open already starts with > prefix)
    harness.type_text("open").unwrap();

    // Should show filtered results
    harness.assert_screen_contains("Open File");

    // Should not show non-matching commands
    // (We might still see them if there are many results, but "Open File" should be first)
}

/// Test command palette navigation with Up/Down
#[test]
fn test_command_palette_navigation() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains(">command");

    // Navigate down
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Navigate up
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Commands should still be visible (alphabetically sorted, so Add Cursor commands first)
    harness.assert_screen_contains("Add Cursor Above");
}

/// Test command palette Tab completion
#[test]
fn test_command_palette_tab_completion() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type partial text - use "open f" to specifically match "Open File"
    harness.type_text("open f").unwrap();

    // Press Tab to accept first suggestion
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // The input should be completed to "Open File"
    harness.assert_screen_contains(">Open File");
    // Note: The prompt shows ">command" followed by the input text
}

/// Test command palette cancel with Escape
#[test]
fn test_command_palette_cancel() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains(">command");

    // Cancel with Escape
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Prompt should be gone
    harness.assert_screen_not_contains(">command");
    harness.assert_screen_contains("Cancelled");
}

/// Test executing a command from the palette
#[test]
fn test_command_palette_execute() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.render().unwrap();

    // Verify line numbers are shown initially (default config)
    harness.assert_screen_contains("1 │");

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type a valid command name - use "Toggle Line Numbers" which has visible effect
    harness.type_text("Toggle Line Numbers").unwrap();

    // Execute with Enter
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Line numbers should now be hidden
    harness.assert_screen_not_contains("1 │");
}

/// Test Quick Open file mode with path:line:col
#[test]
fn test_quick_open_file_path_line_col() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let content = "11111\n22222\nABCDE12345\n44444\n";
    fs::write(project_root.join("jump.txt"), content).unwrap();

    // Open Quick Open (command mode), then switch to file mode
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();

    // Type path with line/column suffix and open it
    harness.type_text("jump.txt:3:5").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness.process_async_and_render().unwrap();
    harness.render().unwrap();

    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Ln 3") && screen.contains("Col 5") && screen.contains("ABCDE12345")
        })
        .expect("Cursor should jump to Ln 3, Col 5 after Quick Open");
}

/// Test Quick Open file mode with path:line (no column)
#[test]
fn test_quick_open_file_path_line_only() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let content = "11111\n22222\nABCDE12345\n44444\n";
    fs::write(project_root.join("jump.txt"), content).unwrap();

    // Open Quick Open (command mode), then switch to file mode
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();

    // Type path with line-only suffix and open it
    harness.type_text("jump.txt:3").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness.process_async_and_render().unwrap();
    harness.render().unwrap();

    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Ln 3") && screen.contains("Col 1") && screen.contains("ABCDE12345")
        })
        .expect("Cursor should jump to Ln 3, Col 1 after Quick Open");
}

/// Helper: write a fixture file with `n` lines of the form `LINEn\n`.
///
/// Tests here use long files so the live-preview jump scrolls the viewport
/// noticeably, which is observable in the rendered output (per CONTRIBUTING.md:
/// e2e tests examine rendered output, not internal state).
fn write_numbered_lines(path: &std::path::Path, n: usize) {
    let mut s = String::new();
    for i in 1..=n {
        s.push_str(&format!("LINE{i}\n"));
    }
    fs::write(path, s).unwrap();
}

/// Quick Open goto-line (":N") should live-preview the jump as the user types,
/// so the cursor moves to line N before pressing Enter (issue #1253).
#[test]
fn test_quick_open_goto_line_live_preview() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();
    // Baseline: viewport starts at the top, LINE80 is far off-screen.
    assert!(
        !harness.screen_to_string().contains("LINE80"),
        "Baseline viewport should not include line 80"
    );

    // Open Quick Open, clear the ">" prefix, then type ":80".
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(":80").unwrap();

    // Live preview must have scrolled the viewport toward line 80, while the
    // prompt is still open (no Enter pressed). The suggestion popup overlays
    // the bottom rows, so line 80 itself may render behind it; check a line
    // that's guaranteed to be in the visible content area and confirm the
    // original top-of-file line is gone.
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains("  1 │ LINE1")
        })
        .expect("Viewport should scroll toward line 80 during ':80' preview");
}

/// Extending the live preview to a new number jumps again in the same prompt.
#[test]
fn test_quick_open_goto_line_live_preview_updates() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();

    // First preview to line 40 — viewport scrolls so line 35 is visible.
    harness.type_text(":40").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 35 │ LINE35") && !screen.contains("  1 │ LINE1")
        })
        .expect("Viewport should scroll toward line 40");

    // Change the target to line 80 — viewport should follow.
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("80").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains(" 35 │ LINE35")
        })
        .expect("Viewport should follow the updated target to line 80");
}

/// Canceling the Quick Open prompt (Esc) after a live-preview jump should
/// restore the cursor to where it was before the prompt was opened. Observable
/// in the rendered output as the viewport scrolling back and the status bar
/// reporting the original line.
#[test]
fn test_quick_open_goto_line_live_preview_cancel_restores() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(":80").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains("  1 │ LINE1")
        })
        .expect("Preview should scroll toward line 80");

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // After Esc, the prompt closes and the status bar becomes visible; the
    // cursor must be back on line 1 and the viewport scrolled back to it.
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Ln 1,") && screen.contains("  1 │ LINE1")
        })
        .expect("Esc should restore cursor to pre-preview line 1");
}

/// Clicking in the editor while a goto-line preview is active should commit
/// the click as the new cursor position — Esc afterwards must NOT restore
/// the pre-preview snapshot over the user's click.
#[test]
fn test_quick_open_goto_line_live_preview_mouse_click_commits() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(":80").unwrap();
    // Wait for the goto-line preview to be fully in effect, gated on TWO
    // observables that must hold simultaneously:
    //   - " 78 │ LINE78" — viewport scrolled to expose line 78 in the gutter
    //   - "Go to line 80" — goto-line provider has fully replaced the
    //     transient suggestions (file finder, command palette, etc.) that
    //     populate the popup during the intermediate `Backspace`, `:`,
    //     `:8` keystrokes.
    // The status bar is hidden while a suggestions popup is visible
    // (render.rs:143), so we cannot also check "Ln 80," here. Asserting
    // the popup label is what guarantees the popup has shrunk to its
    // 1-item goto-line shape — important because since commit 53d5238
    // the popup's outer rect absorbs clicks across its full chrome, so
    // reading coordinates on a transient taller-popup frame would have
    // the click silently no-op against the wrong layout.
    //
    // `wait_until_stable` (not plain `wait_until`): on slow CI runners
    // this test failed fast three times (macOS ×1, Windows ×2 — never
    // reproduced locally, 25/25 green under load) with no diagnostic
    // output. The stability phase rules out clicking on a frame that
    // met the condition mid-transition while a late async suggestion
    // refresh was still reshaping the popup; the panic paths below all
    // dump the screen so a fourth failure explains itself.
    // Drain the background Quick Open file scan BEFORE reading click
    // coordinates: on slow CI runners (the strike-4 evidence — Windows,
    // screen showing the restored pre-preview `Ln 1` after Esc) the
    // scan's `files_loaded` delivery lands seconds after Ctrl+P, inside
    // the click window, and its suggestion refresh re-enters
    // `apply_goto_line_preview` between the observed frame and the
    // click's hit-test. Locally the scan completes in milliseconds,
    // which is why this never reproduced (25/25 under load). Quiescence
    // first makes the interleaving impossible rather than unlikely.
    harness
        .wait_for_async_quiescence(3)
        .expect("async pipeline should go quiet after the file scan");

    if let Err(e) = harness.wait_until_stable(|h| {
        let s = h.screen_to_string();
        s.contains(" 78 │ LINE78") && s.contains("Go to line 80")
    }) {
        panic!(
            "Goto-line preview wait errored: {e:#}\nscreen:\n{}",
            harness.screen_to_string()
        );
    }

    // Locate the click target by the unique editor-body pattern
    // "│ LINE78": the `│` gutter separator only appears in the editor
    // body, never in popup chrome or hint bars. Click in the LINE78 text
    // (skip past "│ ") so the coordinate is unambiguously over editor
    // content rather than gutter or popup.
    let (anchor_col, target_row) = match harness.find_text_on_screen("│ LINE78") {
        Some(hit) => hit,
        None => panic!(
            "LINE78 row vanished between the stable wait and the click — screen:\n{}",
            harness.screen_to_string()
        ),
    };
    // find_text_on_screen returns the column of the matched substring's
    // first byte ('│', 1 cell wide). "LINE78" starts 2 columns to the
    // right of the separator (`│ LINE78`).
    let click_col = anchor_col + 2;
    if let Err(e) = harness.mouse_click(click_col, target_row) {
        panic!(
            "mouse_click({click_col},{target_row}) errored: {e:#}\nscreen:\n{}",
            harness.screen_to_string()
        );
    }

    // Post-click evidence for any future failure (nextest surfaces
    // captured stderr only when the test fails): the byte position
    // tells whether the click committed (line 78 ≈ byte 540) or was
    // absorbed (still at the preview target, line 80), and the frame
    // shows the popup/viewport state the click was hit-tested against.
    if let Err(e) = harness.render() {
        panic!("post-click render errored: {e:#}");
    }
    eprintln!(
        "post-click: cursor_byte={} screen:\n{}",
        harness.cursor_position(),
        harness.screen_to_string()
    );

    if let Err(e) = harness.send_key(KeyCode::Esc, KeyModifiers::NONE) {
        panic!(
            "Esc after click errored: {e:#}\nscreen:\n{}",
            harness.screen_to_string()
        );
    }

    // The pre-preview snapshot (line 1) must NOT overwrite the click target
    // (line 78) — status bar must report line 78 after the prompt closes.
    //
    // Wait for the status bar to report *a* line, then assert which one,
    // rather than waiting for line 78 itself. The click and the Esc are both
    // fully dispatched by the time we get here, so the cursor's line is
    // already decided: if the click did not land where this test intends —
    // absorbed by the suggestion popup's outer rect, or a row off — the
    // status bar will say so on its first frame and no later frame will
    // change it. Waiting on "Ln 78," in that case is a wait for a state that
    // can no longer arrive, i.e. a 180 s nextest timeout with no failed
    // assertion to point at (CONTRIBUTING Code §16); this way the same
    // failure names the line the cursor actually ended on.
    harness
        .wait_until(|h| h.screen_to_string().contains(", Col "))
        .expect("Status bar should be visible once the prompt closes");
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Ln 78,"),
        "Cursor should stay on the clicked line 78 — pre-preview snapshot must be \
         dropped on editor click; screen:\n{screen}"
    );
}

/// A buffer edit that shifts the cursor via `adjust_for_edit` while the
/// preview is active invalidates the snapshot: Esc afterwards must NOT restore
/// the pre-preview byte position, which no longer corresponds to the original
/// line number.
#[test]
fn test_quick_open_goto_line_live_preview_buffer_edit_invalidates() {
    use crossterm::event::{KeyCode, KeyModifiers};
    use fresh::model::event::{CursorId, Event};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(":50").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 45 │ LINE45") && !screen.contains("  1 │ LINE1")
        })
        .expect("Preview should scroll toward line 50");

    // Simulate an async external edit (LSP code action, plugin, format-on-save)
    // inserting a single line at the start of the buffer. Use a cursor_id that
    // doesn't match any cursor so the primary cursor only receives
    // `adjust_for_edit` (no end-of-insertion jump).
    harness
        .apply_event(Event::Insert {
            position: 0,
            text: "PREFIX\n".to_string().into(),
            cursor_id: CursorId(999_999),
        })
        .unwrap();

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // Inserting one line before the cursor shifts it via `adjust_for_edit`
    // from line 50 to physical line 51 of the edited buffer (LINE50 text).
    // If the restore had fired, the viewport would have snapped back to the
    // top of the buffer (gutter line "  1 │ PREFIX") and LINE50 would scroll
    // out of view. Rendered-output evidence that the snapshot was dropped:
    // the viewport still shows content around the adjusted cursor.
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 51 │ LINE50") && !screen.contains("  1 │ PREFIX")
        })
        .expect(
            "Esc must not restore the stale pre-preview snapshot after an external edit \
             shifted the cursor — expected viewport to stay near line 51 (LINE50), \
             not snap back to the PREFIX line at the top",
        );
}

/// Changing the prefix away from ":" should restore the cursor even without
/// cancelling (so the preview doesn't leak into other providers).
#[test]
fn test_quick_open_goto_line_live_preview_restores_when_prefix_changes() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(":80").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains("  1 │ LINE1")
        })
        .expect("Preview should scroll toward line 80");

    // Replace ":80" with ">toggle" to switch to the command provider — this
    // should restore the pre-preview viewport (line 1 visible again).
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(">toggle").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("  1 │ LINE1") && !screen.contains(" 75 │ LINE75")
        })
        .expect(
            "Switching providers should restore the pre-preview viewport — line 1 visible, \
             line 75 no longer visible",
        );
}

/// Quick Open `:N` preview must center the target line in the viewport, not
/// pin it to the bottom edge. Without centering, the suggestion popup (which
/// overlays the bottom rows) obscures the line the user is trying to navigate
/// to, making the live preview useless for its stated purpose.
///
/// Discriminator: when previewing line 50 in a 100-line file, a line BELOW
/// the target (e.g. LINE55) must be visible — that's only possible when the
/// viewport is centered around line 50. If the cursor is pinned to the
/// bottom of the viewport (old `ensure_visible` behavior), nothing past the
/// cursor line can be visible.
#[test]
fn test_quick_open_goto_line_live_preview_centers_target() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(":50").unwrap();

    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            // A line below the target (LINE55) is visible → the viewport is
            // centered around line 50, not bottom-pinned.
            screen.contains(" 55 │ LINE55")
        })
        .expect(
            "Quick Open ':50' preview should center line 50 in the viewport so lines \
             below it (like LINE55) are visible — otherwise the target line is obscured \
             by the suggestion popup at the bottom of the screen",
        );
}

/// The standalone `Goto Line` prompt should likewise center the target line in
/// the viewport during live preview, rather than pinning it to the bottom.
#[test]
fn test_goto_line_prompt_live_preview_centers_target() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("50").unwrap();

    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 55 │ LINE55")
        })
        .expect(
            "Goto Line prompt '50' preview should center line 50 so lines below it \
             (like LINE55) are visible — otherwise the target is obscured by the prompt",
        );
}

/// The standalone `Goto Line` prompt (Ctrl+G) should live-preview the jump as
/// the user types a line number, mirroring the Quick Open `:N` behavior (same
/// snapshot/restore plumbing, just a different input parser).
#[test]
fn test_goto_line_prompt_live_preview() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();
    assert!(
        !harness.screen_to_string().contains("LINE80"),
        "Baseline viewport should not include line 80"
    );

    // Open the Goto Line prompt (Ctrl+G) and type the target line. Nothing is
    // pressed to confirm — the preview must take effect as we type.
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("80").unwrap();

    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains("  1 │ LINE1")
        })
        .expect("Goto Line prompt should live-preview the jump toward line 80");
}

/// Extending the Goto Line prompt preview to a new number jumps again.
#[test]
fn test_goto_line_prompt_live_preview_updates() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();

    harness.type_text("40").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 35 │ LINE35") && !screen.contains("  1 │ LINE1")
        })
        .expect("Preview should scroll toward line 40");

    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("80").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains(" 35 │ LINE35")
        })
        .expect("Preview should follow the updated target to line 80");
}

/// Canceling the Goto Line prompt (Esc) after a live-preview jump should
/// restore the cursor to where it was before the prompt was opened.
#[test]
fn test_goto_line_prompt_live_preview_cancel_restores() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("80").unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 75 │ LINE75") && !screen.contains("  1 │ LINE1")
        })
        .expect("Preview should scroll toward line 80");

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Ln 1,") && screen.contains("  1 │ LINE1")
        })
        .expect("Esc should restore cursor to pre-preview line 1");
}

/// Confirming the Goto Line prompt commits the live-preview jump: the cursor
/// stays at the target even after any subsequent focus-loss path fires.
#[test]
fn test_goto_line_prompt_live_preview_confirm_keeps_jump() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 100);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("80").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 80,"))
        .expect("Enter should confirm the preview and leave the cursor on line 80");
}

/// With relative_line_numbers enabled, goto line prompt accepts negative numbers
/// to jump relative to current cursor position.
#[test]
fn test_goto_line_prompt_relative_negative_offset() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut config = fresh::config::Config::default();
    config.editor.relative_line_numbers = true;

    let mut harness = EditorTestHarness::with_temp_project_and_config(100, 24, config).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 50);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    // Verify we start at line 1
    harness.assert_screen_contains("Ln 1");

    // Open the Goto Line prompt (Ctrl+G) and type -5 to go 5 lines up
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("-5").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 1,"))
        .expect("-5 should jump to line 1 (clamped from -5)");
}

/// With relative_line_numbers enabled, goto line prompt accepts positive
/// relative offset with + prefix.
#[test]
fn test_goto_line_prompt_relative_positive_offset() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut config = fresh::config::Config::default();
    config.editor.relative_line_numbers = true;

    let mut harness = EditorTestHarness::with_temp_project_and_config(100, 24, config).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 50);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    // Verify we start at line 1
    harness.assert_screen_contains("Ln 1");

    // Open the Goto Line prompt (Ctrl+G) and type +20 to jump 20 lines down
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("+20").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 21,"))
        .expect("+20 should jump to line 21 (relative to cursor)");
}

/// Issue #1750: a `+N`/`-N` in the Go to Line prompt should always be a
/// relative jump, regardless of the `relative_line_numbers` display setting.
#[test]
fn test_goto_line_prompt_signed_input_is_relative_without_setting() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 50);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();

    // Jump to an absolute line first, so a relative offset has somewhere to
    // start from. Default config has relative_line_numbers = false.
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("10").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 10,"))
        .expect("Absolute `10` should jump to line 10 even without relative_line_numbers");

    // `+5` from line 10 should land on line 15.
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("+5").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 15,"))
        .expect("`+5` should be a relative jump regardless of the setting");

    // `-3` from line 15 should land on line 12.
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("-3").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 12,"))
        .expect("`-3` should be a relative jump regardless of the setting");
}

/// Issue #1750: an unsigned line number is always absolute, even when the
/// `relative_line_numbers` display setting is enabled.
#[test]
fn test_goto_line_prompt_unsigned_input_is_absolute_with_relative_setting() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut config = fresh::config::Config::default();
    config.editor.relative_line_numbers = true;

    let mut harness = EditorTestHarness::with_temp_project_and_config(100, 24, config).unwrap();
    let project_root = harness.project_dir().unwrap();

    let jump_path = project_root.join("jump.txt");
    write_numbered_lines(&jump_path, 50);

    harness.open_file(&jump_path).unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Ln 1");

    // Even with relative line numbers shown in the gutter, typing `25` (no
    // sign) means absolute line 25 — not "25 lines down from the cursor".
    harness
        .send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("25").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Ln 25,"))
        .expect("Unsigned `25` should jump to absolute line 25 regardless of the setting");
}

/// Test command palette fuzzy matching
#[test]
fn test_command_palette_fuzzy_matching() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "sf" which should match "Save File" (fuzzy match)
    harness.type_text("sf").unwrap();

    // Should show "Save File" in suggestions
    harness.assert_screen_contains("Save File");
}

/// Test Tab completion skips disabled suggestions
#[test]
fn test_command_palette_tab_skip_disabled() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "save file" to specifically match "Save File"
    // Using just "save" may fuzzy match other commands first
    harness.type_text("save file").unwrap();

    // Press Tab to accept first suggestion
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // The input should be completed (should work with available commands)
    harness.assert_screen_contains(">Save File");
}

/// Test Tab completion doesn't accept disabled suggestions
#[test]
fn test_command_palette_tab_on_disabled() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "undo" - this command requires Normal context
    // Since we're in Normal context, it should be available
    harness.type_text("undo").unwrap();

    // Press Tab to accept the suggestion
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // The input should be completed
    harness.assert_screen_contains(">Undo");

    // Now clear and try a different command
    // Clear input
    for _ in 0..4 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }

    // Type "focus" which will match "Focus Editor" and "Focus File Explorer"
    // "Focus Editor" requires FileExplorer context (disabled in Normal)
    // "Focus File Explorer" should be available in Normal context
    harness.type_text("focus e").unwrap();
    harness.render().unwrap();

    // The first match might be "Focus Editor" which is disabled in Normal context
    // Tab should either skip it or not accept it
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // After Tab, we should have an enabled command in the input
    // Let's just check that SOMETHING happened (either it completed or stayed as is)
    // This test is to verify the behavior - we'll fix it if it's broken
    let screen = harness.screen_to_string();
    println!("Screen after Tab on 'focus e': {screen}");

    // For now, just assert we still have the command palette open
    harness.assert_screen_contains(">command");
}

/// Test Tab completion doesn't work when all suggestions are disabled
#[test]
fn test_command_palette_tab_all_disabled() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type a single-term query to match only "Focus Editor" which is disabled in Normal context.
    // Using a single term (no spaces) avoids multi-term description matching which could
    // match enabled commands and change the selected suggestion.
    harness.type_text("FocusEditor").unwrap();
    harness.render().unwrap();

    // Check that "Focus Editor" is shown (should be greyed out)
    harness.assert_screen_contains("Focus Editor");

    // Press Tab - it should not accept the disabled suggestion
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // The input should NOT have been auto-completed to disabled command
    // It should still be "FocusEditor" not "Focus Editor"
    let screen = harness.screen_to_string();
    println!("Screen after Tab on disabled 'FocusEditor': {screen}");

    // Check that input didn't change (tab should do nothing on disabled suggestions)
    harness.assert_screen_contains("FocusEditor");
}

/// Test Enter executes the selected (highlighted) command, not the typed text
#[test]
fn test_command_palette_enter_uses_selection() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "new file" which will specifically match "New File"
    // (using just "new" may match other commands like "Navigate Forward")
    harness.type_text("new file").unwrap();

    // The first suggestion should be "New File" (selected by default)
    harness.assert_screen_contains("New File");

    // Press Enter - should execute "New File" command, not try to find "new file" command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should NOT see error about unknown command
    harness.assert_screen_not_contains("Unknown command");

    // Should see the result of executing New File command
    // (new_buffer() sets status message to "New buffer")
    harness.assert_screen_contains("New buffer");
}

/// Test Enter with partial match uses the highlighted selection
#[test]
fn test_command_palette_enter_partial_match() {
    use crossterm::event::{KeyCode, KeyModifiers};
    use tempfile::TempDir;

    let temp_dir = TempDir::new().unwrap();
    let file_path = temp_dir.path().join("partial_match.txt");
    std::fs::write(&file_path, "hello").unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    harness.open_file(&file_path).unwrap();
    harness.render().unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "sav" which matches "Save File" and "Save File As"
    harness.type_text("sav").unwrap();

    // Navigate down to select "Save File As"
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Press Enter - should execute the selected command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should execute the selected command, not fail on "sav"
    harness.assert_screen_not_contains("Unknown command: sav");
}

/// Test scrolling beyond visible suggestions keeps selection visible
#[test]
fn test_command_palette_scroll_beyond_visible() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Commands are sorted alphabetically, first is "Add Cursor Above"
    harness.assert_screen_contains("Add Cursor Above");

    // With no filter, we should have many commands
    // The popup shows max 10 items at a time

    // Press Down 15 times to go well beyond the first 10 visible items
    for _ in 0..15 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();

    // The selection should still be visible (the view should have scrolled)
    // We can verify this by checking that the view has scrolled beyond the first commands
    // After scrolling down 15 times, first command "Add Cursor Above" should NOT be visible
    harness.assert_screen_not_contains("Add Cursor Above");

    // Now press Enter - it should execute the selected command (whatever is selected)
    // not fail with "Unknown command"
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should NOT see "Unknown command" error
    harness.assert_screen_not_contains("Unknown command");
}

/// Regression for #1660: keyboard navigation must only scroll the suggestion
/// list when the selection moves out of the viewport. While the selection
/// stays inside the visible window, the popup contents must not shift — a
/// recenter on every Down keystroke breaks the "click on a near-bottom item"
/// flow because the item ends up under a different mouse position.
#[test]
fn test_command_palette_keyboard_nav_inside_viewport_does_not_scroll() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(120, 30).unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // The first command (alphabetically) — anchored on row 0 of the list.
    let initial_top = harness
        .find_text_on_screen("Add Cursor Above")
        .expect("Top item should be visible when popup opens")
        .1;

    // 9 Down keys take selection from row 0 to row 9 — still inside the
    // 10-row viewport, so the top item must not have scrolled away.
    for _ in 0..9 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();

    let still_top = harness
        .find_text_on_screen("Add Cursor Above")
        .expect("Top item should still be on the same row — no scroll yet");
    assert_eq!(
        still_top.1, initial_top,
        "Top suggestion row must not have moved while selection stays inside the viewport"
    );

    // 10th Down moves selection past the viewport; only now should the list
    // scroll so the top item disappears.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Add Cursor Above");
}

/// Test that "New File" command actually switches to the new buffer
#[test]
fn test_command_palette_new_file_switches_buffer() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let fixture = TestFixture::new("test.txt", "Original content\nLine 2\nLine 3").unwrap();

    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Open the fixture file
    harness.open_file(&fixture.path).unwrap();
    harness.render().unwrap();

    // Should see the original content
    harness.assert_screen_contains("Original content");
    harness.assert_screen_contains("Line 2");

    // The tab should show the filename
    harness.assert_screen_contains("test.txt");

    // Now use command palette to create a new file
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    // Use "new file" to specifically match New File command
    harness.type_text("new file").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should see status message confirming new buffer
    harness.assert_screen_contains("New buffer");

    // Should now have two tabs
    harness.assert_screen_contains("test.txt");
    harness.assert_screen_contains("[No Name]");

    // The important part: the CONTENT should now be empty (new buffer)
    // NOT showing the original content anymore
    harness.assert_screen_not_contains("Original content");
    harness.assert_screen_not_contains("Line 2");

    // The cursor should be at the start of an empty buffer
    let screen = harness.screen_to_string();
    println!("Screen after New File:\n{screen}");

    // Verify we can type in the new buffer
    harness.type_text("New buffer text").unwrap();
    harness.assert_screen_contains("New buffer text");
    harness.assert_screen_not_contains("Original content");
}

/// Test that Toggle Line Wrap command is available
#[test]
fn test_command_palette_toggle_line_wrap() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "toggle line" to filter
    harness.type_text("toggle line").unwrap();
    harness.render().unwrap();

    // Should show "Toggle Line Wrap" command
    harness.assert_screen_contains("Toggle Line Wrap");
}

/// Test that File Explorer toggle commands are available
#[test]
fn test_command_palette_file_explorer_toggles() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "toggle hidden" to filter
    harness.type_text("toggle hidden").unwrap();
    harness.render().unwrap();

    // Should show "Toggle Hidden Files" command
    harness.assert_screen_contains("Toggle Hidden Files");

    // Clear and search for gitignored (use specific term to avoid description matches)
    for _ in 0..13 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }

    harness.type_text("gitignored").unwrap();
    harness.render().unwrap();

    // Should show "Toggle Gitignored Files" command
    harness.assert_screen_contains("Toggle Gitignored Files");
}

/// Test that command palette can be invoked from file explorer
#[test]
fn test_command_palette_from_file_explorer() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Open file explorer (Ctrl+E)
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::CONTROL)
        .unwrap();
    // Wait for file explorer to appear
    harness
        .wait_until(|h| h.screen_to_string().contains("File Explorer"))
        .unwrap();

    // Verify file explorer is open by checking for the UI element
    harness.assert_screen_contains("File Explorer");

    // Now trigger the command palette from file explorer with Ctrl+P
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should show the command palette
    harness.assert_screen_contains(">command");

    // Should show commands (Calibrate Keyboard appears early alphabetically)
    harness.assert_screen_contains("Calibrate Keyboard");

    // Should be able to execute a command
    harness.type_text("toggle hidden").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Command should execute successfully (Toggle Hidden Files)
    // We should see a status message about the toggle
    let screen = harness.screen_to_string();
    println!("Screen after toggle hidden: {}", screen);

    // The command should have executed (not showing error about unavailable)
    harness.assert_screen_not_contains("not available");
}

/// Test that Up arrow stops at the beginning of the list instead of wrapping
#[test]
fn test_command_palette_up_no_wraparound() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Commands are sorted alphabetically, first is "Add Cursor Above"
    harness.assert_screen_contains("Add Cursor Above");

    // The first suggestion should be selected by default
    // Press Up - should stay at the first item, not wrap to the end
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Press Enter to execute the selected command
    // If we wrapped around, we would execute the last command in the list
    // If we stayed at the first command, we would execute "Add Cursor Above"
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // "Add Cursor Above" adds a cursor above the current one
    // The editor should now have 2 cursors - check via cursor count or status
    // For simplicity, just verify we're back in normal mode (no error)
    harness.assert_screen_not_contains("Unknown command");
}

/// Test that Down arrow stops at the end of the list instead of wrapping
#[test]
fn test_command_palette_down_no_wraparound() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Filter to get a small set of commands
    harness.type_text("save f").unwrap();
    harness.render().unwrap();

    // Should match "Save File" and "Save File As" (plus possible description matches)
    harness.assert_screen_contains("Save File");

    // Press Down many times - way past the end of the list
    for _ in 0..200 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();
    let screen_at_end = harness.screen_to_string();

    // Press Down many more times - should stay at the last item (no wraparound)
    for _ in 0..200 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();
    let screen_still_at_end = harness.screen_to_string();

    // If no wraparound, the screen should be identical (cursor stayed at the end)
    assert_eq!(
        screen_at_end, screen_still_at_end,
        "Down arrow should not wrap around at the end of the list"
    );
}

/// Test that PageUp stops at the beginning of the list instead of wrapping
#[test]
fn test_command_palette_pageup_no_wraparound() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Commands are sorted alphabetically, first is "Add Cursor Above"
    harness.assert_screen_contains("Add Cursor Above");

    // Press Down a few times to move away from the first item
    for _ in 0..5 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();

    // Now press PageUp multiple times - should return to beginning and stay there
    for _ in 0..3 {
        harness
            .send_key(KeyCode::PageUp, KeyModifiers::NONE)
            .unwrap();
    }
    harness.render().unwrap();

    // Press Enter to execute the selected command (should be first: Add Cursor Above)
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should execute first command - "Add Cursor Above" adds a cursor
    // Just verify we didn't execute a command from the end of the list
    harness.assert_screen_not_contains("Unknown command");
}

/// Test that PageDown stops at the end of the list instead of wrapping
#[test]
fn test_command_palette_pagedown_no_wraparound() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Commands are sorted alphabetically, first is "Add Cursor Above"
    harness.assert_screen_contains("Add Cursor Above");

    // Press PageDown many times to try reaching the end
    // There are 80+ commands, PageDown moves by 10
    for _ in 0..10 {
        harness
            .send_key(KeyCode::PageDown, KeyModifiers::NONE)
            .unwrap();
    }
    harness.render().unwrap();

    // After pressing PageDown many times, verify we moved from the first command
    // The first command "Add Cursor Above" should no longer be highlighted/at top
    // We verify this by pressing PageUp once to see if we can go back
    harness
        .send_key(KeyCode::PageUp, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // We should still be far from the beginning
    // Execute the command and verify we didn't wrap to the first command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify command executed without error
    harness.assert_screen_not_contains("Unknown command");
}

/// Test that keyboard shortcuts are displayed in the command palette
#[test]
fn test_command_palette_shows_shortcuts() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(120, 30).unwrap();

    // Trigger the command palette with Ctrl+P
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Check that the command palette is visible
    harness.assert_screen_contains(">command");

    // Check that commands with shortcuts are visible (commands sorted alphabetically)
    // Add Cursor Above should show Ctrl+Alt+↑ (or ⌘+⌥+↑ on macOS)
    harness.assert_screen_contains("Add Cursor Above");
    // On macOS, Ctrl is ⌘ and Alt is ⌥
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Ctrl+Alt+") || screen.contains("⌘+⌥+"),
        "Should show shortcut for Add Cursor Above"
    );

    // Add Cursor Below should show Ctrl+Alt+↓
    harness.assert_screen_contains("Add Cursor Below");

    // Filter to "Copy" to bring it into the visible 10 items
    let _ = harness.type_text("Copy");
    harness.render().unwrap();

    // Copy should show Ctrl+C (or ⌘+C on macOS)
    harness.assert_screen_contains("Copy");
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Ctrl+C") || screen.contains("⌘+C"),
        "Should show shortcut for Copy"
    );
}

/// Test that shortcuts are displayed for filtered commands
#[test]
fn test_command_palette_shortcuts_with_filtering() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(120, 30).unwrap();

    // Give the buffer something to save: Save File is only offered when there
    // are unsaved changes, and disabled entries sort below the visible rows.
    harness.type_text("EDITED").unwrap();
    harness.render().unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "save" to filter commands
    harness.type_text("save").unwrap();
    harness.render().unwrap();

    // Should show filtered results with shortcuts (Ctrl+S or ⌘+S on macOS)
    harness.assert_screen_contains("Save File");
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Ctrl+S") || screen.contains("⌘+S"),
        "Should show shortcut for Save File"
    );

    // Save As should also appear with its shortcut
    harness.assert_screen_contains("Save File As");
    // Ctrl+Shift+S is the typical shortcut for Save As, but it might not be bound by default
    // So we just check that the command appears
}

/// Test that shortcuts are displayed in a column format in the command palette
#[test]
fn test_command_palette_shortcuts_alignment() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(120, 30).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Verify that shortcuts are displayed alongside commands
    // Look for commands that we know have shortcuts
    harness.assert_screen_contains("Add Cursor Above");
    harness.assert_screen_contains("Add Cursor Below");

    // These commands should have shortcuts displayed (Ctrl+Alt+arrow)
    // Just verify they're present - the exact format may vary
    let screen = harness.screen_to_string();

    // Check that we see some keyboard shortcut indicators
    // Ctrl, Alt, or Shift should appear somewhere indicating shortcuts are shown
    let has_shortcuts =
        screen.contains("Ctrl") || screen.contains("Alt") || screen.contains("Shift");
    assert!(
        has_shortcuts,
        "Command palette should display keyboard shortcuts. Screen:\n{}",
        screen
    );
}

/// Test that "Show Keyboard Shortcuts" command actually shows keyboard shortcuts (issue #192)
/// Previously this would just show a fallback message because it relied on a non-existent plugin hook
#[test]
fn test_show_keyboard_shortcuts_command() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 30).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Type to filter for "Show Keyboard Shortcuts" (more specific to avoid "Calibrate Keyboard")
    harness.type_text("show keyboard").unwrap();
    harness.render().unwrap();

    // Should see the command in the palette
    harness.assert_screen_contains("Show Keyboard Shortcuts");

    // Execute the command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    println!("Screen after Show Keyboard Shortcuts:\n{}", screen);

    // ISSUE #192: The command should actually show keyboard shortcuts, not just a fallback message
    // The keyboard shortcuts should be displayed in a buffer or popup
    // We should see actual keybindings like Ctrl+S, Ctrl+O, etc.
    let shows_keybindings = screen.contains("Ctrl+S")
        || screen.contains("Ctrl+O")
        || screen.contains("Ctrl+P")
        || screen.contains("Save")
        || screen.contains("Keyboard Shortcuts"); // Buffer title

    // Should NOT show the fallback "not available" message
    let shows_fallback = screen.contains("not available") || screen.contains("plugins not loaded");

    assert!(
        shows_keybindings && !shows_fallback,
        "Show Keyboard Shortcuts command should display actual keybindings, not a fallback message. Screen:\n{}",
        screen
    );
}

/// Test that keyboard shortcuts can be opened, closed, and reopened without crashing
/// This reproduces a bug where opening keyboard shortcuts the second time causes:
/// "index out of bounds: the len is 1 but the index is 1" panic in tabs.rs:207
#[test]
fn test_show_keyboard_shortcuts_open_close_reopen() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 30).unwrap();

    // First open: Trigger the command palette and run "Show Keyboard Shortcuts"
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("show keyboard").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify keyboard shortcuts are shown
    let screen = harness.screen_to_string();
    println!("First open - Screen:\n{}", screen);
    assert!(
        screen.contains("Ctrl+") || screen.contains("Keyboard Shortcuts"),
        "Keyboard shortcuts should be visible on first open. Screen:\n{}",
        screen
    );

    // Close with 'q' (standard way to close help/read-only buffers)
    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    let screen_after_close = harness.screen_to_string();
    println!("After close - Screen:\n{}", screen_after_close);

    // Second open: This should NOT panic with "index out of bounds"
    // BUG: Currently this causes panic at src/view/ui/tabs.rs:207:42
    // "index out of bounds: the len is 1 but the index is 1"
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("show keyboard").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Verify keyboard shortcuts are shown again
    let screen = harness.screen_to_string();
    println!("Second open - Screen:\n{}", screen);
    assert!(
        screen.contains("Ctrl+") || screen.contains("Keyboard Shortcuts"),
        "Keyboard shortcuts should be visible on second open. Screen:\n{}",
        screen
    );
}

/// Regression test for issue #2165: pressing `q` in the
/// `*Keyboard Shortcuts*` buffer must close it, matching the
/// "Press 'q' to close this buffer." instruction the buffer itself
/// renders. Before the fix, `q` fell through to the read-only text
/// layer and tripped `Editing disabled in this buffer` while the
/// buffer stayed open.
#[test]
fn test_keyboard_shortcuts_q_closes_buffer() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 30).unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("show keyboard").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        harness.screen_to_string().contains("Keyboard Shortcuts"),
        "Keyboard Shortcuts buffer should be visible before 'q'. Screen:\n{}",
        harness.screen_to_string()
    );

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    let after = harness.screen_to_string();
    assert!(
        !after.contains("Editing disabled"),
        "Pressing q should close the buffer, not trip 'Editing disabled'.\nScreen:\n{}",
        after
    );
    assert!(
        !after.contains("*Keyboard Shortcuts*"),
        "*Keyboard Shortcuts* tab should be gone after pressing q.\nScreen:\n{}",
        after
    );
}

/// Regression test paired with `test_keyboard_shortcuts_q_closes_buffer`:
/// the Fresh Manual viewer shares the same `"special"` buffer mode and
/// also documents "Press q or Esc to close this page", so `q` must
/// close it too.
#[test]
fn test_fresh_manual_q_closes_buffer() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 30).unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("show manual").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        harness.screen_to_string().contains("*Fresh Manual*"),
        "Fresh Manual buffer should be visible before 'q'. Screen:\n{}",
        harness.screen_to_string()
    );

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    let after = harness.screen_to_string();
    assert!(
        !after.contains("Editing disabled"),
        "Pressing q should close the buffer, not trip 'Editing disabled'.\nScreen:\n{}",
        after
    );
    assert!(
        !after.contains("*Fresh Manual*"),
        "*Fresh Manual* tab should be gone after pressing q.\nScreen:\n{}",
        after
    );
}

/// Test that command palette fuzzy matches on command descriptions
#[test]
fn test_command_palette_description_fuzzy_matching() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 30).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Search for "UI language" which appears in the description of "Select Locale"
    // ("Choose the UI language for the editor")
    // but not in the command name itself
    harness.type_text("UI language").unwrap();
    harness.render().unwrap();

    // Should find "Select Locale" because "UI language" is in its description
    harness.assert_screen_contains("Select Locale");

    // Clear and try another example
    for _ in 0..11 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }

    // Search for "clipboard" which appears in Copy/Paste descriptions
    // but not in the command names
    harness.type_text("clipboard").unwrap();
    harness.render().unwrap();

    // Should find Copy or Paste commands
    let screen = harness.screen_to_string();
    let found_clipboard_command = screen.contains("Copy") || screen.contains("Paste");
    assert!(
        found_clipboard_command,
        "Should find commands matching 'clipboard' in their description. Screen:\n{}",
        screen
    );
}

/// Test that cursor style can be changed via command palette
#[test]
fn test_command_palette_select_cursor_style() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Type to filter for cursor style command
    harness.type_text("cursor style").unwrap();
    harness
        .wait_for_screen_contains("Select Cursor Style")
        .unwrap();

    // Execute the command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Should now show cursor style selection prompt
    harness
        .wait_for_screen_contains("Select cursor style:")
        .unwrap();

    // Should show cursor style options
    harness.assert_screen_contains("Terminal default");
    harness.assert_screen_contains("Blinking block");

    // Navigate down to select a different style (e.g., steady block)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Press Enter to select
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Should show confirmation message
    harness
        .wait_for_screen_contains("Cursor style changed")
        .unwrap();
}

/// Test that command palette searches descriptions, not just names
#[test]
fn test_command_palette_description_search() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 24).unwrap();

    // Trigger the command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();

    // Type "narrow" which only appears in the description of page view commands,
    // not in their names
    harness.type_text("narrow").unwrap();
    harness.render().unwrap();

    // Should find commands whose descriptions match
    harness.assert_screen_contains("Toggle Page View");
    harness.assert_screen_contains("Set Page Width");
}

// ---------------------------------------------------------------------------
// "The state changed and nothing asked for a repaint."
//
// The whole suite is blind to this class by construction: every input helper
// on `EditorTestHarness` ends in `self.render()`, so a test can only ever
// assert what a frame *contains*. In the real terminal nothing calls
// `render()` for you — `main.rs` repaints only when `Editor::handle_mouse`
// returns `true` — so a surface that mutates its own state and reports
// `false` looks perfect here and is frozen on the user's screen.
//
// Three bugs of exactly that shape shipped on the retained-UI migration:
//
//  1. a described panel's hover changed state but no frame was requested;
//  2. `Dispatched::changed` was `!result.msgs.is_empty()` alone, so a
//     `widgets::List`'s own hover write — an updater that deliberately
//     produces no message, so the host is not bothered with it — never got a
//     frame. `changed` is now `ui.needs_frame() || !msgs.is_empty()`;
//  3. `update_lsp_hover_state` dismissed a tooltip and returned nothing, so
//     the dismissal was never drawn.
//
// The tests below use `mouse_move_reporting_render`, which does NOT render:
// the returned bool is the assertion. The command palette's suggestion list is
// a `fresh_ui::widgets::List` (`view::shell::prompt`), so it is bug 2's exact
// shape — its rows keep their hover in list state, not in a `UiFact`.
// ---------------------------------------------------------------------------

/// The (col, row) of the first cell of `needle` on screen, in *character*
/// columns — the popup is drawn inside a box-drawing frame, so a byte offset
/// into the line is not a column.
fn cell_of(harness: &EditorTestHarness, needle: &str) -> (u16, u16) {
    let screen = harness.screen_to_string();
    for (r, line) in screen.lines().enumerate() {
        if let Some(byte) = line.find(needle) {
            return (line[..byte].chars().count() as u16, r as u16);
        }
    }
    panic!("screen missing '{needle}':\n{screen}");
}

/// Open the command palette and settle it, returning the cell of a suggestion
/// row that is **not** the selected one.
///
/// Not the selected row on purpose: the selected row is already painted with
/// its own band, so a hover that failed to repaint could hide behind it. The
/// row under test is one whose only reason to be redrawn is the pointer.
fn palette_with_unselected_row(harness: &mut EditorTestHarness) -> (u16, u16) {
    use crossterm::event::{KeyCode, KeyModifiers};
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    // "Add Cursor Above" sorts first and is therefore the selected row;
    // "Add Cursor Below" is the row below it.
    harness.assert_screen_contains("Add Cursor Below");
    let cell = cell_of(harness, "Add Cursor Below");
    // Settle: whatever the palette's own first frame queued must be flushed
    // before the pointer is the only thing that can dirty the tree.
    harness.render().unwrap();
    harness.render().unwrap();
    cell
}

/// Moving the pointer onto a suggestion row must **ask for a frame**, and
/// leaving it there must not.
///
/// This is the pinned bug: a `widgets::List` owns its hover, and it writes it
/// through an updater that returns no message — precisely so the host is not
/// bothered with a highlight. `Dispatched::changed` was computed from
/// `!result.msgs.is_empty()`, which is empty for exactly that write, so
/// `handle_mouse` answered "nothing to draw" while the list sat dirty in the
/// scheduler waiting for a frame that was never asked for. Rows never lit
/// under the pointer, while the menu bar's did — the menu bar's hover is a
/// `UiFact` and a list's is not.
///
/// The two halves are asserted together deliberately. A `true` on its own
/// would survive anyone making `changed` unconditionally true; the second move
/// lands on the same cell, crosses no element boundary, queues nothing, and
/// must therefore answer `false`. Only the pair proves the bool is computed
/// from the tree's state rather than being a constant.
#[test]
fn test_palette_row_hover_requests_a_frame() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    let (col, row) = palette_with_unselected_row(&mut harness);

    let asked = harness.mouse_move_reporting_render(col, row).unwrap();
    assert!(
        asked,
        "hovering the palette row at ({col},{row}) wrote the list's hover state, so \
         handle_mouse had to report needs_render — it reported false, which in the \
         real editor is a highlight that never gets drawn:\n{}",
        harness.screen_to_string()
    );

    // Draw the frame that was just asked for, then hold still.
    harness.render().unwrap();
    let asked_again = harness.mouse_move_reporting_render(col, row).unwrap();
    assert!(
        !asked_again,
        "a second motion onto the cell the pointer is already on crosses no element \
         boundary and changes nothing, so it must not request a frame — reporting \
         true here means the needs-render answer is a constant and the assertion \
         above is vacuous:\n{}",
        harness.screen_to_string()
    );
}

/// A pointer moving over ground that owns no hover must not ask for a frame.
///
/// The negative half of the rule, on a second surface so it is not only the
/// "same cell twice" case: the editor's own text area is not a tree surface
/// with a hover, and bare motion across it changes nothing anybody draws. An
/// editor that repaints on every motion event burns a frame per pointer
/// sample, which is the failure mode a careless fix for the bug above
/// produces — `changed = true` unconditionally makes every test in this file
/// pass and the editor repaint continuously.
#[test]
fn test_bare_motion_over_the_text_area_requests_no_frame() {
    let mut harness = EditorTestHarness::new(100, 24).unwrap();
    let _fixture = harness
        .load_buffer_from_text("alpha beta gamma\ndelta epsilon\n")
        .unwrap();
    harness.render().unwrap();

    // Two moves: the first may legitimately request a frame (it is the first
    // time the pointer has been anywhere), the second is the assertion.
    harness.mouse_move(40, 10).unwrap();
    harness.render().unwrap();
    let asked = harness.mouse_move_reporting_render(41, 10).unwrap();
    assert!(
        !asked,
        "bare motion across the text area changes nothing, so it must not request a \
         frame:\n{}",
        harness.screen_to_string()
    );
}

/// **PageDown in the palette moves by the rows the popup shows.** The popup
/// holds up to ten rows, but a short terminal clamps it; a fixed page of ten
/// skipped the rows between the clamped window and the tenth.
#[test]
fn test_command_palette_page_down_moves_by_the_clamped_window() {
    use crossterm::event::{KeyCode, KeyModifiers};
    let mut harness = EditorTestHarness::new(100, 9).unwrap();
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    let selected = |h: &EditorTestHarness| {
        h.editor()
            .active_window()
            .prompt
            .as_ref()
            .and_then(|p| p.selected_suggestion())
    };
    // The rows inside the popup's ring.
    let rows = screen.lines().filter(|l| l.starts_with("│  ")).count();
    assert!(
        (1..10).contains(&rows),
        "a short terminal clamps the popup:\n{screen}"
    );
    let from = selected(&harness).expect("a selection");
    harness
        .send_key(KeyCode::PageDown, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(
        selected(&harness),
        Some(from + rows),
        "a page is the {rows} rows on screen:\n{screen}"
    );
}

/// On a terminal too short for the full list, the list gives up rows instead
/// of covering the hints row and the input line (#3578). The list used to be
/// flipped below the prompt row, run off the screen, and get clamped back up
/// over the last two rows.
#[test]
fn test_quick_open_list_shrinks_above_the_prompt_on_a_short_terminal() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::with_temp_project(182, 12).unwrap();
    let root = harness.project_dir().unwrap();
    for i in 1..=12 {
        fs::write(root.join(format!("shortterm{i}.txt")), "x").unwrap();
    }

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("shortterm").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("shortterm1"))
        .unwrap();

    let screen = harness.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();
    let last = lines.len() - 1;
    assert!(
        lines[last].starts_with("shortterm"),
        "the input line must stay visible on the last row:\n{screen}"
    );
    assert!(
        lines[last - 1].contains(">command"),
        "the mode hints must stay visible above the input line:\n{screen}"
    );
    assert!(
        lines[last - 2].starts_with('└'),
        "the list's bottom edge must sit right above the hints row:\n{screen}"
    );
    let rows = lines.iter().filter(|l| l.starts_with("│  ")).count();
    assert!(
        (1..10).contains(&rows),
        "the list gives up rows to fit:\n{screen}"
    );
}

/// Quick Open in a non-Git folder lists dotfiles only while Show Hidden Files is on.
#[test]
fn test_quick_open_follows_show_hidden_files_in_non_git_folder() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::with_temp_project(120, 40).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join(".quickopen_dotfile"), "hidden").unwrap();
    fs::write(project_root.join("quickopen_dot_visible.txt"), "visible").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness
        .wait_for_file_explorer_item("quickopen_dot_visible.txt")
        .unwrap();

    // Hide the explorer so only Quick Open can put the dotfile on screen.
    harness.editor_mut().file_explorer_toggle_hidden();
    harness.editor_mut().toggle_file_explorer();
    harness.render().unwrap();

    let open_quick_open = |harness: &mut EditorTestHarness| {
        harness
            .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
            .unwrap();
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
        harness.type_text("quickopen_dot").unwrap();
        harness
            .wait_until(|h| h.screen_to_string().contains("quickopen_dot_visible.txt"))
            .unwrap();
    };

    open_quick_open(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains(".quickopen_dotfile"))
        .unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    harness.editor_mut().file_explorer_toggle_hidden();
    harness.render().unwrap();
    open_quick_open(&mut harness);
    harness.assert_screen_not_contains(".quickopen_dotfile");
}

/// Show Hidden Files is per window, but Quick Open is editor-wide: switching
/// windows makes Quick Open follow the newly active window's setting.
#[test]
fn test_quick_open_follows_show_hidden_files_of_active_window() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::with_temp_project(120, 40).unwrap();
    let alpha = harness.project_dir().unwrap();
    let beta_dir = tempfile::TempDir::new().unwrap();
    let beta = beta_dir.path().to_path_buf();
    for root in [&alpha, &beta] {
        fs::write(root.join(".winswitch_dotfile"), "hidden").unwrap();
        fs::write(root.join("winswitch_visible.txt"), "visible").unwrap();
    }

    // Toggle Show Hidden Files in the active window's explorer, then hide the
    // explorer so only Quick Open can put the dotfile on screen.
    let toggle_hidden_in_explorer = |harness: &mut EditorTestHarness| {
        harness.editor_mut().focus_file_explorer();
        harness.wait_for_file_explorer().unwrap();
        harness
            .wait_for_file_explorer_item("winswitch_visible.txt")
            .unwrap();
        harness.editor_mut().file_explorer_toggle_hidden();
        harness.editor_mut().toggle_file_explorer();
        harness.render().unwrap();
    };
    let open_quick_open = |harness: &mut EditorTestHarness| {
        harness
            .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
            .unwrap();
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
        harness.type_text("winswitch_").unwrap();
        harness
            .wait_until(|h| h.screen_to_string().contains("winswitch_visible.txt"))
            .unwrap();
    };

    // Window A: hidden files on.
    let alpha_window = harness.editor().active_window_id();
    toggle_hidden_in_explorer(&mut harness);

    // Window B: its explorer starts from the config A's toggle saved (on), so
    // one toggle turns hidden files off there.
    let beta_window = harness
        .editor_mut()
        .create_window_at(beta.clone(), "beta".to_string());
    harness.editor_mut().set_active_window(beta_window.clone());
    toggle_hidden_in_explorer(&mut harness);
    open_quick_open(&mut harness);
    harness.assert_screen_not_contains(".winswitch_dotfile");
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // Back in A, Quick Open shows hidden files again.
    harness.editor_mut().set_active_window(alpha_window);
    harness.render().unwrap();
    open_quick_open(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains(".winswitch_dotfile"))
        .unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // And in B they are hidden again.
    harness.editor_mut().set_active_window(beta_window);
    harness.render().unwrap();
    open_quick_open(&mut harness);
    harness.assert_screen_not_contains(".winswitch_dotfile");
}

/// A project with two crates whose names share the `fresh-` prefix, plus a
/// top-level file, with Quick Open in file mode showing `input`'s matches.
///
/// Waits for every file `input` should match to be on screen, so Tab sees
/// the whole list rather than a partially scanned one.
fn quick_open_files(input: &str, expected: &[&str]) -> EditorTestHarness {
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::create_dir_all(project_root.join("crates/fresh-editor/src")).unwrap();
    fs::create_dir_all(project_root.join("crates/fresh-gui")).unwrap();
    fs::write(
        project_root.join("crates/fresh-editor/src/main.rs"),
        "fn main() {}\n",
    )
    .unwrap();
    fs::write(
        project_root.join("crates/fresh-gui/lib.rs"),
        "pub fn gui() {}\n",
    )
    .unwrap();
    fs::write(project_root.join("notes.txt"), "first\nsecond line\n").unwrap();

    type_in_quick_open_file_mode(&mut harness, input, expected);
    harness
}

/// Open Quick Open (it starts in command mode), switch to file mode, type
/// `input`, and wait until every path in `expected` is listed — so Tab sees
/// the whole list rather than a partially scanned one.
fn type_in_quick_open_file_mode(harness: &mut EditorTestHarness, input: &str, expected: &[&str]) {
    use crossterm::event::{KeyCode, KeyModifiers};

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Backspace, KeyModifiers::NONE)
        .unwrap();
    harness.type_text(input).unwrap();
    // Both halves matter. The files have to be listed, and the scan has to
    // have finished: while it is running the provider reports its list as
    // incomplete and Tab deliberately leaves the input alone, so a wait on
    // the files alone would race the scan and sometimes see no completion.
    // The scan says so on screen, which is what keeps this observable.
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            expected.iter().all(|path| screen.contains(path))
                && !screen.contains("Loading files…")
                && !screen.contains("Scanning for more files…")
        })
        .expect("Quick Open should list the matching files and finish scanning");
}

const QUICK_OPEN_CRATES: &[&str] = &["crates/fresh-editor/src/main.rs", "crates/fresh-gui/lib.rs"];

/// Press Tab and return the prompt line. The suggestion list shows full
/// paths, so the assertions read the prompt line rather than the screen.
fn tab_and_read_prompt(harness: &mut EditorTestHarness) -> String {
    use crossterm::event::{KeyCode, KeyModifiers};

    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.get_prompt_line()
}

/// Tab in Quick Open's file finder completes one directory at a time, and
/// only as far as the matching paths agree, like shell completion.
#[test]
fn test_quick_open_tab_completes_shared_prefix_by_directory() {
    let mut harness = quick_open_files("crat", QUICK_OPEN_CRATES);

    let prompt = tab_and_read_prompt(&mut harness);
    assert!(prompt.contains("crates/"), "prompt: {prompt}");
    assert!(
        !prompt.contains("crates/fresh"),
        "stopped past the directory: {prompt}"
    );

    let prompt = tab_and_read_prompt(&mut harness);
    assert!(prompt.contains("crates/fresh-"), "prompt: {prompt}");
    assert!(
        !prompt.contains("crates/fresh-editor"),
        "picked one crate: {prompt}"
    );
    assert!(
        !prompt.contains("crates/fresh-gui"),
        "picked one crate: {prompt}"
    );
}

/// Arrowing to a row and pressing Tab still fills in that row's full path.
#[test]
fn test_quick_open_tab_after_arrowing_accepts_highlighted_path() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = quick_open_files("crates/fre", QUICK_OPEN_CRATES);
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    let prompt = tab_and_read_prompt(&mut harness);
    assert!(
        QUICK_OPEN_CRATES.iter().any(|path| prompt.contains(path)),
        "Tab should accept the highlighted path: {prompt}"
    );
}

/// When nothing starts with the typed text, Tab accepts the highlighted
/// fuzzy match as it always has.
#[test]
fn test_quick_open_tab_fuzzy_match_accepts_highlighted_path() {
    let mut harness = quick_open_files("main", &["crates/fresh-editor/src/main.rs"]);

    let prompt = tab_and_read_prompt(&mut harness);
    assert!(
        prompt.contains("crates/fresh-editor/src/main.rs"),
        "prompt: {prompt}"
    );
}

/// A completed file name keeps its `:line` suffix and opens at that line.
#[test]
fn test_quick_open_tab_keeps_line_suffix_and_opens_file() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = quick_open_files("not:2", &["notes.txt"]);

    let prompt = tab_and_read_prompt(&mut harness);
    assert!(prompt.contains("notes.txt:2"), "prompt: {prompt}");

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Ln 2") && screen.contains("second line")
        })
        .expect("Enter should open notes.txt at line 2");
}

/// Off Windows a backslash is an ordinary filename character, not a
/// directory boundary: two files really named `a\b1.txt` and `a\b2.txt`
/// share the prefix `a\b`, and Tab completes the whole of it rather than
/// stopping at `a\` as if `a` were a directory.
///
/// End to end, so it also covers the listing underneath: while the project
/// walk rewrote `\` to `/` in the relative path, these two files reached the
/// palette under two spellings each, their longest common prefix was the
/// typed `a`, and Tab completed nothing.
#[test]
#[cfg(not(windows))]
fn test_quick_open_tab_completes_across_a_backslash_in_a_name() {
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 24, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("a\\b1.txt"), "one\n").unwrap();
    fs::write(project_root.join("a\\b2.txt"), "two\n").unwrap();

    type_in_quick_open_file_mode(&mut harness, "a", &["a\\b1.txt", "a\\b2.txt"]);

    let prompt = tab_and_read_prompt(&mut harness);
    assert!(
        prompt.contains("a\\b"),
        "Tab should complete past the backslash: {prompt}"
    );
    assert!(
        !prompt.contains("a\\b1") && !prompt.contains("a\\b2"),
        "Tab should stop where the two names diverge: {prompt}"
    );
}

/// Quick Open lists a file created outside the editor, without a restart.
///
/// The provider loads the project's file list once per cwd, and closing the
/// prompt only cancelled an in-flight walk — it left the list in place. So a
/// file that appeared while the editor was running stayed invisible to the
/// finder for the life of the process (issue #3765).
///
/// The new file has to sit in a **subdirectory** for this to bite. For a name
/// typed at the project root the provider's direct `read_dir` prefix probe
/// finds the file whether the cached list is current or not, which is exactly
/// what masked the bug in day-to-day use.
#[test]
fn test_quick_open_lists_a_file_created_outside_the_editor() {
    use crossterm::event::{KeyCode, KeyModifiers};

    let mut harness = EditorTestHarness::with_temp_project(120, 40).unwrap();
    let project_root = harness.project_dir().unwrap();
    let subdir = project_root.join("outsidesub");
    fs::create_dir(&subdir).unwrap();
    fs::write(subdir.join("outside_existing.txt"), "existing\n").unwrap();

    // First open builds and caches the file list — the precondition for the
    // bug. Waiting on a file the prefix probe cannot reach from a bare name
    // is what proves the cached list is what put it on screen.
    type_in_quick_open_file_mode(&mut harness, "outside_", &["outside_existing.txt"]);
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Created behind the editor's back, as `git switch` or a scaffolding tool
    // would.
    fs::write(subdir.join("outside_zeta.txt"), "zeta\n").unwrap();

    // The next open has to find it. Without the reload this waits forever:
    // the cached list predates the file, and a bare name gives the prefix
    // probe no directory to look in.
    type_in_quick_open_file_mode(&mut harness, "outside_zeta", &["outside_zeta.txt"]);
}
